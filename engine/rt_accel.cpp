#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateBuffer jr::objectCreateBuffer
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "rt_accel.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */
#include <cstring>
#include <cstdio>
#include <algorithm>

// ======================================================================
// RTAccel — Acceleration structure management for Vulkan ray tracing
//
// BLAS built per unique mesh, TLAS rebuilt each frame from draw list.
// Graceful fallback when RT hardware is unavailable.
// ======================================================================

void RTAccel::init(VulkanContext* ctx) {
    _ctx = ctx;
    _rtSupported = queryRTSupport();

    if (_rtSupported) {
        loadFunctionPointers();
        fprintf(stdout, "[RT] Ray tracing supported — shaderGroupHandleSize=%u maxRecursion=%u\n",
                _rtProps.shaderGroupHandleSize, _rtProps.maxRayRecursionDepth);
    } else {
        fprintf(stdout, "[RT] Ray tracing NOT supported — falling back to CSM shadows\n");
    }
}

void RTAccel::cleanup() {
    if (!_ctx || !_rtSupported) return;

    ladder_gpu::device_wait_idle(_ctx->device);

    // Destroy TLAS
    if (_tlas != VK_NULL_HANDLE && vkDestroyAccelerationStructureKHR) {
        vkDestroyAccelerationStructureKHR(_ctx->device, _tlas, nullptr);
        _tlas = VK_NULL_HANDLE;
    }
    if (_tlasBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _tlasBuffer, nullptr);
        vkFreeMemory(_ctx->device, _tlasMemory, nullptr);
        _tlasBuffer = VK_NULL_HANDLE;
    }

    // Destroy all BLAS entries
    for (auto& entry : _blasEntries) {
        if (entry.accel != VK_NULL_HANDLE && vkDestroyAccelerationStructureKHR) {
            vkDestroyAccelerationStructureKHR(_ctx->device, entry.accel, nullptr);
        }
        if (entry.buffer != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, entry.buffer, nullptr);
            vkFreeMemory(_ctx->device, entry.memory, nullptr);
        }
    }
    _blasEntries.clear();
    _blasMap.clear();

    // Instance buffer
    if (_instanceBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _instanceBuffer, nullptr);
        vkFreeMemory(_ctx->device, _instanceMemory, nullptr);
        _instanceBuffer = VK_NULL_HANDLE;
    }

    // Scratch buffer
    if (_scratchBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _scratchBuffer, nullptr);
        vkFreeMemory(_ctx->device, _scratchMemory, nullptr);
        _scratchBuffer = VK_NULL_HANDLE;
    }
}

bool RTAccel::queryRTSupport() {
    if (!_ctx || !_ctx->physicalDevice) return false;

    // Check for VK_KHR_acceleration_structure and VK_KHR_ray_tracing_pipeline extensions
    uint32_t extCount = 0;
    vkEnumerateDeviceExtensionProperties(_ctx->physicalDevice, nullptr, &extCount, nullptr);
    std::vector<VkExtensionProperties> exts(extCount);
    vkEnumerateDeviceExtensionProperties(_ctx->physicalDevice, nullptr, &extCount, exts.data());

    bool hasAccelStruct = false;
    bool hasRTPipeline = false;
    bool hasBufferDeviceAddr = false;
    bool hasDeferredHostOps = false;

    for (const auto& ext : exts) {
        if (strcmp(ext.extensionName, VK_KHR_ACCELERATION_STRUCTURE_EXTENSION_NAME) == 0)
            hasAccelStruct = true;
        if (strcmp(ext.extensionName, VK_KHR_RAY_TRACING_PIPELINE_EXTENSION_NAME) == 0)
            hasRTPipeline = true;
        if (strcmp(ext.extensionName, VK_KHR_BUFFER_DEVICE_ADDRESS_EXTENSION_NAME) == 0)
            hasBufferDeviceAddr = true;
        if (strcmp(ext.extensionName, VK_KHR_DEFERRED_HOST_OPERATIONS_EXTENSION_NAME) == 0)
            hasDeferredHostOps = true;
    }

    if (!hasAccelStruct || !hasRTPipeline) {
        fprintf(stdout, "[RT] Missing extensions: accel_struct=%d rt_pipeline=%d\n",
                hasAccelStruct, hasRTPipeline);
        return false;
    }

    // Query RT pipeline properties
    _rtProps = {};
    _rtProps.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_RAY_TRACING_PIPELINE_PROPERTIES_KHR;

    VkPhysicalDeviceProperties2 props2 = {};
    props2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
    props2.pNext = &_rtProps;
    vkGetPhysicalDeviceProperties2(_ctx->physicalDevice, &props2);

    // Check acceleration structure features
    VkPhysicalDeviceAccelerationStructureFeaturesKHR accelFeatures = {};
    accelFeatures.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_ACCELERATION_STRUCTURE_FEATURES_KHR;

    VkPhysicalDeviceRayTracingPipelineFeaturesKHR rtFeatures = {};
    rtFeatures.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_RAY_TRACING_PIPELINE_FEATURES_KHR;
    rtFeatures.pNext = &accelFeatures;

    VkPhysicalDeviceFeatures2 features2 = {};
    features2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
    features2.pNext = &rtFeatures;
    vkGetPhysicalDeviceFeatures2(_ctx->physicalDevice, &features2);

    if (!accelFeatures.accelerationStructure || !rtFeatures.rayTracingPipeline) {
        fprintf(stdout, "[RT] Features not supported: accel=%d rt_pipeline=%d\n",
                accelFeatures.accelerationStructure, rtFeatures.rayTracingPipeline);
        return false;
    }

    return true;
}

void RTAccel::loadFunctionPointers() {
    if (!_ctx || !_ctx->device) return;

    #define LOAD_VK_FUNC(name) \
        name = reinterpret_cast<PFN_##name>(vkGetDeviceProcAddr(_ctx->device, #name))

    LOAD_VK_FUNC(vkGetAccelerationStructureBuildSizesKHR);
    LOAD_VK_FUNC(vkCreateAccelerationStructureKHR);
    LOAD_VK_FUNC(vkDestroyAccelerationStructureKHR);
    LOAD_VK_FUNC(vkCmdBuildAccelerationStructuresKHR);
    LOAD_VK_FUNC(vkGetAccelerationStructureDeviceAddressKHR);
    LOAD_VK_FUNC(vkCreateRayTracingPipelinesKHR);
    LOAD_VK_FUNC(vkGetRayTracingShaderGroupHandlesKHR);
    LOAD_VK_FUNC(vkCmdTraceRaysKHR);

    // Buffer device address — may come from core 1.2 or extension
    vkGetBufferDeviceAddress_fn = reinterpret_cast<PFN_vkGetBufferDeviceAddress>(
        vkGetDeviceProcAddr(_ctx->device, "vkGetBufferDeviceAddress"));
    if (!vkGetBufferDeviceAddress_fn) {
        vkGetBufferDeviceAddress_fn = reinterpret_cast<PFN_vkGetBufferDeviceAddress>(
            vkGetDeviceProcAddr(_ctx->device, "vkGetBufferDeviceAddressKHR"));
    }

    #undef LOAD_VK_FUNC
}

VkDeviceAddress RTAccel::getBufferDeviceAddress(VkBuffer buffer) {
    if (!vkGetBufferDeviceAddress_fn) return 0;
    VkBufferDeviceAddressInfo info = {};
    info.sType = VK_STRUCTURE_TYPE_BUFFER_DEVICE_ADDRESS_INFO;
    info.buffer = buffer;
    return vkGetBufferDeviceAddress_fn(_ctx->device, &info);
}

void RTAccel::createBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                            VkMemoryPropertyFlags properties,
                            VkBuffer& buffer, VkDeviceMemory& memory) {
    VkBufferCreateInfo bufferInfo = {};
    bufferInfo.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bufferInfo.size = size;
    bufferInfo.usage = usage;
    bufferInfo.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

    VK_CHECK(vkCreateBuffer(_ctx->device, &bufferInfo, nullptr, &buffer));

    VkMemoryRequirements memReqs;
    vkGetBufferMemoryRequirements(_ctx->device, buffer, &memReqs);

    VkMemoryAllocateFlagsInfo allocFlags = {};
    allocFlags.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_FLAGS_INFO;
    allocFlags.flags = VK_MEMORY_ALLOCATE_DEVICE_ADDRESS_BIT;

    VkMemoryAllocateInfo allocInfo = {};
    allocInfo.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    allocInfo.allocationSize = memReqs.size;
    allocInfo.memoryTypeIndex = _ctx->findMemoryType(memReqs.memoryTypeBits, properties);
    // Add device address flag if buffer usage includes it
    if (usage & VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT) {
        allocInfo.pNext = &allocFlags;
    }

    VK_CHECK(vkAllocateMemory(_ctx->device, &allocInfo, nullptr, &memory));
    VK_CHECK(vkBindBufferMemory(_ctx->device, buffer, memory, 0));
}

void RTAccel::ensureScratchBuffer(VkDeviceSize requiredSize) {
    if (requiredSize <= _scratchSize) return;

    if (_scratchBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _scratchBuffer, nullptr);
        vkFreeMemory(_ctx->device, _scratchMemory, nullptr);
    }

    // Round up to 256-byte alignment
    _scratchSize = (requiredSize + 255) & ~255ULL;

    createBuffer(_scratchSize,
                 VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT,
                 VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                 _scratchBuffer, _scratchMemory);
}

void RTAccel::ensureInstanceBuffer(uint32_t instanceCount) {
    if (instanceCount <= _instanceCapacity) return;

    if (_instanceBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _instanceBuffer, nullptr);
        vkFreeMemory(_ctx->device, _instanceMemory, nullptr);
    }

    _instanceCapacity = std::max(instanceCount, 1024u);  // min capacity 1024
    VkDeviceSize size = _instanceCapacity * sizeof(VkAccelerationStructureInstanceKHR);

    createBuffer(size,
                 VK_BUFFER_USAGE_ACCELERATION_STRUCTURE_BUILD_INPUT_READ_ONLY_BIT_KHR |
                 VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT,
                 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                 _instanceBuffer, _instanceMemory);
}

uint32_t RTAccel::getOrCreateBLAS(BufferHandle vertexBuffer, BufferHandle indexBuffer,
                                   VkBuffer vkVertBuf, VkBuffer vkIdxBuf,
                                   uint32_t vertexCount, uint32_t vertexStride,
                                   uint32_t indexCount, bool index32) {
    if (!_rtSupported) return 0;

    // Hash key from buffer handles
    uint64_t key = vertexBuffer ^ (indexBuffer * 0x9E3779B97F4A7C15ULL);
    auto it = _blasMap.find(key);
    if (it != _blasMap.end()) return it->second;

    // Create new BLAS
    VkAccelerationStructureGeometryKHR geometry = {};
    geometry.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_GEOMETRY_KHR;
    geometry.geometryType = VK_GEOMETRY_TYPE_TRIANGLES_KHR;
    geometry.flags = VK_GEOMETRY_OPAQUE_BIT_KHR;

    geometry.geometry.triangles.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_GEOMETRY_TRIANGLES_DATA_KHR;
    geometry.geometry.triangles.vertexFormat = VK_FORMAT_R32G32B32_SFLOAT;
    geometry.geometry.triangles.vertexData.deviceAddress = getBufferDeviceAddress(vkVertBuf);
    geometry.geometry.triangles.vertexStride = vertexStride;
    geometry.geometry.triangles.maxVertex = vertexCount - 1;
    geometry.geometry.triangles.indexType = index32 ? VK_INDEX_TYPE_UINT32 : VK_INDEX_TYPE_UINT16;
    geometry.geometry.triangles.indexData.deviceAddress = getBufferDeviceAddress(vkIdxBuf);

    uint32_t primitiveCount = indexCount / 3;

    VkAccelerationStructureBuildGeometryInfoKHR buildInfo = {};
    buildInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_BUILD_GEOMETRY_INFO_KHR;
    buildInfo.type = VK_ACCELERATION_STRUCTURE_TYPE_BOTTOM_LEVEL_KHR;
    buildInfo.flags = VK_BUILD_ACCELERATION_STRUCTURE_PREFER_FAST_TRACE_BIT_KHR;
    buildInfo.geometryCount = 1;
    buildInfo.pGeometries = &geometry;

    // Query size
    VkAccelerationStructureBuildSizesInfoKHR sizeInfo = {};
    sizeInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_BUILD_SIZES_INFO_KHR;
    vkGetAccelerationStructureBuildSizesKHR(
        _ctx->device, VK_ACCELERATION_STRUCTURE_BUILD_TYPE_DEVICE_KHR,
        &buildInfo, &primitiveCount, &sizeInfo);

    // Create BLAS buffer
    BLASEntry entry = {};
    entry.key = key;

    createBuffer(sizeInfo.accelerationStructureSize,
                 VK_BUFFER_USAGE_ACCELERATION_STRUCTURE_STORAGE_BIT_KHR |
                 VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT,
                 VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                 entry.buffer, entry.memory);

    // Create acceleration structure
    VkAccelerationStructureCreateInfoKHR createInfo = {};
    createInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_CREATE_INFO_KHR;
    createInfo.buffer = entry.buffer;
    createInfo.size = sizeInfo.accelerationStructureSize;
    createInfo.type = VK_ACCELERATION_STRUCTURE_TYPE_BOTTOM_LEVEL_KHR;
    vkCreateAccelerationStructureKHR(_ctx->device, &createInfo, nullptr, &entry.accel);

    // Get device address
    VkAccelerationStructureDeviceAddressInfoKHR addrInfo = {};
    addrInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_DEVICE_ADDRESS_INFO_KHR;
    addrInfo.accelerationStructure = entry.accel;
    entry.deviceAddress = vkGetAccelerationStructureDeviceAddressKHR(_ctx->device, &addrInfo);

    // Build BLAS
    ensureScratchBuffer(sizeInfo.buildScratchSize);

    buildInfo.mode = VK_BUILD_ACCELERATION_STRUCTURE_MODE_BUILD_KHR;
    buildInfo.dstAccelerationStructure = entry.accel;
    buildInfo.scratchData.deviceAddress = getBufferDeviceAddress(_scratchBuffer);

    VkAccelerationStructureBuildRangeInfoKHR rangeInfo = {};
    rangeInfo.primitiveCount = primitiveCount;
    const VkAccelerationStructureBuildRangeInfoKHR* pRangeInfo = &rangeInfo;

    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
    vkCmdBuildAccelerationStructuresKHR(cmd, 1, &buildInfo, &pRangeInfo);

    // Barrier to ensure BLAS is ready before TLAS build
    VkMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_ACCELERATION_STRUCTURE_WRITE_BIT_KHR;
    barrier.dstAccessMask = VK_ACCESS_ACCELERATION_STRUCTURE_READ_BIT_KHR;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_ACCELERATION_STRUCTURE_BUILD_BIT_KHR,
        VK_PIPELINE_STAGE_ACCELERATION_STRUCTURE_BUILD_BIT_KHR,
        0, 1, &barrier, 0, nullptr, 0, nullptr);

    _ctx->endSingleTimeCommands(cmd);

    uint32_t index = static_cast<uint32_t>(_blasEntries.size());
    _blasEntries.push_back(entry);
    _blasMap[key] = index;

    return index;
}

void RTAccel::buildTLAS(const std::vector<RTInstance>& instances) {
    if (!_rtSupported || instances.empty()) return;

    uint32_t instanceCount = static_cast<uint32_t>(instances.size());
    ensureInstanceBuffer(instanceCount);

    // Fill instance buffer
    VkAccelerationStructureInstanceKHR* mapped = nullptr;
    VK_CHECK(vkMapMemory(_ctx->device, _instanceMemory, 0,
                          instanceCount * sizeof(VkAccelerationStructureInstanceKHR),
                          0, reinterpret_cast<void**>(&mapped)));

    for (uint32_t i = 0; i < instanceCount; i++) {
        const auto& inst = instances[i];
        VkAccelerationStructureInstanceKHR& vkInst = mapped[i];
        memset(&vkInst, 0, sizeof(vkInst));

        // Copy 3x4 transform
        memcpy(&vkInst.transform, inst.transform, sizeof(float) * 12);

        vkInst.instanceCustomIndex = inst.customIndex;
        vkInst.mask = inst.mask;
        vkInst.instanceShaderBindingTableRecordOffset = 0;
        vkInst.flags = inst.flags;
        vkInst.accelerationStructureReference = _blasEntries[inst.blasIndex].deviceAddress;
    }

    vkUnmapMemory(_ctx->device, _instanceMemory);

    // Build TLAS
    VkAccelerationStructureGeometryKHR tlasGeometry = {};
    tlasGeometry.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_GEOMETRY_KHR;
    tlasGeometry.geometryType = VK_GEOMETRY_TYPE_INSTANCES_KHR;
    tlasGeometry.flags = VK_GEOMETRY_OPAQUE_BIT_KHR;
    tlasGeometry.geometry.instances.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_GEOMETRY_INSTANCES_DATA_KHR;
    tlasGeometry.geometry.instances.arrayOfPointers = VK_FALSE;
    tlasGeometry.geometry.instances.data.deviceAddress = getBufferDeviceAddress(_instanceBuffer);

    VkAccelerationStructureBuildGeometryInfoKHR buildInfo = {};
    buildInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_BUILD_GEOMETRY_INFO_KHR;
    buildInfo.type = VK_ACCELERATION_STRUCTURE_TYPE_TOP_LEVEL_KHR;
    buildInfo.flags = VK_BUILD_ACCELERATION_STRUCTURE_PREFER_FAST_BUILD_BIT_KHR;
    buildInfo.geometryCount = 1;
    buildInfo.pGeometries = &tlasGeometry;

    // Query sizes
    VkAccelerationStructureBuildSizesInfoKHR sizeInfo = {};
    sizeInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_BUILD_SIZES_INFO_KHR;
    vkGetAccelerationStructureBuildSizesKHR(
        _ctx->device, VK_ACCELERATION_STRUCTURE_BUILD_TYPE_DEVICE_KHR,
        &buildInfo, &instanceCount, &sizeInfo);

    // Recreate TLAS if needed (size changed)
    if (_tlas != VK_NULL_HANDLE) {
        vkDestroyAccelerationStructureKHR(_ctx->device, _tlas, nullptr);
        _tlas = VK_NULL_HANDLE;
    }
    if (_tlasBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _tlasBuffer, nullptr);
        vkFreeMemory(_ctx->device, _tlasMemory, nullptr);
        _tlasBuffer = VK_NULL_HANDLE;
    }

    createBuffer(sizeInfo.accelerationStructureSize,
                 VK_BUFFER_USAGE_ACCELERATION_STRUCTURE_STORAGE_BIT_KHR |
                 VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT,
                 VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                 _tlasBuffer, _tlasMemory);

    VkAccelerationStructureCreateInfoKHR createInfo = {};
    createInfo.sType = VK_STRUCTURE_TYPE_ACCELERATION_STRUCTURE_CREATE_INFO_KHR;
    createInfo.buffer = _tlasBuffer;
    createInfo.size = sizeInfo.accelerationStructureSize;
    createInfo.type = VK_ACCELERATION_STRUCTURE_TYPE_TOP_LEVEL_KHR;
    vkCreateAccelerationStructureKHR(_ctx->device, &createInfo, nullptr, &_tlas);

    ensureScratchBuffer(sizeInfo.buildScratchSize);

    buildInfo.mode = VK_BUILD_ACCELERATION_STRUCTURE_MODE_BUILD_KHR;
    buildInfo.dstAccelerationStructure = _tlas;
    buildInfo.scratchData.deviceAddress = getBufferDeviceAddress(_scratchBuffer);

    VkAccelerationStructureBuildRangeInfoKHR rangeInfo = {};
    rangeInfo.primitiveCount = instanceCount;
    const VkAccelerationStructureBuildRangeInfoKHR* pRangeInfo = &rangeInfo;

    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
    vkCmdBuildAccelerationStructuresKHR(cmd, 1, &buildInfo, &pRangeInfo);

    // Barrier: TLAS build -> ray tracing
    VkMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_ACCELERATION_STRUCTURE_WRITE_BIT_KHR;
    barrier.dstAccessMask = VK_ACCESS_ACCELERATION_STRUCTURE_READ_BIT_KHR;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_ACCELERATION_STRUCTURE_BUILD_BIT_KHR,
        VK_PIPELINE_STAGE_RAY_TRACING_SHADER_BIT_KHR,
        0, 1, &barrier, 0, nullptr, 0, nullptr);

    _ctx->endSingleTimeCommands(cmd);
}
