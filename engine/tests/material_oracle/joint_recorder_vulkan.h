#pragma once
#include "joint_recorder_internal.h"
#include <vulkan/vulkan.h>
namespace jr {
VkResult vkBegin(VkCommandBuffer,const VkCommandBufferBeginInfo*);
VkResult vkEnd(VkCommandBuffer);
void vkExecute(VkCommandBuffer,uint32_t,const VkCommandBuffer*);
void vkBind(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*);
void vkPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline);
void vkVertex(VkCommandBuffer,uint32_t,uint32_t,const VkBuffer*,const VkDeviceSize*);
void vkIndex(VkCommandBuffer,VkBuffer,VkDeviceSize,VkIndexType);
void vkDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,int32_t,uint32_t);
void vkIndirect(VkCommandBuffer,VkBuffer,VkDeviceSize,uint32_t,uint32_t);
uint64_t writes(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint64_t material,
 uint64_t slot,const void* ubo,uint64_t uboBytes,const uint64_t* textures,uint64_t branch);
VkResult submit(VkQueue,uint32_t,const VkSubmitInfo*,VkFence,uint64_t route,uint64_t slot,uint64_t image);
VkResult present(VkQueue,const VkPresentInfoKHR*);
void captureRecord(VkCommandBuffer,VkDevice,VkImage,VkFormat,VkExtent2D,
 VkImage,VkFormat,VkExtent2D,VkImage,VkFormat,VkExtent2D,
 const float*,const float*,const float*,uint64_t imageIndex,uint64_t imageGeneration);
int32_t prepareCapture(VkDevice,VkPhysicalDevice);
void shutdownCapture(VkDevice);
}
