#pragma once
#include "joint_objects.h"
namespace jr {
// Named actual initialization scopes: 1 IBL, 2 static defaults, 3 persistent staging, 4 chunk timeline, 5 SSAO noise/dependencies. No added wait.
struct ResourcePreludeScope { bool acquired=false; uint64_t role=0; explicit ResourcePreludeScope(uint64_t role=1); ~ResourcePreludeScope(); };
bool resourcePreludeActive();
uint64_t resourcePreludeBytes();
uint64_t resourcePreludeCount();
void resourcePreludeExport();
void resourcePreludeBegin(VkCommandBuffer,const VkCommandBufferBeginInfo*,VkResult);
void resourcePreludeEnd(VkCommandBuffer,VkResult);
void resourcePreludeSubmit(VkQueue,uint32_t,const VkSubmitInfo*,VkFence,VkResult);
void resourcePreludeIdle(VkQueue,VkResult);
void resourcePreludeUpload(VkBuffer,VkDeviceMemory,uint64_t,uint64_t,const void*);
void resourcePreludePipelineState(uint64_t,uint64_t,const uint64_t*,const uint64_t*,const void*,uint32_t);
void resourcePreludeRenderPass(VkRenderPass,const VkRenderPassCreateInfo*);
void resourcePreludeMemoryType(uint32_t,VkMemoryPropertyFlags);
VkResult resourcePreludeMap(VkDevice,VkDeviceMemory,VkDeviceSize,VkDeviceSize,VkMemoryMapFlags,void**);
void resourcePreludeUnmap(VkDevice,VkDeviceMemory);
void resourcePreludeMemory(VkBuffer,VkDeviceMemory,uint64_t,uint32_t,VkMemoryPropertyFlags);
void resourcePreludeBarrier(VkCommandBuffer,VkPipelineStageFlags,VkPipelineStageFlags,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t,const VkImageMemoryBarrier*);
void resourcePreludeCopy(VkCommandBuffer,VkBuffer,VkImage,VkImageLayout,uint32_t,const VkBufferImageCopy*);
void resourcePreludePass(VkCommandBuffer,const VkRenderPassBeginInfo*,VkSubpassContents);
void resourcePreludeEndPass(VkCommandBuffer);
void resourcePreludePipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline);
void resourcePreludeBind(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*);
void resourcePreludePush(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*);
void resourcePreludeDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t);
void resourcePreludeViewport(VkCommandBuffer,uint32_t,uint32_t,const VkViewport*);
void resourcePreludeScissor(VkCommandBuffer,uint32_t,uint32_t,const VkRect2D*);
// Selected runtime single-pixel producers. No persistent allocation or extra Vulkan synchronization.
void resourceQueuedWrite(uint64_t,VkBuffer,VkDeviceMemory,const void*,uint64_t,uint64_t,VkImage,uint32_t,uint32_t,uint32_t,bool,bool);
void resourceQueuedCopy(VkCommandBuffer,VkBuffer,VkImage,VkImageLayout,uint32_t,const VkBufferImageCopy*);
void resourceQueuedBarrier(VkCommandBuffer,VkPipelineStageFlags,VkPipelineStageFlags,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t,const VkImageMemoryBarrier*);
void resourceQueuedSubmission(VkQueue,const VkSubmitInfo*,VkFence,VkResult);
void resourceQueuedCompletion(uint64_t,uint64_t,uint64_t,VkResult);
void resourcePreludeTimeline(VkSemaphore,const VkSemaphoreCreateInfo*,VkResult);
void resourceQueuedClose(uint64_t,uint64_t);
void resourceComputePipelineCreated(const VkComputePipelineCreateInfo&,VkPipeline,VkResult);
void resourceQueuedPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline);
void resourceQueuedBind(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*);
void resourceQueuedPush(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*);
void resourceQueuedDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t);
}
