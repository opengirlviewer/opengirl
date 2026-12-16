#pragma once
// FG1: PIN_ENGINE. Per-FIF-slot images/descriptors/queries are reused only after
// that slot's existing fence. No ImGui context, callbacks, shared style or scene.
#include "vk_context.h"
#include "renderer_types.h"
#include "ui_frost_policy.h"
class UiFrostPass {
public:
 VkDescriptorSet record(VulkanContext*,VkCommandBuffer,VkImage,VkFormat,VkExtent2D,uint32_t,float,bool);
 void cleanup();
private:
 struct Slot {
  VkImage source=VK_NULL_HANDLE,blur=VK_NULL_HANDLE;
  VkDeviceMemory sourceMemory=VK_NULL_HANDLE,blurMemory=VK_NULL_HANDLE;
  VkImageView sourceView=VK_NULL_HANDLE,blurView=VK_NULL_HANDLE;
  VkDescriptorSet compute=VK_NULL_HANDLE,display=VK_NULL_HANDLE;
  VkExtent2D extent{};VkFormat format=VK_FORMAT_UNDEFINED;bool queried=false;float percent=0;
 };
 VulkanContext* ctx=nullptr;Slot slots[kEngineFramesInFlight]{};
 VkDescriptorPool pool=VK_NULL_HANDLE;VkDescriptorSetLayout computeLayout=VK_NULL_HANDLE,displayLayout=VK_NULL_HANDLE;
 VkPipelineLayout pipelineLayout=VK_NULL_HANDLE;VkPipeline pipeline=VK_NULL_HANDLE;
 VkSampler sampler=VK_NULL_HANDLE;VkQueryPool queries=VK_NULL_HANDLE;
 float timestampPeriod=0;uint32_t timestampBits=0;uint64_t frame=0;
 void initialize();void release(Slot&);void prepare(Slot&,VkExtent2D,VkFormat);
};
