#pragma once
#include "joint_recorder_vulkan.h"
// Optional validation payload extension 1; C structs and exported ABI unchanged.
namespace jr {
enum InputKind : uint64_t { INPUT_BYTES=28, INPUT_WRITE=29, PIPELINE_STATE=30,
 VIEWPORT_STATE=31, SCISSOR_STATE=32, PUSH_BYTES=33, NONINDEXED_DRAW=34, SCENE_DESCRIPTOR=35, SCENE_DESCRIPTOR_USE=36 };
uint64_t observationEpoch();
void inputSceneDescriptors(VkDevice,uint32_t,const VkWriteDescriptorSet*);
void inputSceneBind(VkCommandBuffer,VkPipelineLayout,VkDescriptorSet);
void inputAfterWrite(uint64_t role,uint64_t buffer,const void*,uint64_t bytes);
VkResult inputCreatePipelines(VkDevice,VkPipelineCache,uint32_t,const VkGraphicsPipelineCreateInfo*,const VkAllocationCallbacks*,VkPipeline*);
void inputDestroyPipeline(VkDevice,VkPipeline,const VkAllocationCallbacks*);
void inputPipeline(uint64_t);
void inputViewport(VkCommandBuffer,uint32_t,uint32_t,const VkViewport*);
void inputScissor(VkCommandBuffer,uint32_t,uint32_t,const VkRect2D*);
void inputPush(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*);
void inputDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t);
}
