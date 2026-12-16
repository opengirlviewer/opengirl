#pragma once
#include <vulkan/vulkan.h>
#include <stddef.h>
namespace jr {
void j7ShadowCreated(VkPipeline,const VkGraphicsPipelineCreateInfo&,VkShaderModule,
 const void*,size_t,VkShaderModule,const void*,size_t);
void j7SamplerCreated(uint32_t,VkSampler,const VkSamplerCreateInfo&);
bool j7ExportShader();
}
