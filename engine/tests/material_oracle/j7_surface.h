#pragma once
#include <vulkan/vulkan.h>
#include <stddef.h>
namespace jr {
// Only direct, unskinned no-cull pipelines: route1 G-buffer, route2 forward.
void j7SurfaceCreated(unsigned,VkPipeline,const VkGraphicsPipelineCreateInfo&,VkShaderModule,const void*,size_t,VkShaderModule,const void*,size_t);
bool j7ExportSurface();
}
