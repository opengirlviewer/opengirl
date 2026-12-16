#pragma once
#include "skin_pos16.h"
#include "vk_context.h"
#include "skin_vertex_gpu_input.h"
// Clone the exact raster/depth/fragment state; change only input ABI + position decode.
inline void createSkinPos16Pipeline(VulkanContext* ctx,VkGraphicsPipelineCreateInfo& pci,
    VkPipelineShaderStageCreateInfo& stage,VkVertexInputBindingDescription& binding,
    VkVertexInputAttributeDescription* attrs,const char* path,VkPipeline& out) {
    const auto savedStage=stage;const auto savedBinding=binding;
    VkVertexInputAttributeDescription saved[7];std::memcpy(saved,attrs,sizeof(saved));
    // VQUANT: the 80 B position16 record derives from the legacy 84 B record, never from the
    // production (possibly quantised) one.
    skinnedVertexInputFor(false,binding,*reinterpret_cast<VkVertexInputAttributeDescription(*)[7]>(attrs));
    const auto code=ctx->loadShaderFile(path);const auto module=ctx->createShaderModule(code);
    stage.module=module;binding.stride=sizeof(SkinnedPBRVertex16);
    attrs[0].format=VK_FORMAT_R16G16B16A16_SNORM;
    for(int i=1;i<7;++i)attrs[i].offset-=4;
    VK_CHECK(vkCreateGraphicsPipelines(ctx->device,VK_NULL_HANDLE,1,&pci,nullptr,&out));
    stage=savedStage;binding=savedBinding;std::memcpy(attrs,saved,sizeof(saved));
    vkDestroyShaderModule(ctx->device,module,nullptr);
}
