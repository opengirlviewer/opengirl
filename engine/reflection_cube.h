#pragma once
#include "vk_context.h"
#include "reflection_capture_math.h"
#include <array>
#include <functional>
namespace rp977 {
/* One unpublished immutable generation. Owner retains it through all queued
 * GPU uses; cleanup is allowed only at an already-completed lifetime boundary.
 * No waits or queue submissions here: work belongs to the engine frame command. */
class Cube {
public:
 static constexpr uint32_t RadianceSize=128, IrradianceSize=32, PrefilterSize=128, Mips=5;
 bool init(VulkanContext* context,VkRenderPass scenePass);
 void cleanup();
 void recordFaces(VkCommandBuffer cmd,const std::function<void(VkCommandBuffer,unsigned)>& draw);
 bool recordFilterStep(VkCommandBuffer cmd); // exactly one face/mip; false if already complete
 bool recordedComplete()const{return faceMask_==63&&filterStep_==36;}
 VkImageView irradiance()const{return irr_.view;}
 VkImageView prefiltered()const{return pre_.view;}
 VkImage radianceImage()const{return raw_.image;}
 VkSampler sampler()const{return sampler_;}
 uint32_t faceMask()const{return faceMask_;}
private:
 struct Image {VkImage image=VK_NULL_HANDLE;VkDeviceMemory memory=VK_NULL_HANDLE;VkImageView view=VK_NULL_HANDLE;unsigned mips=1,size=0;};
 VulkanContext* ctx_=nullptr;VkRenderPass scenePass_=VK_NULL_HANDLE,filterPass_=VK_NULL_HANDLE;
 Image raw_,irr_,pre_;VkImage depth_=VK_NULL_HANDLE;VkDeviceMemory depthMemory_=VK_NULL_HANDLE;VkImageView depthView_=VK_NULL_HANDLE;
 std::array<VkImageView,42> faceViews_{};std::array<VkFramebuffer,42> framebuffers_{};
 VkDescriptorSetLayout filterDSL_=VK_NULL_HANDLE;VkDescriptorPool pool_=VK_NULL_HANDLE;VkDescriptorSet filterSet_=VK_NULL_HANDLE;
 VkPipelineLayout filterLayout_=VK_NULL_HANDLE;VkPipeline irrPipeline_=VK_NULL_HANDLE,prePipeline_=VK_NULL_HANDLE;
 VkSampler sampler_=VK_NULL_HANDLE;uint32_t faceMask_=0,filterStep_=0;
 void image(Image&,unsigned,unsigned);
 void barrier(VkCommandBuffer,const Image&,VkImageLayout,VkImageLayout,VkPipelineStageFlags,VkPipelineStageFlags,VkAccessFlags,VkAccessFlags,unsigned,unsigned);
 VkPipeline pipeline(const char* fragment);
};
}
