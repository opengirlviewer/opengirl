#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "ui_frost.h"
#include <algorithm>
#include <cstdio>
#include <cstdlib>
namespace {
void barrier(VkCommandBuffer cmd,VkImage image,VkImageLayout oldLayout,VkImageLayout newLayout,
 VkAccessFlags src,VkAccessFlags dst,VkPipelineStageFlags from,VkPipelineStageFlags to){
 VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};b.oldLayout=oldLayout;b.newLayout=newLayout;
 b.srcAccessMask=src;b.dstAccessMask=dst;b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
 b.image=image;b.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};
 vkCmdPipelineBarrier(cmd,from,to,0,0,nullptr,0,nullptr,1,&b);
}
}
void UiFrostPass::initialize(){
 VkDescriptorSetLayoutBinding bindings[2]{};
 bindings[0]={0,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1,VK_SHADER_STAGE_COMPUTE_BIT,nullptr};
 bindings[1]={1,VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,1,VK_SHADER_STAGE_COMPUTE_BIT,nullptr};
 VkDescriptorSetLayoutCreateInfo layout{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO};layout.bindingCount=2;layout.pBindings=bindings;
 VK_CHECK(vkCreateDescriptorSetLayout(ctx->device,&layout,nullptr,&computeLayout));
 bindings[0].stageFlags=VK_SHADER_STAGE_FRAGMENT_BIT;layout.bindingCount=1;
 VK_CHECK(vkCreateDescriptorSetLayout(ctx->device,&layout,nullptr,&displayLayout));
 VkDescriptorPoolSize sizes[2]={{VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,2*kEngineFramesInFlight},{VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,kEngineFramesInFlight}};
 VkDescriptorPoolCreateInfo p{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};p.maxSets=2*kEngineFramesInFlight;p.poolSizeCount=2;p.pPoolSizes=sizes;
 VK_CHECK(vkCreateDescriptorPool(ctx->device,&p,nullptr,&pool));
 for(auto& slot:slots){
  VkDescriptorSetLayout layouts[]={computeLayout,displayLayout};VkDescriptorSet sets[2]{};
  VkDescriptorSetAllocateInfo a{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};a.descriptorPool=pool;a.descriptorSetCount=2;a.pSetLayouts=layouts;
  VK_CHECK(vkAllocateDescriptorSets(ctx->device,&a,sets));slot.compute=sets[0];slot.display=sets[1];
 }
 VkSamplerCreateInfo s{VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO};s.magFilter=s.minFilter=VK_FILTER_LINEAR;
 s.mipmapMode=VK_SAMPLER_MIPMAP_MODE_NEAREST;s.addressModeU=s.addressModeV=s.addressModeW=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;s.maxLod=0;
 VK_CHECK(vkCreateSampler(ctx->device,&s,nullptr,&sampler));
 VkPushConstantRange push{VK_SHADER_STAGE_COMPUTE_BIT,0,4};
 VkPipelineLayoutCreateInfo pl{VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO};pl.setLayoutCount=1;pl.pSetLayouts=&computeLayout;pl.pushConstantRangeCount=1;pl.pPushConstantRanges=&push;
 VK_CHECK(vkCreatePipelineLayout(ctx->device,&pl,nullptr,&pipelineLayout));
 VkShaderModule shader=ctx->createShaderModule(ctx->loadShaderFile("shaders/ui_frost.comp.spv"));
 VkComputePipelineCreateInfo cp{VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO};cp.layout=pipelineLayout;
 cp.stage={VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO};cp.stage.stage=VK_SHADER_STAGE_COMPUTE_BIT;cp.stage.module=shader;cp.stage.pName="main";
 VK_CHECK(vkCreateComputePipelines(ctx->device,VK_NULL_HANDLE,1,&cp,nullptr,&pipeline));vkDestroyShaderModule(ctx->device,shader,nullptr);
 VkPhysicalDeviceProperties props{};vkGetPhysicalDeviceProperties(ctx->physicalDevice,&props);timestampPeriod=props.limits.timestampPeriod;
 uint32_t count=0;vkGetPhysicalDeviceQueueFamilyProperties(ctx->physicalDevice,&count,nullptr);
 std::vector<VkQueueFamilyProperties> families(count);vkGetPhysicalDeviceQueueFamilyProperties(ctx->physicalDevice,&count,families.data());
 timestampBits=families.at(ctx->graphicsQueueFamily).timestampValidBits;
 if(timestampBits){VkQueryPoolCreateInfo q{VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO};q.queryType=VK_QUERY_TYPE_TIMESTAMP;q.queryCount=2*kEngineFramesInFlight;
  VK_CHECK(vkCreateQueryPool(ctx->device,&q,nullptr,&queries));}
}
void UiFrostPass::release(Slot& s){
 if(s.sourceView)vkDestroyImageView(ctx->device,s.sourceView,nullptr);
 if(s.blurView)vkDestroyImageView(ctx->device,s.blurView,nullptr);
 if(s.source)vkDestroyImage(ctx->device,s.source,nullptr);
 if(s.blur)vkDestroyImage(ctx->device,s.blur,nullptr);
 if(s.sourceMemory)vkFreeMemory(ctx->device,s.sourceMemory,nullptr);
 if(s.blurMemory)vkFreeMemory(ctx->device,s.blurMemory,nullptr);
 const auto compute=s.compute,display=s.display;s={};s.compute=compute;s.display=display;
}
void UiFrostPass::prepare(Slot& s,VkExtent2D extent,VkFormat format){
 if(s.extent.width==extent.width&&s.extent.height==extent.height&&s.format==format)return;
 release(s);s.extent=extent;s.format=format;
 // Raw encoded swapchain bytes are copied into a compatible UNORM image.
 // Sampling this image matches the overlay's existing UNORM color space.
 VkFormat unorm=format==VK_FORMAT_B8G8R8A8_SRGB?VK_FORMAT_B8G8R8A8_UNORM:format==VK_FORMAT_R8G8B8A8_SRGB?VK_FORMAT_R8G8B8A8_UNORM:format;
 ctx->createImage(extent.width,extent.height,unorm,VK_IMAGE_TILING_OPTIMAL,VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT,
  VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,s.source,s.sourceMemory);
 ctx->createImage((extent.width+1)/2,(extent.height+1)/2,VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_TILING_OPTIMAL,VK_IMAGE_USAGE_STORAGE_BIT|VK_IMAGE_USAGE_SAMPLED_BIT,
  VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,s.blur,s.blurMemory);
 s.sourceView=ctx->createImageView(s.source,unorm,VK_IMAGE_ASPECT_COLOR_BIT);
 s.blurView=ctx->createImageView(s.blur,VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_ASPECT_COLOR_BIT);
 VkDescriptorImageInfo images[3]={{sampler,s.sourceView,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL},
  {VK_NULL_HANDLE,s.blurView,VK_IMAGE_LAYOUT_GENERAL},{sampler,s.blurView,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL}};
 VkWriteDescriptorSet writes[3]{};
 for(int i=0;i<3;++i){auto& w=writes[i];w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;w.dstSet=i==2?s.display:s.compute;
  w.dstBinding=i==1?1:0;w.descriptorCount=1;w.descriptorType=i==1?VK_DESCRIPTOR_TYPE_STORAGE_IMAGE:VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;w.pImageInfo=&images[i];}
 vkUpdateDescriptorSets(ctx->device,3,writes,0,nullptr);
}
VkDescriptorSet UiFrostPass::record(VulkanContext* context,VkCommandBuffer cmd,VkImage swap,VkFormat format,VkExtent2D extent,uint32_t fi,float percent,bool panels){
 ctx=context;fi%=kEngineFramesInFlight;auto& s=slots[fi];++frame;
 static const bool trace=[](){const char* e=og_getenv("OPENGIRL_UI_FROST_TRACE");return e&&e[0]=='1';}();
 double previous=-1;const float previousPercent=s.percent;
 if(trace&&queries&&s.queried){
  uint64_t values[4]{};const auto rc=vkGetQueryPoolResults(ctx->device,queries,2*fi,2,sizeof(values),values,16,VK_QUERY_RESULT_64_BIT|VK_QUERY_RESULT_WITH_AVAILABILITY_BIT);
  if(rc==VK_SUCCESS&&values[1]&&values[3]){
   const uint64_t mask=timestampBits>=64?~uint64_t(0):(uint64_t(1)<<timestampBits)-1;
   previous=double((values[2]-values[0])&mask)*timestampPeriod/1e6;
  }
 }s.queried=false;
 const bool enabled=UiFrost::schedule(percent,panels)&&extent.width&&extent.height;
 if(trace)std::printf("[FG1] frame=%llu percent=%.3f panels=%d dispatch=%d previousPercent=%.3f previousBlurMs=%.6f\n",
  (unsigned long long)frame,percent,panels?1:0,enabled?1:0,previousPercent,previous);
 // Zero returns before allocation, transitions, copies, timestamps or dispatch.
 if(!enabled)return VK_NULL_HANDLE;
 if(!pipeline)initialize();prepare(s,extent,format);
 if(trace&&queries){vkCmdResetQueryPool(cmd,queries,2*fi,2);// Begin after prior scene work completes. The following ALL_COMMANDS -> TRANSFER
 // copy barrier orders the copy after this timestamp, so the interval excludes
 // preceding scene work rather than charging its tail to the optional blur.
 vkCmdWriteTimestamp(cmd,VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,queries,2*fi);}
 barrier(cmd,swap,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,VK_ACCESS_MEMORY_WRITE_BIT,VK_ACCESS_TRANSFER_READ_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT);
 barrier(cmd,s.source,VK_IMAGE_LAYOUT_UNDEFINED,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,0,VK_ACCESS_TRANSFER_WRITE_BIT,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT);
 VkImageCopy copy{};copy.srcSubresource=copy.dstSubresource={VK_IMAGE_ASPECT_COLOR_BIT,0,0,1};copy.extent={extent.width,extent.height,1};
 vkCmdCopyImage(cmd,swap,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,s.source,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,1,&copy);
 barrier(cmd,swap,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_ACCESS_TRANSFER_READ_BIT,VK_ACCESS_COLOR_ATTACHMENT_READ_BIT|VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT);
 barrier(cmd,s.source,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,VK_ACCESS_TRANSFER_WRITE_BIT,VK_ACCESS_SHADER_READ_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT);
 barrier(cmd,s.blur,VK_IMAGE_LAYOUT_UNDEFINED,VK_IMAGE_LAYOUT_GENERAL,0,VK_ACCESS_SHADER_WRITE_BIT,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT);
 vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_COMPUTE,pipeline);
 vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_COMPUTE,pipelineLayout,0,1,&s.compute,0,nullptr);
 const float radius=1+UiFrost::clampPercent(percent)*.3f;
 vkCmdPushConstants(cmd,pipelineLayout,VK_SHADER_STAGE_COMPUTE_BIT,0,4,&radius);
 vkCmdDispatch(cmd,((extent.width+1)/2+7)/8,((extent.height+1)/2+7)/8,1);
 barrier(cmd,s.blur,VK_IMAGE_LAYOUT_GENERAL,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,VK_ACCESS_SHADER_WRITE_BIT,VK_ACCESS_SHADER_READ_BIT,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT);
 if(trace&&queries){vkCmdWriteTimestamp(cmd,VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,queries,2*fi+1);s.queried=true;s.percent=percent;}
 return s.display;
}
void UiFrostPass::cleanup(){
 if(!ctx)return;for(auto& s:slots)release(s);
 if(queries)vkDestroyQueryPool(ctx->device,queries,nullptr);
 if(pipeline)vkDestroyPipeline(ctx->device,pipeline,nullptr);
 if(pipelineLayout)vkDestroyPipelineLayout(ctx->device,pipelineLayout,nullptr);
 if(sampler)vkDestroySampler(ctx->device,sampler,nullptr);
 if(pool)vkDestroyDescriptorPool(ctx->device,pool,nullptr);
 if(computeLayout)vkDestroyDescriptorSetLayout(ctx->device,computeLayout,nullptr);
 if(displayLayout)vkDestroyDescriptorSetLayout(ctx->device,displayLayout,nullptr);
 *this=UiFrostPass{};
}
