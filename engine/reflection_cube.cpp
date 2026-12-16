#include "reflection_lifetime_trace.h"
#include "reflection_cube.h"
#include <algorithm>
#include <stdexcept>
namespace rp977 {
static void check(VkResult r){if(r!=VK_SUCCESS)throw std::runtime_error("RP977 Vulkan allocation/pipeline failed");}
void Cube::image(Image& x,unsigned size,unsigned mips){
 x.size=size;x.mips=mips;
 ctx_->createCubemapImage(size,mips,VK_FORMAT_R16G16B16A16_SFLOAT,
  VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT|VK_IMAGE_USAGE_SAMPLED_BIT|VK_IMAGE_USAGE_TRANSFER_SRC_BIT,x.image,x.memory);
 x.view=ctx_->createCubemapView(x.image,VK_FORMAT_R16G16B16A16_SFLOAT,mips);
}
bool Cube::init(VulkanContext* context,VkRenderPass scenePass){
 if(ctx_||!context||!scenePass)return false;ctx_=context;scenePass_=scenePass;
 try{
  image(raw_,RadianceSize,1);image(irr_,IrradianceSize,1);image(pre_,PrefilterSize,Mips);
  VkImageCreateInfo di{VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO};di.imageType=VK_IMAGE_TYPE_2D;di.format=VK_FORMAT_D32_SFLOAT_S8_UINT;
  di.extent={RadianceSize,RadianceSize,1};di.mipLevels=di.arrayLayers=1;di.samples=VK_SAMPLE_COUNT_1_BIT;di.tiling=VK_IMAGE_TILING_OPTIMAL;
  di.usage=VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT;di.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
  check(vkCreateImage(ctx_->device,&di,nullptr,&depth_));VkMemoryRequirements req{};vkGetImageMemoryRequirements(ctx_->device,depth_,&req);
  VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};ai.allocationSize=req.size;ai.memoryTypeIndex=ctx_->findMemoryType(req.memoryTypeBits,VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
  check(vkAllocateMemory(ctx_->device,&ai,nullptr,&depthMemory_));check(vkBindImageMemory(ctx_->device,depth_,depthMemory_,0));
  VkImageViewCreateInfo dv{VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO};dv.image=depth_;dv.viewType=VK_IMAGE_VIEW_TYPE_2D;dv.format=di.format;
  dv.subresourceRange={VK_IMAGE_ASPECT_DEPTH_BIT,0,1,0,1};check(vkCreateImageView(ctx_->device,&dv,nullptr,&depthView_));
  VkAttachmentDescription at{};at.format=VK_FORMAT_R16G16B16A16_SFLOAT;at.samples=VK_SAMPLE_COUNT_1_BIT;
  at.loadOp=VK_ATTACHMENT_LOAD_OP_DONT_CARE;at.storeOp=VK_ATTACHMENT_STORE_OP_STORE;at.stencilLoadOp=VK_ATTACHMENT_LOAD_OP_DONT_CARE;at.stencilStoreOp=VK_ATTACHMENT_STORE_OP_DONT_CARE;
  at.initialLayout=at.finalLayout=VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
  VkAttachmentReference ar{0,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};VkSubpassDescription sp{};sp.pipelineBindPoint=VK_PIPELINE_BIND_POINT_GRAPHICS;sp.colorAttachmentCount=1;sp.pColorAttachments=&ar;
  VkRenderPassCreateInfo rp{VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO};rp.attachmentCount=1;rp.pAttachments=&at;rp.subpassCount=1;rp.pSubpasses=&sp;
  check(vkCreateRenderPass(ctx_->device,&rp,nullptr,&filterPass_));
  unsigned index=0;
  for(Image* im:{&raw_,&irr_,&pre_})for(unsigned mip=0;mip<im->mips;++mip)for(unsigned face=0;face<6;++face){
   faceViews_[index]=ctx_->createCubemapFaceView(im->image,VK_FORMAT_R16G16B16A16_SFLOAT,face,mip);
   VkImageView attachments[2]={faceViews_[index],depthView_};
   VkFramebufferCreateInfo fb{VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO};fb.renderPass=im==&raw_?scenePass_:filterPass_;
   fb.attachmentCount=im==&raw_?2:1;fb.pAttachments=attachments;fb.width=fb.height=std::max(1u,im->size>>mip);fb.layers=1;
   check(vkCreateFramebuffer(ctx_->device,&fb,nullptr,&framebuffers_[index]));++index;
  }
  VkSamplerCreateInfo sam{VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO};sam.magFilter=sam.minFilter=VK_FILTER_LINEAR;sam.mipmapMode=VK_SAMPLER_MIPMAP_MODE_LINEAR;
  sam.addressModeU=sam.addressModeV=sam.addressModeW=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;sam.maxLod=float(Mips-1);
  check(vkCreateSampler(ctx_->device,&sam,nullptr,&sampler_));
  VkDescriptorSetLayoutBinding binding{0,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr};
  VkDescriptorSetLayoutCreateInfo dsl{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO};dsl.bindingCount=1;dsl.pBindings=&binding;
  check(vkCreateDescriptorSetLayout(ctx_->device,&dsl,nullptr,&filterDSL_));
  VkDescriptorPoolSize ps{VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1};VkDescriptorPoolCreateInfo pool{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};
  pool.maxSets=1;pool.poolSizeCount=1;pool.pPoolSizes=&ps;check(vkCreateDescriptorPool(ctx_->device,&pool,nullptr,&pool_));
  VkDescriptorSetAllocateInfo ds{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};ds.descriptorPool=pool_;ds.descriptorSetCount=1;ds.pSetLayouts=&filterDSL_;
  check(vkAllocateDescriptorSets(ctx_->device,&ds,&filterSet_));
  VkDescriptorImageInfo ii{sampler_,raw_.view,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};VkWriteDescriptorSet w{VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET};
  w.dstSet=filterSet_;w.descriptorCount=1;w.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;w.pImageInfo=&ii;vkUpdateDescriptorSets(ctx_->device,1,&w,0,nullptr);
  VkPushConstantRange push{VK_SHADER_STAGE_VERTEX_BIT|VK_SHADER_STAGE_FRAGMENT_BIT,0,80};VkPipelineLayoutCreateInfo pl{VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO};
  pl.setLayoutCount=1;pl.pSetLayouts=&filterDSL_;pl.pushConstantRangeCount=1;pl.pPushConstantRanges=&push;check(vkCreatePipelineLayout(ctx_->device,&pl,nullptr,&filterLayout_));
  irrPipeline_=pipeline("shaders/irradiance_convolve.frag.spv");prePipeline_=pipeline("shaders/prefilter_env.frag.spv");return true;
 }catch(...){cleanup();return false;}
}
VkPipeline Cube::pipeline(const char* fragment){
 auto v=ctx_->loadShaderFile("shaders/lighting.vert.spv"),f=ctx_->loadShaderFile(fragment);
 VkShaderModule vm=ctx_->createShaderModule(v),fm=VK_NULL_HANDLE;
 try { fm=ctx_->createShaderModule(f); } catch(...) { vkDestroyShaderModule(ctx_->device,vm,nullptr); throw; }
 VkPipelineShaderStageCreateInfo stages[2]{};for(auto& s:stages){s.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;s.pName="main";}
 stages[0].stage=VK_SHADER_STAGE_VERTEX_BIT;stages[0].module=vm;stages[1].stage=VK_SHADER_STAGE_FRAGMENT_BIT;stages[1].module=fm;
 VkPipelineVertexInputStateCreateInfo vi{VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO};
 VkPipelineInputAssemblyStateCreateInfo ia{VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO};ia.topology=VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
 VkPipelineViewportStateCreateInfo vp{VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO};vp.viewportCount=vp.scissorCount=1;
 VkPipelineRasterizationStateCreateInfo rs{VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO};rs.polygonMode=VK_POLYGON_MODE_FILL;rs.lineWidth=1;rs.cullMode=VK_CULL_MODE_NONE;rs.frontFace=VK_FRONT_FACE_COUNTER_CLOCKWISE;
 VkPipelineMultisampleStateCreateInfo ms{VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO};ms.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT;
 VkPipelineDepthStencilStateCreateInfo dep{VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO};
 VkPipelineColorBlendAttachmentState ba{};ba.colorWriteMask=15;
 VkPipelineColorBlendStateCreateInfo blend{VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO};blend.attachmentCount=1;blend.pAttachments=&ba;
 VkDynamicState dynamic[2]={VK_DYNAMIC_STATE_VIEWPORT,VK_DYNAMIC_STATE_SCISSOR};VkPipelineDynamicStateCreateInfo dy{VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO};dy.dynamicStateCount=2;dy.pDynamicStates=dynamic;
 VkGraphicsPipelineCreateInfo ci{VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO};ci.stageCount=2;ci.pStages=stages;ci.pVertexInputState=&vi;ci.pInputAssemblyState=&ia;ci.pViewportState=&vp;
 ci.pRasterizationState=&rs;ci.pMultisampleState=&ms;ci.pDepthStencilState=&dep;ci.pColorBlendState=&blend;ci.pDynamicState=&dy;ci.layout=filterLayout_;ci.renderPass=filterPass_;
 VkPipeline result=VK_NULL_HANDLE;VkResult status=vkCreateGraphicsPipelines(ctx_->device,VK_NULL_HANDLE,1,&ci,nullptr,&result);
 vkDestroyShaderModule(ctx_->device,vm,nullptr);vkDestroyShaderModule(ctx_->device,fm,nullptr);check(status);return result;
}
void Cube::barrier(VkCommandBuffer cmd,const Image& im,VkImageLayout old,VkImageLayout next,VkPipelineStageFlags src,VkPipelineStageFlags dst,VkAccessFlags sa,VkAccessFlags da,unsigned mip,unsigned face){
 VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};b.srcAccessMask=sa;b.dstAccessMask=da;b.oldLayout=old;b.newLayout=next;
 b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;b.image=im.image;b.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,mip,1,face,1};
 vkCmdPipelineBarrier(cmd,src,dst,0,0,nullptr,0,nullptr,1,&b);
}
void Cube::recordFaces(VkCommandBuffer cmd,const std::function<void(VkCommandBuffer,unsigned)>& draw){
 if(!ctx_||faceMask_)throw std::runtime_error("RP977 duplicate/uninitialized capture");
 VkImageMemoryBarrier db{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};db.oldLayout=VK_IMAGE_LAYOUT_UNDEFINED;db.newLayout=VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
 db.dstAccessMask=VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT|VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;db.srcQueueFamilyIndex=db.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
 db.image=depth_;db.subresourceRange={VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT,0,1,0,1};
 vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT|VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT,0,0,nullptr,0,nullptr,1,&db);
 for(unsigned face=0;face<6;++face){
  barrier(cmd,raw_,VK_IMAGE_LAYOUT_UNDEFINED,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,0,VK_ACCESS_COLOR_ATTACHMENT_READ_BIT|VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,0,face);
  VkRenderPassBeginInfo begin{VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO};begin.renderPass=scenePass_;begin.framebuffer=framebuffers_[face];begin.renderArea.extent={RadianceSize,RadianceSize};
  vkCmdBeginRenderPass(cmd,&begin,VK_SUBPASS_CONTENTS_INLINE);
  VkClearAttachment clear[2]{};clear[0].aspectMask=VK_IMAGE_ASPECT_COLOR_BIT;clear[0].colorAttachment=0;clear[1].aspectMask=VK_IMAGE_ASPECT_DEPTH_BIT;clear[1].clearValue.depthStencil={0,0};
  VkClearRect rect{{{0,0},{RadianceSize,RadianceSize}},0,1};vkCmdClearAttachments(cmd,2,clear,1,&rect);
  VkViewport viewport{0,0,float(RadianceSize),float(RadianceSize),0,1};VkRect2D scissor{{0,0},{RadianceSize,RadianceSize}};
  vkCmdSetViewport(cmd,0,1,&viewport);vkCmdSetScissor(cmd,0,1,&scissor);draw(cmd,face);vkCmdEndRenderPass(cmd);
  barrier(cmd,raw_,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,VK_ACCESS_SHADER_READ_BIT,0,face);
  // Shared depth is overwritten in the next face. Order both depth stages.
  db.oldLayout=db.newLayout;db.srcAccessMask=db.dstAccessMask;
  vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT|VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT,VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT|VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT,0,0,nullptr,0,nullptr,1,&db);
  faceMask_|=1u<<face;
  lifetimeTrace(10,{traceBits(this),traceBits(cmd),traceBits(raw_.image),traceBits(raw_.memory),face,faceMask_});
 }
}
bool Cube::recordFilterStep(VkCommandBuffer cmd){
 if(faceMask_!=63||filterStep_>=36)return false;
 const unsigned face=filterStep_%6,mip=filterStep_<6?0:(filterStep_-6)/6;Image& target=filterStep_<6?irr_:pre_;
 unsigned size=std::max(1u,target.size>>mip);
 barrier(cmd,target,VK_IMAGE_LAYOUT_UNDEFINED,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,0,VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,mip,face);
 VkRenderPassBeginInfo begin{VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO};begin.renderPass=filterPass_;begin.framebuffer=framebuffers_[6+filterStep_];begin.renderArea.extent={size,size};
 vkCmdBeginRenderPass(cmd,&begin,VK_SUBPASS_CONTENTS_INLINE);VkViewport vp{0,0,float(size),float(size),0,1};VkRect2D sc{{0,0},{size,size}};
 vkCmdSetViewport(cmd,0,1,&vp);vkCmdSetScissor(cmd,0,1,&sc);vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,filterStep_<6?irrPipeline_:prePipeline_);
 vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,filterLayout_,0,1,&filterSet_,0,nullptr);
 FaceCamera fc{};const float origin[3]={0,0,0};faceCamera(face,origin,.1f,10,fc);float push[20]{};std::memcpy(push,fc.viewProjection,64);push[16]=float(mip)/float(Mips-1);
 vkCmdPushConstants(cmd,filterLayout_,VK_SHADER_STAGE_VERTEX_BIT|VK_SHADER_STAGE_FRAGMENT_BIT,0,80,push);vkCmdDraw(cmd,3,1,0,0);vkCmdEndRenderPass(cmd);
 barrier(cmd,target,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,VK_ACCESS_SHADER_READ_BIT,mip,face);
 lifetimeTrace(11,{traceBits(this),traceBits(cmd),traceBits(raw_.image),traceBits(target.image),traceBits(target.memory),filterStep_,face,mip});
 ++filterStep_;return true;
}
void Cube::cleanup(){
 if(!ctx_)return;lifetimeTrace(12,{traceBits(this),traceBits(raw_.image),traceBits(raw_.memory),traceBits(irr_.image),traceBits(irr_.memory),traceBits(pre_.image),traceBits(pre_.memory)});VkDevice d=ctx_->device;
 for(auto p:{irrPipeline_,prePipeline_})if(p)vkDestroyPipeline(d,p,nullptr);
 if(filterLayout_)vkDestroyPipelineLayout(d,filterLayout_,nullptr);if(pool_)vkDestroyDescriptorPool(d,pool_,nullptr);if(filterDSL_)vkDestroyDescriptorSetLayout(d,filterDSL_,nullptr);
 for(auto fb:framebuffers_)if(fb)vkDestroyFramebuffer(d,fb,nullptr);
 for(auto v:faceViews_)if(v)vkDestroyImageView(d,v,nullptr);
 if(depthView_)vkDestroyImageView(d,depthView_,nullptr);if(depth_)vkDestroyImage(d,depth_,nullptr);if(depthMemory_)vkFreeMemory(d,depthMemory_,nullptr);
 for(auto* im:{&raw_,&irr_,&pre_}){if(im->view)vkDestroyImageView(d,im->view,nullptr);if(im->image)vkDestroyImage(d,im->image,nullptr);if(im->memory)vkFreeMemory(d,im->memory,nullptr);}
 if(sampler_)vkDestroySampler(d,sampler_,nullptr);if(filterPass_)vkDestroyRenderPass(d,filterPass_,nullptr);
 lifetimeTrace(13,{traceBits(this)});
 *this=Cube{};
}
}
