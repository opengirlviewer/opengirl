#pragma once
#include "vk_context.h"
#include "renderer_types.h"
#include "reflection_bindings.h"
#include <cstring>
#include <stdexcept>
namespace rp977 {
struct SelectionData { float centerRadius[4]{};uint32_t generationFlags[4]{}; };
constexpr unsigned SelectionCount=16;
constexpr unsigned SelectionBytes=sizeof(SelectionData)*SelectionCount;
// [INDOOR] GAP row e, after the slots (std140): uvec4 count, vec4 k (x sky, y hemisphere),
// IndoorMax x {vec4 centre; vec4 axis[3]; vec4 fill} (axis.w = half extent incl. E1 eps; fill.rgb = F2
// one-bounce fill, Viewer/IndoorVolumes.hs). Zero = no box = today's shading.
constexpr unsigned IndoorMax=16;
constexpr unsigned IndoorFloats=20;
constexpr unsigned IndoorBytes=32+IndoorMax*IndoorFloats*4;
constexpr unsigned UboBytes=SelectionBytes+IndoorBytes;
static_assert(sizeof(SelectionData)==32,"RP977 std140");
class Selection {
public:
 void init(VulkanContext* ctx,VkDescriptorSet* scene,VkDescriptorSet* hud){
  ctx_=ctx;
  // HUD descriptors retain their original fallback images: use immutable zero readiness.
  ctx_->createVkBuffer(UboBytes,VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,hudBuffer_,hudMemory_);
  void* zero=nullptr;
  if(vkMapMemory(ctx_->device,hudMemory_,0,UboBytes,0,&zero)!=VK_SUCCESS)throw std::runtime_error("RP977 HUD selection map");
  std::memset(zero,0,UboBytes);vkUnmapMemory(ctx_->device,hudMemory_);
  for(unsigned slot=0;slot<kEngineFramesInFlight;++slot){
   ctx_->createVkBuffer(UboBytes,VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,buffers_[slot],memory_[slot]);
   if(vkMapMemory(ctx_->device,memory_[slot],0,UboBytes,0,&mapped_[slot])!=VK_SUCCESS)throw std::runtime_error("RP977 selection map");
   std::memset(mapped_[slot],0,UboBytes);
   for(VkDescriptorSet target:{scene[slot],hud[slot]}){
    VkDescriptorBufferInfo bi{target==scene[slot]?buffers_[slot]:hudBuffer_,0,UboBytes};VkWriteDescriptorSet w{VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET};
    w.dstSet=target;w.dstBinding=RP977_SELECTION_BINDING;w.descriptorCount=1;w.descriptorType=VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;w.pBufferInfo=&bi;
    VkCopyDescriptorSet copies[32]{};for(unsigned i=0;i<32;++i){auto& c=copies[i];c.sType=VK_STRUCTURE_TYPE_COPY_DESCRIPTOR_SET;c.srcSet=scene[slot];c.srcBinding=2+i/16;c.dstSet=target;c.dstBinding=RP977_IRRADIANCE_BINDING+i/16;c.dstArrayElement=i%16;c.descriptorCount=1;}
    vkUpdateDescriptorSets(ctx_->device,1,&w,32,copies);
   }
  }
 }
 // Only the caller's already fence-retired frame slot may be updated. Descriptor
 // image references must remain live through every submission of that slot.
 void update(unsigned slot,unsigned index,VkDescriptorSet scene,const SelectionData& data,
             VkSampler sampler,VkImageView irradiance,VkImageView prefiltered){
  if(!ctx_||slot>=kEngineFramesInFlight||index>=SelectionCount||!sampler||!irradiance||!prefiltered)throw std::runtime_error("RP977 invalid selection");
  SelectionData bound=data;
  // Slot0.w belongs to the same-frame sky descriptor, not the local generation.
  bound.generationFlags[3]=static_cast<SelectionData*>(mapped_[slot])[index].generationFlags[3];
  std::memcpy(static_cast<char*>(mapped_[slot])+index*32,&bound,32);
  VkDescriptorImageInfo info[2]={{sampler,irradiance,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL},{sampler,prefiltered,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL}};
  VkWriteDescriptorSet writes[2]{};for(unsigned i=0;i<2;++i){auto& w=writes[i];w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;w.dstSet=scene;w.dstBinding=RP977_IRRADIANCE_BINDING+i;w.dstArrayElement=index;w.descriptorCount=1;w.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;w.pImageInfo=&info[i];}
  vkUpdateDescriptorSets(ctx_->device,2,writes,0,nullptr);
 }
 void sky(unsigned slot,VkDescriptorSet scene,const VkDescriptorImageInfo& irradiance,const VkDescriptorImageInfo& prefiltered){
  if(!ctx_||slot>=kEngineFramesInFlight)throw std::runtime_error("RP977 sky slot");
  VkWriteDescriptorSet writes[34]{};
  for(unsigned i=0;i<34;++i){auto& w=writes[i];w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;w.dstSet=scene;
   w.dstBinding=i<2?2+i:RP977_IRRADIANCE_BINDING+(i-2)/16;w.dstArrayElement=i<2?0:(i-2)%16;
   w.descriptorCount=1;w.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
   w.pImageInfo=(i<2?(i&1):((i-2)/16))?&prefiltered:&irradiance;}
  vkUpdateDescriptorSets(ctx_->device,34,writes,0,nullptr);
  static_cast<SelectionData*>(mapped_[slot])[0].generationFlags[3]=1; // completed sky bound above
 }
 void disable(unsigned slot){if(ctx_&&slot<kEngineFramesInFlight)std::memset(mapped_[slot],0,UboBytes);}
 // [INDOOR] Same fence-retired slot as update(), called after disable(); count 0 leaves the zeros.
 void indoor(unsigned slot,uint32_t count,const float k[2],const float* boxes){
  if(!ctx_||slot>=kEngineFramesInFlight||!count||!boxes)return;
  if(count>IndoorMax)count=IndoorMax;
  char* base=static_cast<char*>(mapped_[slot])+SelectionBytes;
  const uint32_t header[4]={count,0,0,0};const float kv[4]={k[0],k[1],0.0f,0.0f};
  std::memcpy(base,header,16);std::memcpy(base+16,kv,16);std::memcpy(base+32,boxes,size_t(count)*IndoorFloats*4);
 }
 void cleanup(){if(!ctx_)return;for(unsigned s=0;s<kEngineFramesInFlight;++s){if(mapped_[s])vkUnmapMemory(ctx_->device,memory_[s]);if(buffers_[s])vkDestroyBuffer(ctx_->device,buffers_[s],nullptr);if(memory_[s])vkFreeMemory(ctx_->device,memory_[s],nullptr);}if(hudBuffer_)vkDestroyBuffer(ctx_->device,hudBuffer_,nullptr);if(hudMemory_)vkFreeMemory(ctx_->device,hudMemory_,nullptr);hudBuffer_=VK_NULL_HANDLE;hudMemory_=VK_NULL_HANDLE;ctx_=nullptr;for(unsigned s=0;s<kEngineFramesInFlight;++s){buffers_[s]=VK_NULL_HANDLE;memory_[s]=VK_NULL_HANDLE;mapped_[s]=nullptr;}}
private:
 VkBuffer hudBuffer_=VK_NULL_HANDLE;VkDeviceMemory hudMemory_=VK_NULL_HANDLE;
 VulkanContext* ctx_=nullptr;VkBuffer buffers_[kEngineFramesInFlight]{};VkDeviceMemory memory_[kEngineFramesInFlight]{};void* mapped_[kEngineFramesInFlight]{};
};
}
