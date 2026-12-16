#pragma once
#include <vulkan/vulkan.h>
#include <array>
#include <vector>
#include <limits>
#include <stdexcept>
#include "reflection_bindings.h"
#include "scene_descriptor_budget.h"

namespace rp977 {
// Six complete copies of the actual layout, including bindings not read by
// capture shaders (for example far-shadow sampler29). No mirrored counts.
inline std::vector<VkDescriptorPoolSize> captureDescriptorPoolSizes(
 const std::vector<VkDescriptorSetLayoutBinding>& bindings) {
 std::vector<VkDescriptorPoolSize> sizes;
 for(const auto& binding:bindings){
  auto found=sizes.end();
  for(auto it=sizes.begin();it!=sizes.end();++it)if(it->type==binding.descriptorType){found=it;break;}
  const uint64_t count=uint64_t(binding.descriptorCount)*6+(found==sizes.end()?0:found->descriptorCount);
  if(count>std::numeric_limits<uint32_t>::max())throw std::overflow_error("capture descriptor pool count");
  if(found==sizes.end())sizes.push_back({binding.descriptorType,uint32_t(count)});
  else found->descriptorCount=uint32_t(count);
 }
 return sizes;
}

inline void writeCaptureDescriptors(VkDevice device,VkDescriptorSet source,
 VkDescriptorSet target,const VkDescriptorBufferInfo (&infos)[4]) {
 const unsigned bindings[]={0,5,6,RP977_SELECTION_BINDING};
 VkWriteDescriptorSet writes[4]{};
 for(unsigned i=0;i<4;++i){
  auto& w=writes[i];w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
  w.dstSet=target;w.dstBinding=bindings[i];w.descriptorCount=1;
  w.descriptorType=(i==0||i==3)?VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER:VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
  w.pBufferInfo=&infos[i];
 }
 // Copy actual source-slot images. Private capture shaders do not consume the
 // unused skinned/XMAT bindings. Counts are explicit, independent of numbering.
 const unsigned copyBindings[]={1,2,3,4,12,RP977_IRRADIANCE_BINDING,RP977_PREFILTER_BINDING};
 const unsigned copyCounts[]={1,1,1,1,2,16,16};
 VkCopyDescriptorSet copies[7]{};
 for(unsigned i=0;i<7;++i){
  auto& c=copies[i];c.sType=VK_STRUCTURE_TYPE_COPY_DESCRIPTOR_SET;
  c.srcSet=source;c.dstSet=target;c.srcBinding=c.dstBinding=copyBindings[i];
  c.descriptorCount=copyCounts[i];
 }
 vkUpdateDescriptorSets(device,4,writes,7,copies);
}
}
