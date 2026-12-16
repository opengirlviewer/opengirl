#include "joint_objects.h"
#include "joint_resource_digest.h"
#include <algorithm>
#include <cstring>
namespace jr {
VkResult resourceCreateShader(VkDevice d,const VkShaderModuleCreateInfo* ci,const VkAllocationCallbacks* a,VkShaderModule* out){
 auto result=::vkCreateShaderModule(d,ci,a,out);if(result!=VK_SUCCESS || !ci || !out)return result;
 uint64_t w[16]{bits(*out),bits(d),ci->codeSize,ci->flags};
 bool known=!ci->pNext && ci->pCode && ci->codeSize>=20 && ci->codeSize<=1048576 && ci->codeSize%4==0;
 if(known){resourceDigest(ci->pCode,ci->codeSize,reinterpret_cast<unsigned char*>(&w[4]));w[8]=ci->pCode[0];known=w[8]==0x07230203;}
 w[15]=known;objectRetain(11,w,true);return result;
}
void resourceDestroyShader(VkDevice d,VkShaderModule h,const VkAllocationCallbacks* a){objectRetire(11,bits(h));::vkDestroyShaderModule(d,h,a);}
VkResult resourceCreateSetLayout(VkDevice d,const VkDescriptorSetLayoutCreateInfo* ci,const VkAllocationCallbacks* a,VkDescriptorSetLayout* out){
 auto result=::vkCreateDescriptorSetLayout(d,ci,a,out);if(result!=VK_SUCCESS || !ci || !out)return result;
 bool known=ci->bindingCount<=32 && (!ci->bindingCount || ci->pBindings);
 const VkDescriptorSetLayoutBindingFlagsCreateInfo* flags=nullptr;
 if(ci->pNext){
  const auto* p=static_cast<const VkBaseInStructure*>(ci->pNext);
  if(p->sType==VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_BINDING_FLAGS_CREATE_INFO && !p->pNext){
   flags=reinterpret_cast<const VkDescriptorSetLayoutBindingFlagsCreateInfo*>(p);
   known=known && flags->bindingCount==ci->bindingCount && (!ci->bindingCount || flags->pBindingFlags);
  }else known=false;
 }
 uint64_t head[16]{bits(*out),~0ull,bits(d),ci->flags,ci->bindingCount};head[15]=known;
 auto parent=objectRetain(13,head,true);
 if(!known)return result;
 for(uint32_t i=0;i<ci->bindingCount;i++){
  const auto& b=ci->pBindings[i];
  uint64_t w[16]{bits(*out),b.binding,b.descriptorType,b.descriptorCount,b.stageFlags,flags?flags->pBindingFlags[i]:0,parent,i};
  bool ok=!b.pImmutableSamplers || b.descriptorCount==1;
  if(b.pImmutableSamplers && b.descriptorCount==1){w[8]=bits(b.pImmutableSamplers[0]);w[9]=objectResolve(10,w[8]);ok=ok && w[9];}
  w[15]=ok;objectRetain(13,w,true);
 }
 return result;
}
void resourceDestroySetLayout(VkDevice d,VkDescriptorSetLayout h,const VkAllocationCallbacks* a){
 // Archive is keyed by the immutable header generation; individual binding
 // definitions are metadata belonging to that header, not live Vulkan objects.
 objectRetire(13,bits(h));
 ::vkDestroyDescriptorSetLayout(d,h,a);
}
VkResult resourceCreatePipelineLayout(VkDevice d,const VkPipelineLayoutCreateInfo* ci,const VkAllocationCallbacks* a,VkPipelineLayout* out){
 auto result=::vkCreatePipelineLayout(d,ci,a,out);if(result!=VK_SUCCESS || !ci || !out)return result;
 uint64_t w[16]{bits(*out),bits(d),ci->setLayoutCount,ci->flags};
 bool known=!ci->pNext && ci->setLayoutCount<=4 && (!ci->setLayoutCount || ci->pSetLayouts) && ci->pushConstantRangeCount<=1 && (!ci->pushConstantRangeCount || ci->pPushConstantRanges);
 for(uint32_t i=0;ci->pSetLayouts && i<std::min(ci->setLayoutCount,4u);i++){
  w[4+i]=objectResolve(13,bits(ci->pSetLayouts[i]),~0ull);w[8+i]=bits(ci->pSetLayouts[i]);known=known && w[4+i];
 }
 w[12]=ci->pushConstantRangeCount;
 if(ci->pushConstantRangeCount==1 && ci->pPushConstantRanges){w[13]=uint64_t(ci->pPushConstantRanges[0].stageFlags)|(uint64_t(ci->pPushConstantRanges[0].offset)<<32);w[14]=ci->pPushConstantRanges[0].size;}
 w[15]=known;objectRetain(14,w,true);return result;
}
void resourceDestroyPipelineLayout(VkDevice d,VkPipelineLayout h,const VkAllocationCallbacks* a){objectRetire(14,bits(h));::vkDestroyPipelineLayout(d,h,a);}
void resourcePipelineCreated(VkDevice device,const VkGraphicsPipelineCreateInfo& ci,VkPipeline pipeline,VkResult result){
 uint64_t w[16]{bits(pipeline),objectResolve(6,bits(ci.renderPass)),bits(ci.renderPass),bits(ci.layout),objectResolve(14,bits(ci.layout)),ci.subpass};
 bool known=result==VK_SUCCESS && !ci.pNext && ci.renderPass && w[1] && w[4] && ci.stageCount<=2 && ci.pStages && ci.pMultisampleState && !ci.pMultisampleState->pNext;
 if(ci.pMultisampleState)w[6]=ci.pMultisampleState->rasterizationSamples;
 w[9]=ci.stageCount;w[13]=ci.flags;
 for(uint32_t i=0;ci.pStages && i<std::min(ci.stageCount,2u);i++){
  const auto& s=ci.pStages[i];unsigned slot=s.stage==VK_SHADER_STAGE_VERTEX_BIT?7:s.stage==VK_SHADER_STAGE_FRAGMENT_BIT?8:0;
  if(!slot){known=false;continue;}
  known=known && !s.pNext && s.pName && strcmp(s.pName,"main")==0 && !w[slot] && !s.flags;
  w[slot]=objectResolve(11,bits(s.module));uint64_t shader[16]{};
  known=known && objectRead(w[slot],shader,11) && shader[15];
  if(s.pSpecializationInfo){
   const auto& spec=*s.pSpecializationInfo;
   bool ok=slot==7 && spec.mapEntryCount==1 && spec.pMapEntries && spec.dataSize==4 && spec.pData;
   if(ok){const auto& m=spec.pMapEntries[0];ok=m.offset==0 && m.size==4;w[10]=1;w[11]=m.constantID;uint32_t value;memcpy(&value,spec.pData,4);w[12]=value;}
   known=known && ok;
  }
 }
 known=known && w[7];w[15]=known;objectRetain(12,w,true);
}
}
