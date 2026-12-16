#pragma once
#include "joint_recorder_vulkan.h"
#include <cstring>
#include <algorithm>
// Internal validation storage only. Public recorder ABI is unchanged.
namespace jr {
struct PipelineOverwrite {
 uint64_t identity[8]{};
 uint32_t value[176]{};
};
static_assert(sizeof(PipelineOverwrite)==768,"fixed pipeline operand snapshot");
static_assert(128*sizeof(PipelineOverwrite)<=131072,"ON1 fixed additional allowance");
inline uint32_t pipelineFloat(float f){uint32_t v;std::memcpy(&v,&f,4);return v;}
inline PipelineOverwrite pipelineOverwrite(const VkGraphicsPipelineCreateInfo& c,
 uint64_t raw,uint64_t generation,uint64_t slot,uint64_t epoch,uint64_t thread,uint64_t ticks) {
 PipelineOverwrite out{};auto* d=out.value;
 out.identity[0]=1;out.identity[1]=raw;out.identity[2]=generation;out.identity[3]=slot;
 out.identity[4]=epoch;out.identity[5]=thread;out.identity[6]=ticks;
 d[0]=(c.pInputAssemblyState?1:0)|(c.pColorBlendState?2:0)|(c.pDepthStencilState?4:0)|
       (c.pMultisampleState?8:0)|(c.pRasterizationState?16:0)|(c.pDynamicState?32:0)|(c.pTessellationState?64:0);
 if(c.pNext)d[1]|=1;
 if(auto* p=c.pInputAssemblyState){d[2]=p->flags;d[3]=p->topology;d[4]=p->primitiveRestartEnable;if(p->pNext)d[1]|=2;}
 if(auto* p=c.pColorBlendState){
  d[5]=p->flags;d[6]=p->logicOpEnable;d[7]=p->logicOp;d[8]=p->attachmentCount;d[9]=p->pAttachments!=nullptr;
  for(unsigned i=0;i<4;i++)d[10+i]=pipelineFloat(p->blendConstants[i]);
  if(p->pNext)d[1]|=4;
  if(p->attachmentCount>8 || (p->attachmentCount && !p->pAttachments))d[1]|=8;
  for(unsigned i=0;p->pAttachments && i<std::min(8u,p->attachmentCount);i++){
   auto& a=p->pAttachments[i];auto* b=d+64+8*i;
   b[0]=a.blendEnable;b[1]=a.srcColorBlendFactor;b[2]=a.dstColorBlendFactor;b[3]=a.colorBlendOp;
   b[4]=a.srcAlphaBlendFactor;b[5]=a.dstAlphaBlendFactor;b[6]=a.alphaBlendOp;b[7]=a.colorWriteMask;
  }
 }
 if(auto* p=c.pDepthStencilState){
  d[14]=p->flags;d[15]=p->depthTestEnable;d[16]=p->depthWriteEnable;d[17]=p->depthCompareOp;
  d[18]=p->depthBoundsTestEnable;d[19]=p->stencilTestEnable;
  d[20]=pipelineFloat(p->minDepthBounds);d[21]=pipelineFloat(p->maxDepthBounds);
  const VkStencilOpState* faces[]={&p->front,&p->back};
  for(unsigned i=0;i<2;i++){auto& a=*faces[i];auto* b=d+22+7*i;
   b[0]=a.failOp;b[1]=a.passOp;b[2]=a.depthFailOp;b[3]=a.compareOp;b[4]=a.compareMask;b[5]=a.writeMask;b[6]=a.reference;
  }
  if(p->pNext)d[1]|=16;
 }
 if(auto* p=c.pMultisampleState){
  d[36]=p->flags;d[37]=p->rasterizationSamples;d[38]=p->sampleShadingEnable;d[39]=pipelineFloat(p->minSampleShading);
  d[40]=p->pSampleMask!=nullptr;d[41]=(d[37]+31)/32;
  const bool legal=d[37] && d[37]<=64 && !(d[37]&(d[37]-1));
  if(!legal)d[1]|=32;
  if(legal && p->pSampleMask)for(unsigned i=0;i<d[41];i++)d[42+i]=p->pSampleMask[i];
  d[44]=p->alphaToCoverageEnable;d[45]=p->alphaToOneEnable;
  if(p->pNext)d[1]|=64;
 }
 if(auto* p=c.pRasterizationState){
  d[46]=p->flags;d[47]=p->depthClampEnable;d[48]=p->depthBiasEnable;
  d[49]=pipelineFloat(p->depthBiasConstantFactor);d[50]=pipelineFloat(p->depthBiasClamp);
  d[51]=pipelineFloat(p->depthBiasSlopeFactor);d[52]=pipelineFloat(p->lineWidth);
  if(p->pNext)d[1]|=128;
 }
 if(auto* p=c.pTessellationState){d[53]=p->flags;d[54]=p->patchControlPoints;if(p->pNext)d[1]|=256;}
 if(auto* p=c.pDynamicState){
  d[55]=p->dynamicStateCount;
  if(p->pNext || p->dynamicStateCount>8 || (p->dynamicStateCount && !p->pDynamicStates))d[1]|=512;
  for(unsigned i=0;p->pDynamicStates && i<std::min(8u,p->dynamicStateCount);i++)d[128+i]=p->pDynamicStates[i];
 }
 if(c.pVertexInputState)d[160]=c.pVertexInputState->flags;
 if(c.pViewportState)d[161]=c.pViewportState->flags;
 d[162]=c.flags;
 out.identity[7]=raw && generation && slot && thread && ticks && !d[1];
 return out;
}
}
