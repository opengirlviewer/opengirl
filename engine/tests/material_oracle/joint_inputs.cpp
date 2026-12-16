#include "j7_clock.h"
#include "joint_inputs.h"
#include "joint_pipeline_overwrite.h"
#include <windows.h>
#include "joint_objects.h"
#include "joint_resource_prelude.h"
#include <cstring>
#include <algorithm>
namespace {
struct Pipeline {
 std::atomic<uint64_t> state{0}, live{0}, emitted{0};
 uint64_t handle=0, words[32]{},vertex[32]{};
 jr::PipelineOverwrite overwrite{};
};
Pipeline pipelines[128];
static_assert(sizeof(VkViewport)==24 && sizeof(VkRect2D)==16,"Vulkan state byte extents");
struct InputCache {
 std::atomic_flag busy=ATOMIC_FLAG_INIT;
 uint64_t epoch=0,buffer=0,size=0,snapshot=0;
 unsigned char bytes[16384]{};
};
struct SceneSet { std::atomic<uint64_t> state{0}, emitted{0}; uint64_t words[32]{}; };
SceneSet sceneSets[32]; // immutable actual allocation/write generations, including pre-Start
InputCache inputs[4]; // scene slots0/1, light observations slots0/1
static_assert(sizeof(pipelines)+sizeof(inputs)+sizeof(sceneSets)-128*sizeof(jr::PipelineOverwrite)<=163840,"additional recorder state cap");
}
namespace jr {
void inputSceneDescriptors(VkDevice device,uint32_t count,const VkWriteDescriptorSet* writes) {
 // This wrapper is used only at the actual twelve-write scene-set initialization.
 // Forward the exact caller arguments; retain them after the void Vulkan call returns.
 ::vkUpdateDescriptorSets(device,count,writes,0,nullptr);
 // Fixed material87 scene scope: UBO0, shadow/IBL1..4, light5, transform6.
 // Higher bindings remain outside this closure; shader reflection must reject
 // a reached shader requiring them rather than inventing their observations.
 for(uint32_t i=0;writes && i<count;i++)if((writes[i].dstBinding<=6 || writes[i].dstBinding==9))
  objectRecordDescriptors(device,1,&writes[i],0,nullptr);
 SceneSet* dst=nullptr;
 for(auto& e:sceneSets){uint64_t zero=0;if(e.state.compare_exchange_strong(zero,1)){dst=&e;break;}}
 if(!dst){if(enabled())gap(50,count);return;}
 auto& d=dst->words;d[0]=2;d[2]=uint64_t(dst-sceneSets)+1;d[3]=bits(device);
 d[4]=observationEpoch();d[18]=count;d[19]=enabled()?1:0;
 bool ok=writes && count==12;uint64_t found=0;
 for(uint32_t i=0;writes && i<std::min(count,12u);i++) {
  auto& w=writes[i];if(w.dstBinding!=0 && w.dstBinding!=5 && w.dstBinding!=6)continue;
  unsigned j=w.dstBinding==0?6:w.dstBinding==5?12:20;uint64_t flag=w.dstBinding==0?1:w.dstBinding==5?2:4;
  ok=ok && !(found&flag) && w.descriptorCount==1 && w.dstArrayElement==0 && !w.pNext && w.pBufferInfo;
  found|=flag;if(!d[1])d[1]=bits(w.dstSet);else ok=ok && d[1]==bits(w.dstSet);
  if(w.pBufferInfo && w.descriptorCount==1){d[j]=bits(w.pBufferInfo[0].buffer);d[j+1]=w.pBufferInfo[0].offset;d[j+2]=w.pBufferInfo[0].range;}
  d[j+3]=w.descriptorType;d[j+4]=w.dstBinding;d[j+5]=w.dstArrayElement;
 }
 ok=ok && found==7 && d[1] && d[6] && d[12] && d[7]==0 && d[13]==0 &&
    d[8]==832 && d[14]==12304 && d[9]==VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER &&
    d[15]==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER && d[20] && d[22]>=64 && d[21]<=~0ull-d[22] && d[23]==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
 d[5]=ok;dst->state.store(2,std::memory_order_release);
 if(enabled()){auto r=record(SCENE_DESCRIPTOR);memcpy(r.data,d,sizeof(dst->words));emit(r);dst->emitted.store(observationEpoch());if(!ok)gap(51,d[1]);}
}
void inputSceneBind(VkCommandBuffer command,VkPipelineLayout layout,VkDescriptorSet set) {
 if(!enabled())return;
 auto use=record(SCENE_DESCRIPTOR_USE);use.command=bits(command);use.commandGeneration=generation(use.command);
 if(use.commandGeneration)use.valid|=JR_V_COMMAND;else gap(45,use.command);
 use.data[0]=1;use.data[1]=bits(set);use.data[4]=bits(layout);
 // Newest complete allocation generation wins for a reused raw set handle.
 // No partial state is read. Unknown (including saturation) is explicit, never guessed.
 for(size_t i=32;i>0;--i){auto& e=sceneSets[i-1];if(e.state.load(std::memory_order_acquire)!=2 || e.words[1]!=bits(set))continue;
  auto ep=observationEpoch();
  if(e.emitted.exchange(ep)!=ep){auto r=record(SCENE_DESCRIPTOR);memcpy(r.data,e.words,sizeof(e.words));emit(r);}
  if(e.words[5]){objectUse(1,e.words[6]);objectUse(1,e.words[12]);objectUse(1,e.words[20]);}
  use.data[2]=e.words[2];use.data[3]=e.words[5];emit(use);if(!e.words[5])gap(51,bits(set));return;
 }
 // Non-scene set0 consumers (postprocess) are explicitly unclassified. A checker
 // requiring Scene/Light consumption rejects this use; it may not infer a layout.
 emit(use);
}
void inputAfterWrite(uint64_t role,uint64_t buffer,const void* data,uint64_t size) {
 if(!enabled())return;
 if((role!=1 && role!=2) || !(context.valid&JR_V_SLOT) || context.slot>=2 ||
    !buffer || !data || !size || size>16384){gap(40,role,size);return;}
 auto& c=inputs[(role-1)*2+context.slot];
 if(c.busy.test_and_set(std::memory_order_acquire)){gap(41,role,buffer);return;}
 auto ep=observationEpoch();
 bool changed=c.epoch!=ep || c.buffer!=buffer || c.size!=size || memcmp(c.bytes,data,size)!=0;
 if(changed) {
  c.epoch=ep;c.buffer=buffer;c.size=size;c.snapshot=nextId();memcpy(c.bytes,data,size);
  for(uint64_t off=0;off<size;off+=208) {
   auto r=record(INPUT_BYTES);r.data[0]=1;r.data[1]=role;r.data[2]=c.snapshot;
   r.data[3]=size;r.data[4]=off;r.data[5]=std::min<uint64_t>(208,size-off);
   memcpy(&r.data[6],c.bytes+off,size_t(r.data[5]));emit(r);
  }
 }
 auto r=record(INPUT_WRITE);r.data[0]=1;r.data[1]=role;r.data[2]=c.snapshot;
 r.data[3]=buffer;r.data[4]=size;r.data[5]=changed;auto write=emit(r);
 if(role==1)j7ClockAfterWrite(c.snapshot,write,buffer,data,size);
 c.busy.clear(std::memory_order_release);
}
VkResult inputCreatePipelines(VkDevice device,VkPipelineCache cache,uint32_t count,
 const VkGraphicsPipelineCreateInfo* info,const VkAllocationCallbacks* alloc,VkPipeline* output) {
 auto result=::vkCreateGraphicsPipelines(device,cache,count,info,alloc,output);
 if(!info || !output)return result;
 for(uint32_t i=0;i<count;i++) {
  if(!output[i])continue;
  resourcePipelineCreated(device,info[i],output[i],result);
  Pipeline* found=nullptr;
  for(auto& p:pipelines){uint64_t empty=0;if(p.state.compare_exchange_strong(empty,1)){found=&p;break;}}
  if(!found){if(enabled())gap(42,bits(output[i]));continue;}
  auto& p=*found;auto& ci=info[i];p.handle=bits(output[i]);auto* d=p.words;
  d[0]=1;d[1]=p.handle;d[2]=uint64_t(found-pipelines)+1;d[3]=bits(ci.layout);
  d[4]=bits(ci.renderPass);d[5]=ci.subpass;d[6]=uint64_t(int64_t(result));d[7]=ci.flags;
  bool valid=result==VK_SUCCESS && ci.pRasterizationState && ci.pViewportState;
  if(ci.pRasterizationState) {
   const auto& rs=*ci.pRasterizationState;
   d[8]=rs.frontFace;d[9]=rs.cullMode;d[10]=rs.rasterizerDiscardEnable;d[11]=rs.polygonMode;
   valid=valid && !rs.pNext;
  }
  uint64_t dynamicMask=0;
  if(ci.pDynamicState) {
   valid=valid && !ci.pDynamicState->pNext && ci.pDynamicState->dynamicStateCount<=8 && (ci.pDynamicState->dynamicStateCount==0 || ci.pDynamicState->pDynamicStates);
   for(uint32_t j=0;ci.pDynamicState->pDynamicStates && j<std::min(8u,ci.pDynamicState->dynamicStateCount);j++) {
    auto x=ci.pDynamicState->pDynamicStates[j];
    if(j<8)d[16+j]=uint64_t(x);
    if(x==VK_DYNAMIC_STATE_VIEWPORT)dynamicMask|=1;
    if(x==VK_DYNAMIC_STATE_SCISSOR)dynamicMask|=2;
    if(x==VK_DYNAMIC_STATE_CULL_MODE || x==VK_DYNAMIC_STATE_FRONT_FACE)valid=false;
   }
   d[15]=ci.pDynamicState->dynamicStateCount;
  }
  d[14]=dynamicMask;
  if(ci.pViewportState) {
   const auto& vp=*ci.pViewportState;d[12]=vp.viewportCount;d[13]=vp.scissorCount;
   valid=valid && !vp.pNext && vp.viewportCount==1 && vp.scissorCount==1;
   if(!(dynamicMask&1)){if(vp.pViewports)memcpy(&d[24],vp.pViewports,24);else valid=false;}
   if(!(dynamicMask&2)){if(vp.pScissors)memcpy(&d[27],vp.pScissors,16);else valid=false;}
  }
  // Extension chains may override raster/viewport state; unknown chains are unavailable.
  valid=valid && !ci.pNext;
  // Exact vertex-input creation arguments, bounded one binding/five attributes.
  auto* vi=ci.pVertexInputState;auto* v=p.vertex;
  v[0]=2;v[1]=5;v[2]=p.handle;v[3]=d[2];
  bool vok=vi && !vi->pNext && vi->vertexBindingDescriptionCount<=1 && vi->vertexAttributeDescriptionCount<=5;
  if(vi){
   v[4]=vi->vertexBindingDescriptionCount;v[5]=vi->vertexAttributeDescriptionCount;
   vok=vok && (!v[4] || vi->pVertexBindingDescriptions) && (!v[5] || vi->pVertexAttributeDescriptions);
   if(v[4]==1 && vi->pVertexBindingDescriptions){auto& b=vi->pVertexBindingDescriptions[0];v[6]=b.binding;v[7]=b.stride;v[8]=b.inputRate;}
   for(uint32_t a=0;vi->pVertexAttributeDescriptions && a<std::min<uint32_t>(v[5],5);a++){
    auto& b=vi->pVertexAttributeDescriptions[a];v[9+a*4]=b.location;v[10+a*4]=b.binding;v[11+a*4]=b.format;v[12+a*4]=b.offset;
   }
  }
  v[29]=vok;
  d[29]=valid;
  LARGE_INTEGER created;QueryPerformanceCounter(&created);
  p.overwrite=pipelineOverwrite(ci,p.handle,objectResolve(12,p.handle),d[2],observationEpoch(),GetCurrentThreadId(),created.QuadPart);
  resourcePreludePipelineState(p.handle,objectResolve(12,p.handle),p.words,p.vertex,&p.overwrite,sizeof(p.overwrite));p.live.store(1,std::memory_order_relaxed);p.state.store(2,std::memory_order_release);
 }
 return result;
}
void inputDestroyPipeline(VkDevice device,VkPipeline handle,const VkAllocationCallbacks* alloc) {
 objectRetire(12,bits(handle));
 for(auto& p:pipelines)if(p.state.load(std::memory_order_acquire)==2 && p.handle==bits(handle))
  p.live.store(0,std::memory_order_release);
 if(enabled())gap(49,bits(handle));
 ::vkDestroyPipeline(device,handle,alloc);
}
void inputPipeline(uint64_t handle) {
 if(!enabled())return;
 objectUse(12,handle);
 for(auto& p:pipelines) {
  if(p.state.load(std::memory_order_acquire)!=2 || p.handle!=handle || !p.live.load(std::memory_order_acquire))continue;
  if(!p.words[29]){gap(43,handle,p.words[2]);return;}
  auto ep=observationEpoch();auto prior=p.emitted.exchange(ep,std::memory_order_acq_rel);
  if(prior!=ep){auto r=record(PIPELINE_STATE);memcpy(r.data,p.words,sizeof(p.words));emit(r);
   auto v=record(40);memcpy(v.data,p.vertex,sizeof(p.vertex));emit(v);
   for(unsigned off=0;off<sizeof(p.overwrite);off+=192){
    auto x=record(40);x.data[0]=4;x.data[1]=32;x.data[2]=p.handle;x.data[3]=p.overwrite.identity[2];
    x.data[4]=p.words[2];x.data[5]=sizeof(p.overwrite);x.data[6]=off;x.data[7]=std::min(192u,unsigned(sizeof(p.overwrite))-off);
    memcpy(&x.data[8],reinterpret_cast<const unsigned char*>(&p.overwrite)+off,x.data[7]);emit(x);
   }
   if(!p.vertex[29])gap(62,1,handle);
  }
  return;
 }
 gap(44,handle);
}
static JRRecord commandRecord(uint64_t kind,VkCommandBuffer command) {
 auto r=record(kind);r.command=bits(command);r.commandGeneration=generation(r.command);
 if(r.commandGeneration)r.valid|=JR_V_COMMAND;else gap(45,r.command);
 r.data[0]=1;return r;
}
void inputViewport(VkCommandBuffer cmd,uint32_t first,uint32_t count,const VkViewport* values) {
 ::vkCmdSetViewport(cmd,first,count,values);
 if(!enabled())return;
 if(!values || first!=0 || count!=1){gap(46,first,count);return;}
 auto r=commandRecord(VIEWPORT_STATE,cmd);r.data[1]=first;r.data[2]=count;memcpy(&r.data[3],values,24);emit(r);
}
void inputScissor(VkCommandBuffer cmd,uint32_t first,uint32_t count,const VkRect2D* values) {
 ::vkCmdSetScissor(cmd,first,count,values);
 if(!enabled())return;
 if(!values || first!=0 || count!=1){gap(47,first,count);return;}
 auto r=commandRecord(SCISSOR_STATE,cmd);r.data[1]=first;r.data[2]=count;memcpy(&r.data[3],values,16);emit(r);
}
void inputPush(VkCommandBuffer cmd,VkPipelineLayout layout,VkShaderStageFlags stage,uint32_t offset,uint32_t size,const void* data) {
 ::vkCmdPushConstants(cmd,layout,stage,offset,size,data);
 if(!enabled())return;
 if(!data || size>128 || size==0){gap(48,offset,size);return;}
 auto r=commandRecord(PUSH_BYTES,cmd);r.data[1]=bits(layout);r.data[2]=stage;r.data[3]=offset;r.data[4]=size;
 memcpy(&r.data[5],data,size);emit(r);
}
void inputDraw(VkCommandBuffer cmd,uint32_t vertices,uint32_t instances,uint32_t firstVertex,uint32_t firstInstance) {
 ::vkCmdDraw(cmd,vertices,instances,firstVertex,firstInstance);
 if(!enabled())return;
 auto r=commandRecord(NONINDEXED_DRAW,cmd);r.data[1]=vertices;r.data[2]=instances;r.data[3]=firstVertex;r.data[4]=firstInstance;emit(r);
}
}
