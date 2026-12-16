#define JR_BUILD
#include "joint_inputs.h"
#include "joint_ownership.h"
#include "joint_objects.h"
#include "joint_resource_prelude.h"
#include "joint_recorder_vulkan.h"
#include <algorithm>
namespace jr {
VkResult vkBegin(VkCommandBuffer cmd,const VkCommandBufferBeginInfo* info){
 auto res=::vkBeginCommandBuffer(cmd,info);resourcePreludeBegin(cmd,info,res);
 if(enabled())beginCommand(bits(cmd),info && info->pInheritanceInfo?1:0,res);
 return res;
}
VkResult vkEnd(VkCommandBuffer cmd){
 auto res=::vkEndCommandBuffer(cmd);resourcePreludeEnd(cmd,res);if(enabled())endCommand(bits(cmd),res);return res;
}
void vkExecute(VkCommandBuffer cmd,uint32_t count,const VkCommandBuffer* buffers){
 if(enabled())for(uint32_t i=0;i<count;i++)execute(bits(cmd),bits(buffers[i]),false);
 ::vkCmdExecuteCommands(cmd,count,buffers);
}
void vkBind(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipelineLayout layout,
 uint32_t first,uint32_t count,const VkDescriptorSet* sets,uint32_t offsets,const uint32_t* dynamic){
 if(enabled()){
  for(uint32_t i=0;i<count;i++){
   if(point==VK_PIPELINE_BIND_POINT_GRAPHICS && first+i==1)ownershipUse(bits(sets[i]));
   if(point==VK_PIPELINE_BIND_POINT_GRAPHICS)objectDescriptorUse(cmd,bits(sets[i]));
   auto r=record(JR_BIND);r.command=bits(cmd);r.commandGeneration=generation(r.command);
   if(r.commandGeneration)r.valid|=JR_V_COMMAND;else gap(9,r.command);
   r.data[0]=point;r.data[1]=bits(layout);r.data[2]=first;r.data[3]=count;r.data[4]=bits(sets[i]);
   r.data[5]=offsets;r.data[6]=i;
   for(uint32_t j=0;j<std::min(offsets,25u);j++)r.data[7+j]=dynamic[j];
   if(offsets>25)gap(10,offsets);emit(r);
   if(point==VK_PIPELINE_BIND_POINT_GRAPHICS && first+i==0)inputSceneBind(cmd,layout,sets[i]);
  }
 }
 ::vkCmdBindDescriptorSets(cmd,point,layout,first,count,sets,offsets,dynamic);
}
void vkPipeline(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipeline pipeline){
 ::vkCmdBindPipeline(cmd,point,pipeline);
 if(enabled()){if(point==VK_PIPELINE_BIND_POINT_GRAPHICS)inputPipeline(bits(pipeline));auto r=record(JR_PIPELINE);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(r.commandGeneration)r.valid|=JR_V_COMMAND;r.data[0]=point;r.data[1]=bits(pipeline);emit(r);}
}
void vkVertex(VkCommandBuffer cmd,uint32_t first,uint32_t count,const VkBuffer* buffers,const VkDeviceSize* offsets){
 ::vkCmdBindVertexBuffers(cmd,first,count,buffers,offsets);
 if(enabled())for(uint32_t i=0;i<count;i++){objectUse(1,bits(buffers[i]));auto r=record(JR_VERTEX_BIND);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(r.commandGeneration)r.valid|=JR_V_COMMAND;r.data[0]=first;r.data[1]=count;r.data[2]=i;r.data[3]=bits(buffers[i]);r.data[4]=offsets[i];emit(r);}
}
void vkIndex(VkCommandBuffer cmd,VkBuffer buffer,VkDeviceSize offset,VkIndexType type){
 ::vkCmdBindIndexBuffer(cmd,buffer,offset,type);
 if(enabled()){objectUse(1,bits(buffer));auto r=record(JR_INDEX_BIND);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(r.commandGeneration)r.valid|=JR_V_COMMAND;r.data[0]=bits(buffer);r.data[1]=offset;r.data[2]=type;emit(r);}
}
void vkDraw(VkCommandBuffer cmd,uint32_t indices,uint32_t instances,uint32_t firstIndex,int32_t vertexOffset,uint32_t firstInstance){
 if(enabled()){
  auto r=record(JR_DRAW);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(r.commandGeneration)r.valid|=JR_V_COMMAND;
  r.data[0]=1;r.data[1]=indices;r.data[2]=instances;r.data[3]=firstIndex;
  r.data[4]=uint64_t(int64_t(vertexOffset));r.data[5]=firstInstance;emit(r);
 }
 ::vkCmdDrawIndexed(cmd,indices,instances,firstIndex,vertexOffset,firstInstance);
}
void vkIndirect(VkCommandBuffer cmd,VkBuffer buffer,VkDeviceSize offset,uint32_t count,uint32_t stride){
 if(enabled()){
  auto r=record(JR_DRAW);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(r.commandGeneration)r.valid|=JR_V_COMMAND;
  r.data[0]=2;r.data[1]=bits(buffer);r.data[2]=offset;r.data[3]=count;r.data[4]=stride;emit(r);
 }
 ::vkCmdDrawIndexedIndirect(cmd,buffer,offset,count,stride);
}
uint64_t writes(VkDevice device,uint32_t count,const VkWriteDescriptorSet* w,uint64_t material,
 uint64_t slot,const void* ubo,uint64_t uboBytes,const uint64_t* textures,uint64_t branch){
 return ownershipWrites(device,count,w,material,slot,ubo,uboBytes,textures,branch);
}

VkResult submit(VkQueue queue,uint32_t count,const VkSubmitInfo* infos,VkFence fence,uint64_t route,uint64_t slot,uint64_t image){
 const bool observing=enabled();
 JRRecord r{};
 if(observing){
  r=record(JR_SUBMIT);r.submit=nextId();r.slot=slot;r.valid|=JR_V_SUBMIT|JR_V_SLOT;
  r.fenceEpoch=fenceEpoch(slot);r.data[0]=route;r.data[1]=bits(queue);r.data[2]=bits(fence);
  r.data[4]=image;r.data[8]=count;r.data[13]=1; // entry: result unavailable
  if(count==1 && infos){
   const auto& i=infos[0];r.data[9]=i.commandBufferCount;r.data[10]=i.waitSemaphoreCount;r.data[11]=i.signalSemaphoreCount;
   if(i.commandBufferCount==1){r.data[5]=bits(i.pCommandBuffers[0]);r.command=r.data[5];r.commandGeneration=generation(r.command);if(r.commandGeneration)r.valid|=JR_V_COMMAND;}
   else if(i.commandBufferCount)gap(11,i.commandBufferCount);
   if(i.waitSemaphoreCount==1){r.data[6]=bits(i.pWaitSemaphores[0]);r.data[12]=i.pWaitDstStageMask[0];}
   else if(i.waitSemaphoreCount)gap(12,i.waitSemaphoreCount);
   if(i.signalSemaphoreCount==1)r.data[7]=bits(i.pSignalSemaphores[0]);
   else if(i.signalSemaphoreCount)gap(13,i.signalSemaphoreCount);
  }else gap(14,count);
  emit(r);
 }
 auto result=::vkQueueSubmit(queue,count,infos,fence);
 if(observing){
  r.data[13]=2;r.data[3]=uint64_t(int64_t(result));emit(r);
  if(route!=4){noteSubmit(slot,r.submit,bits(fence),result==VK_SUCCESS);
   outputSubmitted(r.command,r.submit,result==VK_SUCCESS);
   if(route!=3)submitCaptures(context.job,r.submit,result==VK_SUCCESS);}

 }
 return result;
}

VkResult present(VkQueue queue,const VkPresentInfoKHR* info){
 auto result=::vkQueuePresentKHR(queue,info);
 if(enabled()){
  auto r=record(JR_PRESENT);r.data[0]=bits(queue);r.data[3]=uint64_t(int64_t(result));
  if(info && info->swapchainCount==1){r.data[1]=bits(info->pSwapchains[0]);r.data[2]=info->pImageIndices[0];}
  else gap(15,info?info->swapchainCount:0);
  r.submit=priorSubmit(context.slot);if(r.submit)r.valid|=JR_V_SUBMIT;emit(r);
 }return result;
}
}
