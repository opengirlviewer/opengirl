#pragma once
#include "joint_objects.h"
namespace jr {
// Schema4/31: op0 header, op1 image, op2 completed call. No static storage.
// At most128 images, one header + N image rows + one completion on the caller thread.
inline void graphBarrier(VkCommandBuffer cmd,VkPipelineStageFlags src,VkPipelineStageFlags dst,VkDependencyFlags flags,
 uint32_t mc,const VkMemoryBarrier* memory,uint32_t bc,const VkBufferMemoryBarrier* buffers,uint32_t ic,const VkImageMemoryBarrier* images){
 const bool on=enabled();uint64_t call=0,gen=0,status=0,copied=0;bool emitted=true;
 auto make=[&](uint64_t op){auto r=record(40);r.command=bits(cmd);r.commandGeneration=gen;if(gen)r.valid|=JR_V_COMMAND;
  r.data[0]=4;r.data[1]=31;r.data[2]=op;r.data[3]=call;return r;};
 if(on){
  call=nextId();gen=generation(bits(cmd));
  if(!gen)status|=1;if(mc || bc)status|=2;if(ic>128)status|=4;if(ic && !images)status|=8;
  auto h=make(0);h.data[4]=src;h.data[5]=dst;h.data[6]=flags;h.data[7]=mc;h.data[8]=bc;h.data[9]=ic;h.data[10]=status;
  emitted=emit(h)!=0;
  if(!(status&12))for(uint32_t i=0;i<ic;i++){
   const auto& b=images[i];auto r=make(1);r.data[4]=i;r.data[5]=ic;r.data[6]=bits(b.image);r.data[7]=objectResolve(2,bits(b.image));
   r.data[8]=b.oldLayout;r.data[9]=b.newLayout;r.data[10]=b.srcAccessMask;r.data[11]=b.dstAccessMask;
   r.data[12]=b.srcQueueFamilyIndex;r.data[13]=b.dstQueueFamilyIndex;r.data[14]=b.subresourceRange.aspectMask;
   r.data[15]=b.subresourceRange.baseMipLevel;r.data[16]=b.subresourceRange.levelCount;r.data[17]=b.subresourceRange.baseArrayLayer;r.data[18]=b.subresourceRange.layerCount;
   r.data[19]=b.sType;r.data[20]=b.pNext?1:0;
   if(!r.data[7])status|=16;if(b.pNext || b.sType!=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER)status|=32;
   if(emit(r))++copied;else emitted=false;
  }
 }
 ::vkCmdPipelineBarrier(cmd,src,dst,flags,mc,memory,bc,buffers,ic,images);
 if(on){auto r=make(2);r.data[4]=ic;r.data[5]=copied;r.data[6]=status;r.data[7]=emitted?1:0;
  bool completed=emit(r)!=0;if(status || !emitted || !completed)gap(64,call,status|((!emitted || !completed)?64:0));}
}
}
