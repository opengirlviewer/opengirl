#include "joint_resource_prelude.h"
#include "joint_resource_schema.h"
#include "joint_resource_digest.h"
#include <windows.h>
#include <algorithm>
namespace {
using namespace jr;
struct Entry { std::atomic<uint64_t> ready{0}; JRRecord r{}; };
struct Command { std::atomic<uint64_t> ready{0}; uint64_t raw=0; };
Entry entries[RESOURCE_PRELUDE_CAPACITY];
Command commands[64];
std::atomic<uint64_t> preludeOwner{0},total{0},commandTotal{0},exportEpoch{0},exportBusy{0};
static_assert(sizeof(entries)+sizeof(commands)+sizeof(preludeOwner)+sizeof(total)+sizeof(commandTotal)+sizeof(exportEpoch)+sizeof(exportBusy)<=RESOURCE_METADATA_LIMIT/2,"prelude fixed half-budget");
uint64_t qpc(){LARGE_INTEGER t;QueryPerformanceCounter(&t);return t.QuadPart;}
void bad(uint64_t reason,uint64_t detail=0){objectFailure(reason,detail,0,7,detail);}
uint64_t gen(VkCommandBuffer c){
 for(size_t i=64;i>0;i--)if(commands[i-1].ready.load(std::memory_order_acquire) && commands[i-1].raw==bits(c))return i;
 return 0;
}
JRRecord row(uint64_t op,VkCommandBuffer c=VK_NULL_HANDLE){
 JRRecord r{};r.kind=40;r.data[0]=RESOURCE_SCHEMA;r.data[1]=26;r.data[2]=op;
 r.data[4]=GetCurrentThreadId();r.data[5]=qpc();r.command=bits(c);r.data[6]=c?gen(c):0;
 if(c && !r.data[6])bad(26,bits(c));
 return r;
}
void put(JRRecord& r){
 auto n=total.fetch_add(1);if(n>=RESOURCE_PRELUDE_CAPACITY){bad(25,n+1);return;}
 r.data[3]=n+1;entries[n].r=r;entries[n].ready.store(1,std::memory_order_release);
}
}
namespace jr {
ResourcePreludeScope::ResourcePreludeScope(uint64_t selected):role(selected){
 uint64_t zero=0;acquired=preludeOwner.compare_exchange_strong(zero,GetCurrentThreadId());
 if(!acquired)bad(27,zero);
 else {
  bool valid=role>=1 && role<=5;
  for(uint64_t i=0;i<std::min<uint64_t>(total.load(),RESOURCE_PRELUDE_CAPACITY);i++)
   if(entries[i].ready.load(std::memory_order_acquire) && entries[i].r.data[2]==1 && entries[i].r.data[7]==role)valid=false;
  if(!valid){bad(29,role);acquired=false;preludeOwner.store(0,std::memory_order_release);return;}
  auto r=row(1);r.data[7]=role;put(r);
 }
}
ResourcePreludeScope::~ResourcePreludeScope(){
 if(acquired){auto r=row(2);r.data[7]=role;put(r);preludeOwner.store(0,std::memory_order_release);}
}
bool resourcePreludeActive(){return preludeOwner.load(std::memory_order_acquire)==GetCurrentThreadId();}
uint64_t resourcePreludeBytes(){return sizeof(entries)+sizeof(commands)+sizeof(preludeOwner)+sizeof(total)+sizeof(commandTotal)+sizeof(exportEpoch)+sizeof(exportBusy);}
uint64_t resourcePreludeCount(){return total.load();}
void resourcePreludeExport(){
 if(!enabled())return;auto epoch=observationEpoch();if(exportEpoch.load()==epoch)return;
 uint64_t z=0;if(!exportBusy.compare_exchange_strong(z,1)){bad(27);return;}
 uint64_t quiet=0;if(!preludeOwner.compare_exchange_strong(quiet,~0ull)){bad(27,quiet);exportBusy.store(0);return;}
 auto n=total.load();if(n>RESOURCE_PRELUDE_CAPACITY)bad(25,n);
 for(uint64_t i=0;i<std::min<uint64_t>(n,RESOURCE_PRELUDE_CAPACITY);i++){
  if(!entries[i].ready.load(std::memory_order_acquire)){bad(27,i+1);continue;}
  // Stream ordinal is new; immutable initialization ordinal/QPC/thread remain data[3..5].
  auto r=entries[i].r;emit(r);
 }
 exportEpoch.store(epoch);preludeOwner.store(0);exportBusy.store(0);
}
void resourcePreludeBegin(VkCommandBuffer cmd,const VkCommandBufferBeginInfo* ci,VkResult result){
 if(!resourcePreludeActive())return;
 auto n=commandTotal.fetch_add(1);
 if(n>=64){bad(28,n+1);return;}
 commands[n].raw=bits(cmd);commands[n].ready.store(1,std::memory_order_release);
 auto r=row(3,cmd);r.data[7]=uint64_t(int64_t(result));r.data[8]=ci?ci->flags:0;
 r.data[9]=ci && !ci->pNext && !ci->pInheritanceInfo;put(r);
}
void resourcePreludeEnd(VkCommandBuffer cmd,VkResult result){if(!resourcePreludeActive())return;auto r=row(4,cmd);r.data[7]=uint64_t(int64_t(result));put(r);}
void resourcePreludeSubmit(VkQueue q,uint32_t n,const VkSubmitInfo* si,VkFence f,VkResult result){
 if(!resourcePreludeActive())return;auto r=row(5);
 r.data[7]=bits(q);r.data[8]=bits(f);r.data[9]=uint64_t(int64_t(result));r.data[10]=n;
 bool ok=n==1 && si && !si->pNext && si->commandBufferCount==1 && si->pCommandBuffers && !si->waitSemaphoreCount && !si->signalSemaphoreCount;
 r.data[11]=ok;
 if(ok){r.command=bits(si->pCommandBuffers[0]);r.data[6]=gen(si->pCommandBuffers[0]);if(!r.data[6])bad(26,r.command);}
 put(r);
}
void resourcePreludeIdle(VkQueue q,VkResult result){if(!resourcePreludeActive())return;auto r=row(6);r.data[7]=bits(q);r.data[8]=uint64_t(int64_t(result));put(r);}
void resourcePreludePipelineState(uint64_t raw,uint64_t generation,const uint64_t* raster,const uint64_t* vertex,const void* overwrite,uint32_t overwriteBytes){
 if(!resourcePreludeActive())return;
 if(!overwrite || overwriteBytes!=768){bad(29,overwriteBytes);return;}
 for(unsigned table=0;table<3;table++){
  const auto* source=reinterpret_cast<const unsigned char*>(table==0?static_cast<const void*>(raster):table==1?static_cast<const void*>(vertex):overwrite);
  const unsigned bytes=table==2?overwriteBytes:256;
  for(unsigned off=0;off<bytes;off+=152){
   auto r=row(22);r.data[7]=raw;r.data[8]=generation;r.data[9]=table;r.data[10]=bytes;r.data[11]=off;r.data[12]=std::min(152u,bytes-off);
   memcpy(&r.data[13],source+off,r.data[12]);put(r);
  }
 }
}
void resourcePreludeRenderPass(VkRenderPass pass,const VkRenderPassCreateInfo* ci){
 if(!resourcePreludeActive())return;
 if(!ci || ci->dependencyCount>8 || (ci->dependencyCount && !ci->pDependencies)){bad(29);return;}
 auto header=row(23);header.data[7]=bits(pass);header.data[8]=objectResolve(6,bits(pass));header.data[9]=ci->flags;header.data[10]=ci->dependencyCount;put(header);
 for(uint32_t i=0;i<ci->dependencyCount;i++){
  auto r=row(24);r.data[7]=bits(pass);r.data[8]=header.data[8];r.data[9]=i;memcpy(&r.data[10],&ci->pDependencies[i],sizeof(VkSubpassDependency));put(r);
 }
}
void resourcePreludeMemoryType(uint32_t type,VkMemoryPropertyFlags flags){
 if(!resourcePreludeActive())return;auto r=row(19);r.data[7]=type;r.data[8]=flags;put(r);
}
VkResult resourcePreludeMap(VkDevice d,VkDeviceMemory m,VkDeviceSize offset,VkDeviceSize size,VkMemoryMapFlags flags,void** data){
 auto result=::vkMapMemory(d,m,offset,size,flags,data);
 if(resourcePreludeActive()){auto r=row(20);r.data[7]=bits(m);r.data[8]=offset;r.data[9]=size;r.data[10]=flags;r.data[11]=uint64_t(int64_t(result));r.data[12]=result==VK_SUCCESS && data && *data;r.data[13]=r.data[12]?bits(*data):0;put(r);}
 return result;
}
void resourcePreludeUnmap(VkDevice d,VkDeviceMemory m){
 ::vkUnmapMemory(d,m);if(resourcePreludeActive()){auto r=row(21);r.data[7]=bits(m);put(r);}
}
void resourcePreludeMemory(VkBuffer b,VkDeviceMemory m,uint64_t bytes,uint32_t type,VkMemoryPropertyFlags flags){
 if(!resourcePreludeActive())return;auto r=row(7);r.data[7]=bits(b);r.data[8]=objectResolve(1,bits(b));r.data[9]=bits(m);r.data[10]=bytes;r.data[11]=type;r.data[12]=flags;put(r);
}
void resourcePreludeUpload(VkBuffer b,VkDeviceMemory m,uint64_t offset,uint64_t bytes,const void* data){
 if(!resourcePreludeActive())return;auto r=row(8);r.data[7]=bits(b);r.data[8]=objectResolve(1,bits(b));r.data[9]=bits(m);r.data[10]=offset;r.data[11]=bytes;
 if(!data || bytes>1048576){bad(29,bytes);r.data[16]=0;}
 else {resourceDigest(data,bytes,reinterpret_cast<unsigned char*>(&r.data[12]));r.data[16]=1;
 // Actual small mapped upload bytes, not regenerated source values. Role/shape is joined by the checker.
 if(bytes==64){r.data[17]=64;memcpy(&r.data[18],data,64);}
 }
 put(r);
}
void resourcePreludeBarrier(VkCommandBuffer cmd,VkPipelineStageFlags src,VkPipelineStageFlags dst,VkDependencyFlags flags,uint32_t mc,const VkMemoryBarrier* m,uint32_t bc,const VkBufferMemoryBarrier* b,uint32_t ic,const VkImageMemoryBarrier* images){
 ::vkCmdPipelineBarrier(cmd,src,dst,flags,mc,m,bc,b,ic,images);
 if(!resourcePreludeActive()){resourceQueuedBarrier(cmd,src,dst,flags,mc,m,bc,b,ic,images);return;}
 if(mc || bc || !images || ic>8){bad(29,ic);return;}
 for(uint32_t i=0;i<ic;i++){auto& a=images[i];auto r=row(9,cmd);
  r.data[7]=src;r.data[8]=dst;r.data[9]=flags;r.data[10]=bits(a.image);r.data[11]=objectResolve(2,bits(a.image));
  r.data[12]=a.oldLayout;r.data[13]=a.newLayout;r.data[14]=a.srcAccessMask;r.data[15]=a.dstAccessMask;
  r.data[16]=a.srcQueueFamilyIndex;r.data[17]=a.dstQueueFamilyIndex;memcpy(&r.data[18],&a.subresourceRange,20);r.data[21]=!a.pNext;put(r);
 }
}
void resourcePreludeCopy(VkCommandBuffer cmd,VkBuffer b,VkImage image,VkImageLayout layout,uint32_t count,const VkBufferImageCopy* copies){
 ::vkCmdCopyBufferToImage(cmd,b,image,layout,count,copies);if(!resourcePreludeActive())return;
 if(!copies || count>8){bad(29,count);return;}
 for(uint32_t i=0;i<count;i++){auto r=row(10,cmd);r.data[7]=bits(b);r.data[8]=objectResolve(1,bits(b));r.data[9]=bits(image);r.data[10]=objectResolve(2,bits(image));r.data[11]=layout;
  const auto& c=copies[i];r.data[12]=c.bufferOffset;r.data[13]=c.bufferRowLength;r.data[14]=c.bufferImageHeight;
  memcpy(&r.data[15],&c.imageSubresource,16);memcpy(&r.data[17],&c.imageOffset,12);memcpy(&r.data[19],&c.imageExtent,12);put(r);
 }
}
void resourcePreludePass(VkCommandBuffer cmd,const VkRenderPassBeginInfo* ci,VkSubpassContents contents){
 ::vkCmdBeginRenderPass(cmd,ci,contents);if(!resourcePreludeActive())return;auto r=row(11,cmd);
 if(!ci || ci->pNext || ci->clearValueCount>4 || (ci->clearValueCount && !ci->pClearValues)){bad(29);return;}
 r.data[7]=bits(ci->renderPass);r.data[8]=objectResolve(6,r.data[7]);r.data[9]=bits(ci->framebuffer);r.data[10]=objectResolve(4,r.data[9]);memcpy(&r.data[11],&ci->renderArea,16);
 r.data[13]=contents;r.data[14]=ci->clearValueCount;if(ci->clearValueCount)memcpy(&r.data[15],ci->pClearValues,ci->clearValueCount*16);put(r);
}
void resourcePreludeEndPass(VkCommandBuffer cmd){::vkCmdEndRenderPass(cmd);if(resourcePreludeActive()){auto r=row(12,cmd);put(r);}}
void resourcePreludePipeline(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipeline p){::vkCmdBindPipeline(cmd,point,p);if(resourcePreludeActive()){auto r=row(13,cmd);r.data[7]=point;r.data[8]=bits(p);r.data[9]=objectResolve(12,bits(p));put(r);}}
void resourcePreludeBind(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipelineLayout layout,uint32_t first,uint32_t count,const VkDescriptorSet* sets,uint32_t offsets,const uint32_t* dynamic){
 ::vkCmdBindDescriptorSets(cmd,point,layout,first,count,sets,offsets,dynamic);if(!resourcePreludeActive())return;
 if(count!=1 || !sets || offsets){bad(29,count);return;}
 auto r=row(14,cmd);r.data[7]=point;r.data[8]=bits(layout);r.data[9]=objectResolve(14,bits(layout));r.data[10]=first;r.data[11]=bits(sets[0]);r.data[12]=objectResolve(8,r.data[11]);r.data[13]=objectResolve(5,r.data[11],0);put(r);
}
void resourcePreludePush(VkCommandBuffer cmd,VkPipelineLayout l,VkShaderStageFlags stages,uint32_t offset,uint32_t size,const void* bytes){
 ::vkCmdPushConstants(cmd,l,stages,offset,size,bytes);if(!resourcePreludeActive())return;
 if(!bytes || size>128){bad(29,size);return;}auto r=row(15,cmd);r.data[7]=bits(l);r.data[8]=objectResolve(14,bits(l));r.data[9]=stages;r.data[10]=offset;r.data[11]=size;memcpy(&r.data[12],bytes,size);put(r);
}
void resourcePreludeDraw(VkCommandBuffer cmd,uint32_t v,uint32_t i,uint32_t fv,uint32_t fi){::vkCmdDraw(cmd,v,i,fv,fi);if(resourcePreludeActive()){auto r=row(16,cmd);r.data[7]=v;r.data[8]=i;r.data[9]=fv;r.data[10]=fi;put(r);}}
void resourcePreludeViewport(VkCommandBuffer cmd,uint32_t first,uint32_t count,const VkViewport* p){::vkCmdSetViewport(cmd,first,count,p);if(!resourcePreludeActive())return;if(first || count!=1 || !p){bad(29,count);return;}auto r=row(17,cmd);memcpy(&r.data[7],p,24);put(r);}
void resourcePreludeScissor(VkCommandBuffer cmd,uint32_t first,uint32_t count,const VkRect2D* p){::vkCmdSetScissor(cmd,first,count,p);if(!resourcePreludeActive())return;if(first || count!=1 || !p){bad(29,count);return;}auto r=row(18,cmd);memcpy(&r.data[7],p,16);put(r);}
}


namespace jr {
static JRRecord queuedRow(uint64_t op,VkCommandBuffer cmd=VK_NULL_HANDLE){
 auto r=record(40);r.data[0]=RESOURCE_SCHEMA;r.data[1]=28;r.data[2]=op;
 if(cmd){r.command=bits(cmd);r.commandGeneration=generation(r.command);if(r.commandGeneration)r.valid|=JR_V_COMMAND;else gap(1,r.command);}
 return r;
}
static bool queuedImage(VkImage image,uint64_t& id){
 id=objectResolve(2,bits(image));uint64_t w[16]{};
 if(!id || !objectRead(id,w,2)){objectFailure(29,bits(image),2,7,28);return false;}
 return w[2]==w[3] && (w[2]==1 || w[2]==16);
}
void resourceQueuedWrite(uint64_t logical,VkBuffer buffer,VkDeviceMemory memory,const void* mapped,uint64_t capacity,uint64_t offset,VkImage image,uint32_t width,uint32_t height,uint32_t mips,bool bc7,bool pooled){
 if(!enabled() || width!=height || (width!=1 && width!=16))return;
 auto r=queuedRow(1);r.data[3]=logical;r.data[4]=bits(buffer);r.data[5]=objectResolve(1,bits(buffer));r.data[6]=bits(memory);r.data[7]=bits(mapped);r.data[8]=capacity;r.data[9]=offset;r.data[10]=bits(image);r.data[11]=objectResolve(2,bits(image));r.data[12]=width;r.data[13]=height;r.data[14]=mips;r.data[15]=bc7;r.data[16]=pooled;
 uint64_t bytes=uint64_t(width)*height*4;bool ok=mapped && capacity>=bytes && offset<=capacity-bytes && mips>=1 && mips<=5;
 r.data[17]=ok?bytes:0;if(ok){const auto* source=static_cast<const unsigned char*>(mapped)+offset;memcpy(&r.data[18],source,4);r.data[19]=bits(source);resourceDigest(source,bytes,reinterpret_cast<unsigned char*>(&r.data[20]));r.data[24]=1;}else objectFailure(29,logical,2,7,28);
 emit(r);
}
void resourceQueuedCopy(VkCommandBuffer cmd,VkBuffer buffer,VkImage image,VkImageLayout layout,uint32_t count,const VkBufferImageCopy* copies){
 ::vkCmdCopyBufferToImage(cmd,buffer,image,layout,count,copies);if(!enabled())return;
 uint64_t id=0;if(!queuedImage(image,id))return;
 if(count!=1 || !copies){objectFailure(29,count,2,7,28);return;}
 auto r=queuedRow(2,cmd);r.data[3]=bits(buffer);r.data[4]=objectResolve(1,bits(buffer));r.data[5]=bits(image);r.data[6]=id;r.data[7]=layout;
 memcpy(&r.data[8],copies,sizeof(VkBufferImageCopy));emit(r);
}
void resourceQueuedBarrier(VkCommandBuffer cmd,VkPipelineStageFlags src,VkPipelineStageFlags dst,VkDependencyFlags flags,uint32_t mc,const VkMemoryBarrier*,uint32_t bc,const VkBufferMemoryBarrier* buffers,uint32_t ic,const VkImageMemoryBarrier* images){
 if(!enabled())return;
 if(bc>8 || (bc && !buffers)){objectFailure(29,bc,1,7,28);return;}
 for(uint32_t i=0;i<bc;i++){
  const auto& b=buffers[i];auto r=queuedRow(11,cmd);r.data[3]=src;r.data[4]=dst;r.data[5]=flags;r.data[6]=mc;r.data[7]=bits(b.buffer);r.data[8]=objectResolve(1,bits(b.buffer));r.data[9]=b.srcAccessMask;r.data[10]=b.dstAccessMask;r.data[11]=b.srcQueueFamilyIndex;r.data[12]=b.dstQueueFamilyIndex;r.data[13]=b.offset;r.data[14]=b.size;r.data[15]=!b.pNext;emit(r);
 }
 if(!images || ic>128){if(ic)objectFailure(29,ic,2,7,28);return;}
 for(uint32_t i=0;i<ic;i++){
  const auto& a=images[i];uint64_t id=0;if(!queuedImage(a.image,id))continue;
  auto r=queuedRow(3,cmd);r.data[3]=bits(a.image);r.data[4]=id;r.data[5]=src;r.data[6]=dst;r.data[7]=flags;r.data[8]=mc;r.data[9]=bc;r.data[10]=a.oldLayout;r.data[11]=a.newLayout;r.data[12]=a.srcAccessMask;r.data[13]=a.dstAccessMask;r.data[14]=a.srcQueueFamilyIndex;r.data[15]=a.dstQueueFamilyIndex;memcpy(&r.data[16],&a.subresourceRange,sizeof(a.subresourceRange));r.data[19]=!a.pNext;emit(r);
 }
}
void resourceQueuedSubmission(VkQueue queue,const VkSubmitInfo* si,VkFence fence,VkResult result){
 if(!enabled())return;
 auto r=queuedRow(4,si && si->commandBufferCount==1 && si->pCommandBuffers?si->pCommandBuffers[0]:VK_NULL_HANDLE);
 r.data[3]=bits(queue);r.data[4]=bits(fence);r.data[5]=uint64_t(int64_t(result));
 if(si){r.data[6]=si->commandBufferCount;r.data[7]=si->waitSemaphoreCount;r.data[8]=si->signalSemaphoreCount;
  if(si->signalSemaphoreCount==1 && si->pSignalSemaphores)r.data[9]=bits(si->pSignalSemaphores[0]);
  const auto* ti=static_cast<const VkTimelineSemaphoreSubmitInfo*>(si->pNext);
  if(ti && ti->sType==VK_STRUCTURE_TYPE_TIMELINE_SEMAPHORE_SUBMIT_INFO && !ti->pNext && ti->waitSemaphoreValueCount==0 && ti->signalSemaphoreValueCount==1 && ti->pSignalSemaphoreValues){r.data[10]=ti->pSignalSemaphoreValues[0];r.data[11]=1;}
  else if(!ti)r.data[11]=2;
 }
 emit(r);
}
void resourceQueuedCompletion(uint64_t kind,uint64_t handle,uint64_t value,VkResult result){
 if(!enabled())return;auto r=queuedRow(5);r.data[3]=kind;r.data[4]=handle;r.data[5]=value;r.data[6]=uint64_t(int64_t(result));emit(r);
}
}

namespace jr {
void resourcePreludeTimeline(VkSemaphore semaphore,const VkSemaphoreCreateInfo* ci,VkResult result){
 if(!resourcePreludeActive())return;auto r=row(25);r.data[7]=bits(semaphore);r.data[8]=uint64_t(int64_t(result));
 const auto* type=ci?static_cast<const VkSemaphoreTypeCreateInfo*>(ci->pNext):nullptr;
 bool valid=ci && !ci->flags && type && type->sType==VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO && !type->pNext;
 r.data[9]=valid;if(valid){r.data[10]=type->semaphoreType;r.data[11]=type->initialValue;}put(r);
}
void resourceQueuedClose(uint64_t kind,uint64_t handle){if(enabled()){auto r=queuedRow(6);r.data[3]=kind;r.data[4]=handle;emit(r);}}
}

namespace jr {
void resourceComputePipelineCreated(const VkComputePipelineCreateInfo& ci,VkPipeline pipeline,VkResult result){
 uint64_t w[16]{bits(pipeline),0,0,bits(ci.layout),objectResolve(14,bits(ci.layout))};
 w[7]=objectResolve(11,bits(ci.stage.module));w[9]=1;w[13]=ci.flags;w[14]=VK_SHADER_STAGE_COMPUTE_BIT;
 uint64_t shader[16]{};w[15]=result==VK_SUCCESS && !ci.pNext && !ci.flags && !ci.stage.pNext && !ci.stage.flags && ci.stage.stage==VK_SHADER_STAGE_COMPUTE_BIT && ci.stage.pName && !strcmp(ci.stage.pName,"main") && !ci.stage.pSpecializationInfo && w[4] && objectRead(w[7],shader,11) && shader[15];
 objectRetain(12,w,true);
}
void resourceQueuedPipeline(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipeline pipeline){
 ::vkCmdBindPipeline(cmd,point,pipeline);if(!enabled())return;auto r=queuedRow(7,cmd);r.data[3]=point;r.data[4]=bits(pipeline);r.data[5]=objectResolve(12,bits(pipeline));emit(r);
}
void resourceQueuedBind(VkCommandBuffer cmd,VkPipelineBindPoint point,VkPipelineLayout layout,uint32_t first,uint32_t count,const VkDescriptorSet* sets,uint32_t offsets,const uint32_t* dynamic){
 ::vkCmdBindDescriptorSets(cmd,point,layout,first,count,sets,offsets,dynamic);if(!enabled())return;auto r=queuedRow(8,cmd);r.data[3]=point;r.data[4]=bits(layout);r.data[5]=objectResolve(14,bits(layout));r.data[6]=first;r.data[7]=count;r.data[8]=offsets;
 if(count==1 && sets && !offsets){r.data[9]=bits(sets[0]);r.data[10]=objectResolve(8,r.data[9]);r.data[11]=objectResolve(9,r.data[9],0);r.data[12]=objectResolve(9,r.data[9],1);}else objectFailure(29,count,8,7,28);emit(r);
}
void resourceQueuedPush(VkCommandBuffer cmd,VkPipelineLayout layout,VkShaderStageFlags stage,uint32_t offset,uint32_t size,const void* data){
 ::vkCmdPushConstants(cmd,layout,stage,offset,size,data);if(!enabled())return;auto r=queuedRow(9,cmd);r.data[3]=bits(layout);r.data[4]=objectResolve(14,bits(layout));r.data[5]=stage;r.data[6]=offset;r.data[7]=size;
 if(size==28 && data)memcpy(&r.data[8],data,28);else objectFailure(29,size,14,7,28);emit(r);
}
void resourceQueuedDispatch(VkCommandBuffer cmd,uint32_t x,uint32_t y,uint32_t z){
 ::vkCmdDispatch(cmd,x,y,z);if(!enabled())return;auto r=queuedRow(10,cmd);r.data[3]=x;r.data[4]=y;r.data[5]=z;emit(r);
}
}
