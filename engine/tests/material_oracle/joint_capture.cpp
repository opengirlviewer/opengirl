#define JR_BUILD
#include "joint_objects.h"
#include "joint_recorder_vulkan.h"
#include <cstring>
#include <initializer_list>
#include "joint_capture_contract.h"
namespace {
struct CaptureSlot {
 std::atomic<uint64_t> state{0}; // 0 free,1 writing arm,2 armed,3 admitted,4 copied,5 submitted,6 complete,7 unavailable
 uint64_t iteration=0,id=0,job=0;
 JRCapture meta{};
 VkBuffer buffer{};VkDeviceMemory memory{};void* mapped=nullptr;
 uint64_t fence=0,shadowRecording=0;
};
CaptureSlot captures[JR_CAPTURE_SLOTS];
std::atomic<uint64_t> lastIteration{0}, haveIteration{0};
uint64_t shadowSubmit=0,shadowGeneration=0;
float lastShadowVP[16]{},pendingShadowVP[16]{};
uint64_t pendingCommand=0;
VkImage boundColor[8]{},boundDepth{},boundShadow{};
VkExtent2D boundExtent{};
bool imagesValid=true;
VkDevice captureDevice{};
bool prepared=false;
std::atomic<uint64_t> captureRejects{0};
bool recorderOverflow(){
 JRHeader h{};return JointRecorder_Header(&h,sizeof(h))!=JR_OK || h.overflow || h.rejected;
}
// Vulkan1.4.350 copies-buffers-images-depth-stencil: D32S8 depth aspect packs as D32.
uint64_t planeBytes(VkExtent2D extent,bool& overflow){
 uint64_t pixels=uint64_t(extent.width)*extent.height;
 if(pixels>UINT64_MAX/4){overflow=true;return UINT64_MAX;}
 return pixels*4;
}
VkImageAspectFlags depthBarrierAspects(VkFormat format){
 return VK_IMAGE_ASPECT_DEPTH_BIT |
  (format==VK_FORMAT_D32_SFLOAT_S8_UINT?VK_IMAGE_ASPECT_STENCIL_BIT:0);
}
void copyImage(VkCommandBuffer cmd,VkImage image,VkImageAspectFlags copyAspect,
 VkImageAspectFlags barrierAspects,VkImageLayout layout,
 VkExtent2D extent,VkBuffer buffer,uint64_t offset){
 VkImageMemoryBarrier b{};b.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;b.oldLayout=layout;
 b.newLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
 // VUID-VkImageMemoryBarrier-image-03320: transition/restore both aspects
 // for combined depth/stencil, without requiring separateDepthStencilLayouts.
 b.image=image;b.subresourceRange={barrierAspects,0,1,0,1};
 b.srcAccessMask=VK_ACCESS_MEMORY_WRITE_BIT|VK_ACCESS_MEMORY_READ_BIT;b.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
 vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&b);
 VkBufferImageCopy area{};area.bufferOffset=offset;area.imageSubresource={copyAspect,0,0,1};area.imageExtent={extent.width,extent.height,1};
 vkCmdCopyImageToBuffer(cmd,image,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,buffer,1,&area);
 b.oldLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.newLayout=layout;
 b.srcAccessMask=VK_ACCESS_TRANSFER_READ_BIT;b.dstAccessMask=VK_ACCESS_MEMORY_READ_BIT|VK_ACCESS_MEMORY_WRITE_BIT;
 vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,0,0,nullptr,0,nullptr,1,&b);
}
}
namespace jr {
int32_t prepareCapture(VkDevice device,VkPhysicalDevice physical){
 if(enabled() || prepared)return JR_BAD_STATE;
 captureDevice=device;
 VkPhysicalDeviceMemoryProperties props{};vkGetPhysicalDeviceMemoryProperties(physical,&props);
 for(auto& c:captures){
  VkBufferCreateInfo b{};b.sType=VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;b.size=JR_CAPTURE_SLOT_BYTES;
  b.usage=VK_BUFFER_USAGE_TRANSFER_DST_BIT;b.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
  if(vkCreateBuffer(device,&b,nullptr,&c.buffer)!=VK_SUCCESS){shutdownCapture(device);return JR_UNAVAILABLE;}
  VkMemoryRequirements req{};vkGetBufferMemoryRequirements(device,c.buffer,&req);
  uint32_t type=UINT32_MAX;
  for(uint32_t i=0;i<props.memoryTypeCount;i++)if((req.memoryTypeBits&(1u<<i)) &&
    (props.memoryTypes[i].propertyFlags&(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT))
      ==(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT)){type=i;break;}
  if(type==UINT32_MAX){shutdownCapture(device);return JR_UNAVAILABLE;}
  VkMemoryAllocateInfo a{};a.sType=VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;a.allocationSize=req.size;a.memoryTypeIndex=type;
  if(vkAllocateMemory(device,&a,nullptr,&c.memory)!=VK_SUCCESS ||
    vkBindBufferMemory(device,c.buffer,c.memory,0)!=VK_SUCCESS ||
    vkMapMemory(device,c.memory,0,JR_CAPTURE_SLOT_BYTES,0,&c.mapped)!=VK_SUCCESS){
   shutdownCapture(device);return JR_UNAVAILABLE;
  }
  c.state=0;c.meta={};
 }
 lastIteration=0;haveIteration=0;shadowSubmit=0;shadowGeneration=0;captureRejects=0;memset(boundColor,0,sizeof(boundColor));boundDepth=boundShadow=VK_NULL_HANDLE;boundExtent={};imagesValid=true;
 prepared=true;return JR_OK;
}
void shutdownCapture(VkDevice device){
 // Caller must prove no in-flight capture; never invoked from a frame hook.
 for(auto& c:captures){
  if(c.mapped)vkUnmapMemory(device,c.memory);
  if(c.buffer)vkDestroyBuffer(device,c.buffer,nullptr);
  if(c.memory)vkFreeMemory(device,c.memory,nullptr);
  c.mapped=nullptr;c.buffer=VK_NULL_HANDLE;c.memory=VK_NULL_HANDLE;c.state=0;
 }
 prepared=false;captureDevice=VK_NULL_HANDLE;
}
void admitCapture(uint64_t job,const Context& c){
 if(!(c.valid&JR_V_ITERATION))return;
 lastIteration.store(c.iteration,std::memory_order_release);haveIteration.store(1,std::memory_order_release);
 for(auto& s:captures){
  if(s.state.load(std::memory_order_acquire)!=2 || s.iteration>c.iteration)continue;
  uint64_t expected=2;
  if(!s.state.compare_exchange_strong(expected,1))continue;
  if(s.iteration!=c.iteration || !prepared){s.state.store(7);gap(20,s.id);continue;}
  s.job=job;s.meta={};s.meta.version=JR_VERSION;s.meta.bytes=sizeof(JRCapture);
  s.meta.id=s.id;s.meta.job=job;s.meta.status=3;s.meta.slot=c.slot;s.meta.fenceEpoch=fenceEpoch(c.slot);
  s.state.store(3,std::memory_order_release);
  auto r=record(JR_CAPTURE);r.job=job;r.valid|=JR_V_JOB|JR_V_CAPTURE;r.data[0]=s.id;r.data[1]=3;emit(r);
 }
}
void captureRecord(VkCommandBuffer cmd,VkDevice device,VkImage color,VkFormat colorFormat,VkExtent2D colorExtent,
 VkImage depth,VkFormat depthFormat,VkExtent2D depthExtent,VkImage shadow,VkFormat shadowFormat,VkExtent2D shadowExtent,
 const float* view,const float* projection,const float* shadowVP,uint64_t imageIndex,uint64_t imageGeneration){
 if(!enabled() || !(context.valid&JR_V_JOB))return;
 pendingCommand=bits(cmd);memcpy(pendingShadowVP,shadowVP,64);
 if(imageIndex>=8 || (boundColor[imageIndex] && boundColor[imageIndex]!=color) ||
   (boundDepth && (boundDepth!=depth || boundShadow!=shadow || boundExtent.width!=colorExtent.width || boundExtent.height!=colorExtent.height))){
  imagesValid=false;gap(22,imageIndex,imageGeneration);
 }else {boundColor[imageIndex]=color;boundDepth=depth;boundShadow=shadow;boundExtent=colorExtent;}
 for(auto& s:captures){
  if(s.state.load(std::memory_order_acquire)!=3 || s.job!=context.job)continue;
  uint64_t reject=0;
  if(!imagesValid)reject|=JR_CR_IMAGES;
  if(!prepared)reject|=JR_CR_UNPREPARED;
  if(device!=captureDevice)reject|=JR_CR_DEVICE;
  if(depthFormat!=VK_FORMAT_D32_SFLOAT && depthFormat!=VK_FORMAT_D32_SFLOAT_S8_UINT)reject|=JR_CR_DEPTH_FORMAT;
  if(shadowFormat!=VK_FORMAT_D32_SFLOAT)reject|=JR_CR_SHADOW_FORMAT;
  if(colorExtent.width!=depthExtent.width || colorExtent.height!=depthExtent.height)reject|=JR_CR_EXTENTS;
  if(colorFormat!=VK_FORMAT_B8G8R8A8_SRGB && colorFormat!=VK_FORMAT_R8G8B8A8_SRGB &&
     colorFormat!=VK_FORMAT_B8G8R8A8_UNORM && colorFormat!=VK_FORMAT_R8G8B8A8_UNORM)reject|=JR_CR_COLOR_FORMAT;
  if(!color || !depth || !shadow)reject|=JR_CR_NULL_IMAGE;
  bool arithmetic=false;
  const uint64_t colorBytes=planeBytes(colorExtent,arithmetic);
  const uint64_t depthBytes=planeBytes(depthExtent,arithmetic);
  const uint64_t shadowBytes=planeBytes(shadowExtent,arithmetic);
  if(!colorBytes)reject|=JR_CR_COLOR_ZERO;
  if(!depthBytes)reject|=JR_CR_DEPTH_ZERO;
  if(!shadowBytes)reject|=JR_CR_SHADOW_ZERO;
  if(arithmetic)reject|=JR_CR_ARITHMETIC;
  uint64_t remaining=JR_CAPTURE_SLOT_BYTES;
  for(auto bytes:{colorBytes,depthBytes,shadowBytes}){
   if(bytes>remaining)reject|=JR_CR_CAPACITY;
   else remaining-=bytes;
  }
  if(reject){
   s.state.store(7);
   auto r=record(JR_GAP);r.command=bits(cmd);r.commandGeneration=generation(r.command);
   if(r.commandGeneration)r.valid|=JR_V_COMMAND;
   r.data[0]=21;r.data[1]=s.id;r.data[2]=1;r.data[3]=reject;
   r.data[4]=colorFormat;r.data[5]=depthFormat;r.data[6]=shadowFormat;
   r.data[7]=colorExtent.width;r.data[8]=colorExtent.height;
   r.data[9]=depthExtent.width;r.data[10]=depthExtent.height;
   r.data[11]=shadowExtent.width;r.data[12]=shadowExtent.height;
   r.data[13]=colorBytes;r.data[14]=depthBytes;r.data[15]=shadowBytes;r.data[16]=JR_CAPTURE_SLOT_BYTES;
   r.data[17]=imageIndex;r.data[18]=imageGeneration;r.data[19]=bits(device);r.data[20]=bits(captureDevice);
   r.data[21]=bits(color);r.data[22]=bits(depth);r.data[23]=bits(shadow);
   r.data[24]=imagesValid;r.data[25]=prepared;r.data[26]=depthBarrierAspects(depthFormat);
   r.data[27]=VK_IMAGE_ASPECT_DEPTH_BIT;emit(r);continue;
  }
  auto& m=s.meta;m.imageIndex=imageIndex;m.imageGeneration=imageGeneration;m.width=colorExtent.width;m.height=colorExtent.height;
  m.shadowWidth=shadowExtent.width;m.shadowHeight=shadowExtent.height;m.colorFormat=colorFormat;m.depthFormat=depthFormat;m.shadowFormat=shadowFormat;
  m.colorOffset=0;m.colorBytes=colorBytes;m.depthOffset=colorBytes;m.depthBytes=depthBytes;
  m.shadowOffset=colorBytes+depthBytes;m.shadowBytes=shadowBytes;m.totalBytes=colorBytes+depthBytes+shadowBytes;
  memcpy(m.view,view,64);memcpy(m.projection,projection,64);
  s.shadowRecording=commandShadowWriter(bits(cmd));m.shadowSubmit=shadowSubmit;m.shadowGeneration=shadowGeneration;
  if(!s.shadowRecording && !shadowSubmit){s.state.store(7);gap(23,s.id);continue;}
  memcpy(m.shadowVP,s.shadowRecording?shadowVP:lastShadowVP,64);
  objectCapture(cmd,m,bits(color),bits(depth),bits(shadow));
  copyImage(cmd,color,VK_IMAGE_ASPECT_COLOR_BIT,VK_IMAGE_ASPECT_COLOR_BIT,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,colorExtent,s.buffer,m.colorOffset);
  copyImage(cmd,depth,VK_IMAGE_ASPECT_DEPTH_BIT,depthBarrierAspects(depthFormat),VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,depthExtent,s.buffer,m.depthOffset);
  copyImage(cmd,shadow,VK_IMAGE_ASPECT_DEPTH_BIT,VK_IMAGE_ASPECT_DEPTH_BIT,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,shadowExtent,s.buffer,m.shadowOffset);
  VkBufferMemoryBarrier b{};b.sType=VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;b.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;
  b.dstAccessMask=VK_ACCESS_HOST_READ_BIT;b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
  b.buffer=s.buffer;b.size=m.totalBytes;
  vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_HOST_BIT,0,0,nullptr,1,&b,0,nullptr);
  m.status=4;s.state.store(4,std::memory_order_release);
  auto r=record(JR_CAPTURE);r.command=bits(cmd);r.commandGeneration=generation(r.command);
  r.valid|=JR_V_COMMAND|JR_V_CAPTURE;r.data[0]=s.id;r.data[1]=4;r.data[2]=bits(s.buffer);
  r.data[3]=bits(color);r.data[4]=bits(depth);r.data[5]=bits(shadow);emit(r);
 }
}
void submitCaptures(uint64_t job,uint64_t submit,bool success){
 for(auto& s:captures){
  if(s.state.load(std::memory_order_acquire)!=4 || s.job!=job)continue;
  s.meta.submit=submit;s.meta.status=success?5:7;
  if(s.shadowRecording && success){s.meta.shadowSubmit=submit;s.meta.shadowGeneration=s.shadowRecording;}
  s.state.store(success?5:7,std::memory_order_release);
 }
}
void outputSubmitted(uint64_t command,uint64_t submit,bool success){
 auto generation=commandShadowWriter(command);
 if(success && generation){
  shadowGeneration=generation;shadowSubmit=submit;
  if(command==pendingCommand)memcpy(lastShadowVP,pendingShadowVP,64);
  else {shadowSubmit=0;gap(24,command,pendingCommand);}
 }
}
void completeCaptures(uint64_t slot,uint64_t fence,uint64_t retiredSubmit){
 for(auto& s:captures){
  if(s.state.load(std::memory_order_acquire)!=5 || s.meta.slot!=slot || s.meta.submit!=retiredSubmit)continue;
  s.fence=fence;s.meta.completed=1;s.meta.status=6;s.state.store(6,std::memory_order_release);
  auto r=record(JR_CAPTURE);r.valid|=JR_V_CAPTURE|JR_V_SUBMIT;r.submit=retiredSubmit;
  r.data[0]=s.id;r.data[1]=6;r.data[2]=fence;emit(r);
 }
}
}
extern "C" {
int32_t JointRecorder_ArmCapture(uint64_t iteration,uint64_t id){
 if(!prepared || !id)return JR_BAD_STATE;
 if(haveIteration.load(std::memory_order_acquire) && iteration<=lastIteration.load(std::memory_order_acquire))return JR_UNAVAILABLE;
 // Single admission producer (OA1 scheduler); this function is not a multiwriter arm API.
 for(auto& s:captures)if(s.state.load() && s.id==id)return JR_BAD_SCHEMA;
 for(auto& s:captures){
  uint64_t expected=0;if(!s.state.compare_exchange_strong(expected,1))continue;
  s.iteration=iteration;s.id=id;s.state.store(2,std::memory_order_release);
  if(haveIteration.load(std::memory_order_acquire) && iteration<=lastIteration.load(std::memory_order_acquire)){
   expected=2;if(s.state.compare_exchange_strong(expected,7)){captureRejects.fetch_add(1);return JR_UNAVAILABLE;}
   if(s.state.load(std::memory_order_acquire)==3)return JR_OK;
   return JR_UNAVAILABLE;
  }return JR_OK;
 }return JR_CAPACITY_ERROR;
}
int32_t JointRecorder_RequestCapture(uint64_t,uint64_t){return JR_UNAVAILABLE;}
int32_t JointRecorder_Capture(uint64_t id,JRCapture* meta,uint64_t bytes,void* out,uint64_t capacity,uint64_t* required){
 if(!meta || bytes<sizeof(*meta) || !required)return JR_BAD_SCHEMA;
 if(recorderOverflow())return JR_BAD_STATE;
 for(auto& s:captures)if(s.state.load(std::memory_order_acquire)==6 && s.id==id){
  *required=s.meta.totalBytes;
  if(capacity<s.meta.totalBytes || !out)return JR_CAPACITY_ERROR;
  *meta=s.meta;memcpy(out,s.mapped,size_t(s.meta.totalBytes));return JR_OK;
 }return JR_UNAVAILABLE;
}
}
