// Actual observer, fake Vulkan only. No driver/renderer/provider execution.
#include "joint_objects.cpp"
#include "joint_resource_stages.cpp"
#include "joint_resource_prelude.cpp"
#include "joint_inputs.cpp"
#include <vector>
#include <cstdio>
#include <cstdlib>
#include <new>
namespace {
JRRecord rows[8192];size_t used=0;uint64_t seq=0,epoch=0,handle=100;bool on=false;unsigned calls=0,checks=0;
void check(bool ok,const char* name){++checks;printf("%s %s\n",ok?"OK":"FAIL",name);if(!ok)std::exit(1);}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
void reset(){used=0;seq=0;epoch=0;on=false;for(auto& p:passes){p.epoch=0;p.active=false;}for(auto& o:objects){o.~Object();new(&o)Object();}failures=0;historyTotal=0;historyEpoch=0;historyBusy=0;for(auto& f:history)f.ready=0;for(auto& a:attempts)a=0;for(auto& a:accepted)a=0;}
bool lastGap(uint64_t n){return used && rows[used-1].kind==JR_GAP && rows[used-1].data[1]==n;}
}
namespace jr {
void j7ClockAfterWrite(uint64_t,uint64_t,uint64_t,const void*,uint64_t){}
thread_local Context context{};
bool enabled(){return on;}uint64_t observationEpoch(){return epoch;}uint64_t nextId(){return ++seq;}
uint64_t generation(uint64_t c){return c==99?900:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.slot=context.slot;r.job=context.job;return r;}
uint64_t bufferBytes(uint64_t logical,uint64_t type,const void* p,uint64_t n){
 auto snap=nextId();for(uint64_t off=0;off<n;off+=208){auto r=record(JR_BUFFER_BYTES);r.data[0]=logical;r.data[1]=type;r.data[2]=n;r.data[3]=snap;r.data[4]=off;r.data[5]=std::min<uint64_t>(208,n-off);memcpy(&r.data[6],static_cast<const char*>(p)+off,r.data[5]);emit(r);}return snap;
}
VkResult submit(VkQueue,uint32_t,const VkSubmitInfo*,VkFence,uint64_t route,uint64_t,uint64_t){check(route==4,"aux submission distinct route");return VK_SUCCESS;}
uint64_t emit(JRRecord r){if(!on)return 0;if(used==8192)std::abort();r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();rows[used++]=r;return r.eventOrdinal;}
void gap(uint64_t k,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=k;r.data[1]=a;r.data[2]=b;emit(r);}
}
extern "C" {
VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){++calls;}
VKAPI_ATTR VkResult VKAPI_CALL vkQueueWaitIdle(VkQueue){++calls;return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkWaitForFences(VkDevice,uint32_t,const VkFence*,VkBool32,uint64_t){++calls;return VK_SUCCESS;}
#define CREATE(F,CI,T) VKAPI_ATTR VkResult VKAPI_CALL F(VkDevice,const CI*,const VkAllocationCallbacks*,T* out){++calls;*out=h<T>(++handle);return VK_SUCCESS;}
CREATE(vkCreateBuffer,VkBufferCreateInfo,VkBuffer)
CREATE(vkCreateImage,VkImageCreateInfo,VkImage)
CREATE(vkCreateImageView,VkImageViewCreateInfo,VkImageView)
CREATE(vkCreateFramebuffer,VkFramebufferCreateInfo,VkFramebuffer)
CREATE(vkCreateRenderPass,VkRenderPassCreateInfo,VkRenderPass)
#define DESTROY(F,T) VKAPI_ATTR void VKAPI_CALL F(VkDevice,T,const VkAllocationCallbacks*){++calls;}
DESTROY(vkDestroyBuffer,VkBuffer)
DESTROY(vkDestroyImage,VkImage)
DESTROY(vkDestroyImageView,VkImageView)
DESTROY(vkDestroyFramebuffer,VkFramebuffer)
DESTROY(vkDestroyRenderPass,VkRenderPass)
DESTROY(vkDestroyDescriptorPool,VkDescriptorPool)
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice,const VkDescriptorSetAllocateInfo* ai,VkDescriptorSet* out){++calls;for(uint32_t i=0;i<ai->descriptorSetCount;i++)out[i]=h<VkDescriptorSet>(++handle);return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint32_t,const VkCopyDescriptorSet*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdBeginRenderPass(VkCommandBuffer,const VkRenderPassBeginInfo*,VkSubpassContents){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdEndRenderPass(VkCommandBuffer){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdCopyBuffer(VkCommandBuffer,VkBuffer,VkBuffer,uint32_t,const VkBufferCopy*){++calls;}
}

extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkCreateGraphicsPipelines(VkDevice,VkPipelineCache,uint32_t n,const VkGraphicsPipelineCreateInfo*,const VkAllocationCallbacks*,VkPipeline* out){++calls;for(uint32_t i=0;i<n;i++)out[i]=h<VkPipeline>(++handle);return VK_SUCCESS;}
DESTROY(vkDestroyPipeline,VkPipeline)
CREATE(vkCreateSampler,VkSamplerCreateInfo,VkSampler)
CREATE(vkCreateShaderModule,VkShaderModuleCreateInfo,VkShaderModule)
CREATE(vkCreateDescriptorSetLayout,VkDescriptorSetLayoutCreateInfo,VkDescriptorSetLayout)
CREATE(vkCreatePipelineLayout,VkPipelineLayoutCreateInfo,VkPipelineLayout)
DESTROY(vkDestroySampler,VkSampler)
DESTROY(vkDestroyShaderModule,VkShaderModule)
DESTROY(vkDestroyDescriptorSetLayout,VkDescriptorSetLayout)
DESTROY(vkDestroyPipelineLayout,VkPipelineLayout)
VKAPI_ATTR void VKAPI_CALL vkCmdPipelineBarrier(VkCommandBuffer,VkPipelineStageFlags,VkPipelineStageFlags,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t,const VkImageMemoryBarrier*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdCopyBufferToImage(VkCommandBuffer,VkBuffer,VkImage,VkImageLayout,uint32_t,const VkBufferImageCopy*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdBindPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdBindDescriptorSets(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdPushConstants(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdSetViewport(VkCommandBuffer,uint32_t,uint32_t,const VkViewport*){++calls;}
VKAPI_ATTR void VKAPI_CALL vkCmdSetScissor(VkCommandBuffer,uint32_t,uint32_t,const VkRect2D*){++calls;}
VKAPI_ATTR VkResult VKAPI_CALL vkMapMemory(VkDevice,VkDeviceMemory,VkDeviceSize,VkDeviceSize,VkMemoryMapFlags,void** p){static unsigned char bytes[256];*p=bytes;++calls;return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkUnmapMemory(VkDevice,VkDeviceMemory){++calls;}
}
void fresh(){
 reset();preludeOwner=0;total=0;commandTotal=0;exportEpoch=0;exportBusy=0;
 for(auto& e:entries)e.ready=0;for(auto& c:commands)c.ready=0;
}
bool digest(const char* data,size_t n,const char* expected){
 unsigned char hash[32];jr::resourceDigest(data,n,hash);char out[65];for(unsigned i=0;i<32;i++)sprintf(out+2*i,"%02x",hash[i]);return !strcmp(out,expected);
}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"default raw output");
 fresh();{ResourcePreludeScope invalid(5);check(!invalid.acquired,"unknown role rejects");}check(failures!=0,"unknown role retained failure");
 fresh();{ResourcePreludeScope outer(2);{ResourcePreludeScope nested(1);check(!nested.acquired,"nested role rejects");}check(resourcePreludeActive(),"nested failure preserves owner");}check(failures!=0,"nested retained failure");
 fresh();{ResourcePreludeScope first(2);} {ResourcePreludeScope twice(2);check(!twice.acquired,"duplicate role rejects");}check(failures!=0,"duplicate retained failure");
 fresh();const unsigned char pixels[5][4]={{255,255,255,255},{128,128,255,255},{255,255,255,255},{0,0,0,255},{0,60,0,0}};
 {ResourcePreludeScope scope(2);check(scope.acquired,"default role acquired");
 for(unsigned i=0;i<5;i++){
  unsigned faces=i==3?6:1,bytes=4*faces;
  VkBufferCreateInfo bc{};bc.size=bytes;VkBuffer src{};objectCreateBuffer({},&bc,nullptr,&src);auto memory=h<VkDeviceMemory>(17+i);
  resourcePreludeMemoryType(3,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);resourcePreludeMemory(src,memory,bytes,3,0);
  void* mapped=nullptr;resourcePreludeMap({},memory,0,bytes,0,&mapped);for(unsigned f=0;f<faces;f++)memcpy(static_cast<unsigned char*>(mapped)+f*4,pixels[i],4);resourcePreludeUpload(src,memory,0,bytes,mapped);resourcePreludeUnmap({},memory);
  VkImageCreateInfo ci{};ci.imageType=VK_IMAGE_TYPE_2D;ci.format=i==3?VK_FORMAT_R8G8B8A8_UNORM:i==4?VK_FORMAT_R16G16_SFLOAT:VK_FORMAT_R8G8B8A8_SRGB;ci.extent={1,1,1};ci.mipLevels=1;ci.arrayLayers=faces;ci.flags=faces==6?VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT:0;ci.samples=VK_SAMPLE_COUNT_1_BIT;ci.usage=VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;
  VkImage image{};objectCreateImage({},&ci,nullptr,&image);
  for(unsigned stage=0;stage<3;stage++){
   auto cmd=h<VkCommandBuffer>(123+i*3+stage);VkCommandBufferBeginInfo begin{};begin.flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;resourcePreludeBegin(cmd,&begin,VK_SUCCESS);
   if(stage==1){for(unsigned face=0;face<faces;face++){VkBufferImageCopy copy{};copy.bufferOffset=face*4;copy.imageSubresource={VK_IMAGE_ASPECT_COLOR_BIT,0,face,1};copy.imageExtent={1,1,1};auto before=calls;resourcePreludeCopy(cmd,src,image,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,1,&copy);check(calls==before+1,"actual default copy forwarded once");}}
   else {VkImageMemoryBarrier barrier{};barrier.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;barrier.image=image;barrier.srcQueueFamilyIndex=barrier.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;barrier.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,faces};
    barrier.oldLayout=stage==0?VK_IMAGE_LAYOUT_UNDEFINED:VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;barrier.newLayout=stage==0?VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;barrier.srcAccessMask=stage==0?0:VK_ACCESS_TRANSFER_WRITE_BIT;barrier.dstAccessMask=stage==0?VK_ACCESS_TRANSFER_WRITE_BIT:VK_ACCESS_SHADER_READ_BIT;
    resourcePreludeBarrier(cmd,stage==0?VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT:VK_PIPELINE_STAGE_TRANSFER_BIT,stage==0?VK_PIPELINE_STAGE_TRANSFER_BIT:VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,0,0,nullptr,0,nullptr,1,&barrier);
   }
   resourcePreludeEnd(cmd,VK_SUCCESS);VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;resourcePreludeSubmit(h<VkQueue>(81),1,&si,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(81),VK_SUCCESS);
  }
  objectDestroyBuffer({},src,nullptr);
  VkImageViewCreateInfo vc{};vc.image=image;vc.format=ci.format;vc.viewType=faces==6?VK_IMAGE_VIEW_TYPE_CUBE:VK_IMAGE_VIEW_TYPE_2D;vc.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,faces};VkImageView view{};objectCreateView({},&vc,nullptr,&view);
 }
 }
 {ResourcePreludeScope later(1);check(later.acquired,"distinct later IBL role");}
 on=true;epoch=1;flushHistory();check(!failures,"complete actual-helper defaults no gaps");check(resourcePreludeBytes()==251944 && resourcePreludeCount()<=640,"fixed metadata and finite records");
 FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"raw defaults evidence");fclose(f);printf("PASS actual default helper %u\n",checks);
}
