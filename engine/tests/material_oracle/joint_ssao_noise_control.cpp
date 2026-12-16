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

extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){}
int main(int argc,char**argv){
 using namespace jr;check(argc==2,"fresh raw");fresh();VkImage image{};VkImageView view{};VkBuffer buffer{};
 {ResourcePreludeScope scope(5);
  VkImageCreateInfo ci{};ci.format=VK_FORMAT_R8G8B8A8_UNORM;ci.extent={4,4,1};ci.mipLevels=ci.arrayLayers=1;ci.samples=VK_SAMPLE_COUNT_1_BIT;ci.imageType=VK_IMAGE_TYPE_2D;ci.usage=VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;
  objectCreateImage({},&ci,nullptr,&image);
  VkImageViewCreateInfo vi{};vi.image=image;vi.format=ci.format;vi.viewType=VK_IMAGE_VIEW_TYPE_2D;vi.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};objectCreateView({},&vi,nullptr,&view);
  VkBufferCreateInfo bc{};bc.size=64;bc.usage=VK_BUFFER_USAGE_TRANSFER_SRC_BIT;objectCreateBuffer({},&bc,nullptr,&buffer);
  auto memory=h<VkDeviceMemory>(771);resourcePreludeMemoryType(1,6);resourcePreludeMemory(buffer,memory,64,1,0);
  void*p=nullptr;resourcePreludeMap({},memory,0,64,0,&p);for(unsigned i=0;i<64;i++)static_cast<unsigned char*>(p)[i]=i^0xa5;
  resourcePreludeUpload(buffer,memory,0,64,p);resourcePreludeUnmap({},memory);
  for(unsigned i=0;i<3;i++){
   auto cmd=h<VkCommandBuffer>(800+i);VkCommandBufferBeginInfo bi{};bi.flags=1;resourcePreludeBegin(cmd,&bi,VK_SUCCESS);
   if(i==1){VkBufferImageCopy copy{};copy.imageSubresource={1,0,0,1};copy.imageExtent={4,4,1};resourcePreludeCopy(cmd,buffer,image,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,1,&copy);}
   else{VkImageMemoryBarrier b{};b.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;b.image=image;b.subresourceRange={1,0,1,0,1};b.oldLayout=i?VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:VK_IMAGE_LAYOUT_UNDEFINED;b.newLayout=i?VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;b.srcAccessMask=i?VK_ACCESS_TRANSFER_WRITE_BIT:0;b.dstAccessMask=i?VK_ACCESS_SHADER_READ_BIT:VK_ACCESS_TRANSFER_WRITE_BIT;b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
    resourcePreludeBarrier(cmd,i?VK_PIPELINE_STAGE_TRANSFER_BIT:VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,i?VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT:VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&b);}
   resourcePreludeEnd(cmd,VK_SUCCESS);VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;resourcePreludeSubmit(h<VkQueue>(900),1,&si,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(900),VK_SUCCESS);
  }
 }
 check(!failures&&commandTotal==3,"three actual helper submissions/completions");
 on=true;epoch=1;flushHistory();FILE*f=fopen(argv[1],"wb");check(f&&fwrite(rows,sizeof(JRRecord),used,f)==used,"raw complete noise");fclose(f);
 printf("PASS noise viewGeneration=%llu records=%llu prelude=%llu\n",(unsigned long long)objectResolve(3,bits(view)),(unsigned long long)used,(unsigned long long)total.load());
}
