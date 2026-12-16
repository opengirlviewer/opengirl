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
uint64_t emit(JRRecord r){if(!on)return 0;if(used==8192)std::abort();r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();LARGE_INTEGER clock;QueryPerformanceCounter(&clock);r.clockTicks=clock.QuadPart;rows[used++]=r;return r.eventOrdinal;}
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
VKAPI_ATTR VkResult VKAPI_CALL vkMapMemory(VkDevice,VkDeviceMemory,VkDeviceSize,VkDeviceSize,VkMemoryMapFlags,void** p){static unsigned char bytes[2048];*p=bytes;++calls;return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkUnmapMemory(VkDevice,VkDeviceMemory){++calls;}
}
void fresh(){
 reset();preludeOwner=0;total=0;commandTotal=0;exportEpoch=0;exportBusy=0;
 for(auto& e:entries)e.ready=0;for(auto& c:commands)c.ready=0;
}
bool digest(const char* data,size_t n,const char* expected){
 unsigned char hash[32];jr::resourceDigest(data,n,hash);char out[65];for(unsigned i=0;i<32;i++)sprintf(out+2*i,"%02x",hash[i]);return !strcmp(out,expected);
}
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){++calls;}
int main(int argc,char** argv){
 using namespace jr;check(argc==3,"BC7 raw output and actual shader path");fresh();VkBuffer buffers[2]{};void* mapped[2]{};
 {ResourcePreludeScope scope(3);for(unsigned i=0;i<2;i++){
  VkBufferCreateInfo bc{};bc.size=2048;objectCreateBuffer({},&bc,nullptr,&buffers[i]);
  resourcePreludeMemoryType(3,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
  resourcePreludeMemory(buffers[i],h<VkDeviceMemory>(17+i),2048,3,0);resourcePreludeMap({},h<VkDeviceMemory>(17+i),0,2048,0,&mapped[i]);
 }}
 {ResourcePreludeScope scope(4);VkSemaphoreTypeCreateInfo type{};type.sType=VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO;type.semaphoreType=VK_SEMAPHORE_TYPE_TIMELINE;type.initialValue=0;VkSemaphoreCreateInfo ci{};ci.pNext=&type;resourcePreludeTimeline(h<VkSemaphore>(301),&ci,VK_SUCCESS);}
 {ResourcePreludeScope scope(1);auto cmd=h<VkCommandBuffer>(80);VkCommandBufferBeginInfo begin{};begin.flags=1;resourcePreludeBegin(cmd,&begin,VK_SUCCESS);resourcePreludeEnd(cmd,VK_SUCCESS);VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;resourcePreludeSubmit(h<VkQueue>(81),1,&si,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(81),VK_SUCCESS);}

 VkBufferCreateInfo dbc{};dbc.size=512;VkBuffer dest{};objectCreateBuffer({},&dbc,nullptr,&dest);
 FILE* shaderFile=fopen(argv[2],"rb");check(shaderFile,"actual BC7 artifact open");fseek(shaderFile,0,SEEK_END);auto shaderBytes=ftell(shaderFile);rewind(shaderFile);check(shaderBytes>=20 && shaderBytes<=1048576 && shaderBytes%4==0,"actual shader bounded");std::vector<uint32_t> code(shaderBytes/4);check(fread(code.data(),1,shaderBytes,shaderFile)==static_cast<size_t>(shaderBytes),"actual shader bytes");fclose(shaderFile);
 VkShaderModuleCreateInfo sm{};sm.codeSize=shaderBytes;sm.pCode=code.data();VkShaderModule shader{};resourceCreateShader({},&sm,nullptr,&shader);
 VkDescriptorSetLayoutBinding bindings[2]{};for(unsigned i=0;i<2;i++){bindings[i].binding=i;bindings[i].descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;bindings[i].descriptorCount=1;bindings[i].stageFlags=VK_SHADER_STAGE_COMPUTE_BIT;}
 VkDescriptorSetLayoutCreateInfo lci{};lci.bindingCount=2;lci.pBindings=bindings;VkDescriptorSetLayout layout{};resourceCreateSetLayout({},&lci,nullptr,&layout);
 VkPushConstantRange range{VK_SHADER_STAGE_COMPUTE_BIT,0,28};VkPipelineLayoutCreateInfo pci{};pci.setLayoutCount=1;pci.pSetLayouts=&layout;pci.pushConstantRangeCount=1;pci.pPushConstantRanges=&range;VkPipelineLayout pl{};resourceCreatePipelineLayout({},&pci,nullptr,&pl);
 VkComputePipelineCreateInfo cp{};cp.stage.stage=VK_SHADER_STAGE_COMPUTE_BIT;cp.stage.module=shader;cp.stage.pName="main";cp.layout=pl;VkPipeline pipeline=h<VkPipeline>(9001);resourceComputePipelineCreated(cp,pipeline,VK_SUCCESS);resourceDestroyShader({},shader,nullptr);
 VkDescriptorSetAllocateInfo ai{};ai.descriptorPool=h<VkDescriptorPool>(902);ai.descriptorSetCount=1;ai.pSetLayouts=&layout;VkDescriptorSet set{};objectAllocateSets({},&ai,&set);
 on=true;epoch=1;flushHistory();check(!failures,"persistent maps plus compute metadata");context.job=0;context.valid=JR_V_JOB;
 VkImageCreateInfo ci{};ci.imageType=VK_IMAGE_TYPE_2D;ci.format=VK_FORMAT_BC7_SRGB_BLOCK;ci.extent={16,16,1};ci.mipLevels=5;ci.arrayLayers=1;ci.samples=VK_SAMPLE_COUNT_1_BIT;ci.usage=VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;VkImage image{};objectCreateImage({},&ci,nullptr,&image);
 memset(static_cast<unsigned char*>(mapped[0])+16,255,1024);resourceQueuedWrite(700,buffers[0],h<VkDeviceMemory>(17),mapped[0],2048,16,image,16,16,5,true,true);check(rows[used-1].data[17]==1024,"actual complete 16x16 staged span");
 auto cmd=h<VkCommandBuffer>(99);VkDescriptorBufferInfo info[2]={{buffers[0],0,VK_WHOLE_SIZE},{dest,0,VK_WHOLE_SIZE}};VkWriteDescriptorSet writes[2]{};for(unsigned i=0;i<2;i++){writes[i].dstSet=set;writes[i].dstBinding=i;writes[i].descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;writes[i].descriptorCount=1;writes[i].pBufferInfo=&info[i];}auto descriptorCalls=calls;objectDescriptors({},2,writes,0,nullptr);check(calls==descriptorCalls+1,"actual descriptor update forwards exactly once");
 VkBufferMemoryBarrier sb{};sb.sType=VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;sb.buffer=buffers[0];sb.srcAccessMask=VK_ACCESS_HOST_WRITE_BIT|VK_ACCESS_TRANSFER_WRITE_BIT;sb.dstAccessMask=VK_ACCESS_SHADER_READ_BIT|VK_ACCESS_TRANSFER_READ_BIT;sb.srcQueueFamilyIndex=sb.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;sb.size=VK_WHOLE_SIZE;resourcePreludeBarrier(cmd,VK_PIPELINE_STAGE_HOST_BIT|VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT|VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,1,&sb,0,nullptr);
 resourceQueuedPipeline(cmd,VK_PIPELINE_BIND_POINT_COMPUTE,pipeline);resourceQueuedBind(cmd,VK_PIPELINE_BIND_POINT_COMPUTE,pl,0,1,&set,0,nullptr);
 uint32_t offsets[5]={0,16,20,21,22};for(unsigned mip=0;mip<5;mip++){uint32_t pc[7]={16,16,16u>>mip,16u>>mip,1u<<mip,4,offsets[mip]};resourceQueuedPush(cmd,pl,VK_SHADER_STAGE_COMPUTE_BIT,0,28,pc);auto before=calls;resourceQueuedDispatch(cmd,1,1,1);check(calls==before+1,"actual dispatch wrapper forwards once");}
 sb.buffer=dest;sb.srcAccessMask=VK_ACCESS_SHADER_WRITE_BIT;sb.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;resourcePreludeBarrier(cmd,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,1,&sb,0,nullptr);
 VkImageMemoryBarrier barrier{};barrier.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;barrier.image=image;barrier.srcQueueFamilyIndex=barrier.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;barrier.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,5,0,1};barrier.oldLayout=VK_IMAGE_LAYOUT_UNDEFINED;barrier.newLayout=VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;barrier.dstAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;resourcePreludeBarrier(cmd,VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&barrier);
 for(unsigned mip=0;mip<5;mip++){VkBufferImageCopy copy{};copy.bufferOffset=offsets[mip]*16;copy.imageSubresource={VK_IMAGE_ASPECT_COLOR_BIT,mip,0,1};copy.imageExtent={16u>>mip,16u>>mip,1};resourceQueuedCopy(cmd,dest,image,VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,1,&copy);}
 barrier.oldLayout=VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;barrier.newLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;barrier.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;barrier.dstAccessMask=VK_ACCESS_SHADER_READ_BIT;resourcePreludeBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,0,0,nullptr,0,nullptr,1,&barrier);
 VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;VkSemaphore signal=h<VkSemaphore>(301);si.signalSemaphoreCount=1;si.pSignalSemaphores=&signal;uint64_t value=7;VkTimelineSemaphoreSubmitInfo ti{};ti.sType=VK_STRUCTURE_TYPE_TIMELINE_SEMAPHORE_SUBMIT_INFO;ti.signalSemaphoreValueCount=1;ti.pSignalSemaphoreValues=&value;si.pNext=&ti;resourceQueuedSubmission(h<VkQueue>(81),&si,{},VK_SUCCESS);resourceQueuedCompletion(1,bits(signal),7,VK_SUCCESS);
 check(!failures,"actual BC7 observer no gaps");FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"raw BC7 helper records");fclose(f);printf("PASS actual BC7 observer helper %u\n",checks);
}
