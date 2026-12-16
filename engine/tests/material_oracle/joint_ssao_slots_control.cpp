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
bool allocFail=false;
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice,const VkDescriptorSetAllocateInfo* ai,VkDescriptorSet* out){++calls;if(allocFail)return VK_ERROR_OUT_OF_POOL_MEMORY;for(uint32_t i=0;i<ai->descriptorSetCount;i++)out[i]=h<VkDescriptorSet>(++handle);return VK_SUCCESS;}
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
VkDescriptorSet lastBound{};
VKAPI_ATTR void VKAPI_CALL vkCmdBindDescriptorSets(VkCommandBuffer cmd,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t n,const VkDescriptorSet* sets,uint32_t,const uint32_t*){++calls;check(n==1,"one bound set");lastBound=sets[0];jr::objectDescriptorUse(cmd,jr::bits(sets[0]));}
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

#include "../../vk_context.h"
#include "../../renderer_types.h"
#include <array>
#include <stdexcept>
#define private public
#include "../../ssao_system.h"
#undef private
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){}
extern "C" VKAPI_ATTR void VKAPI_CALL vkFreeMemory(VkDevice,VkDeviceMemory,const VkAllocationCallbacks*){++calls;}
unsigned poolSets=0,poolDescriptors=0;
bool poolFail=false;
extern "C" VKAPI_ATTR VkResult VKAPI_CALL vkCreateDescriptorPool(VkDevice,const VkDescriptorPoolCreateInfo* ci,const VkAllocationCallbacks*,VkDescriptorPool* out){
 ++calls;poolSets=ci->maxSets;poolDescriptors=ci->pPoolSizes[0].descriptorCount;
 if(poolFail)return VK_ERROR_OUT_OF_POOL_MEMORY;*out=h<VkDescriptorPool>(++handle);return VK_SUCCESS;
}
#undef VK_CHECK
#define VK_CHECK(x) do {if((x)!=VK_SUCCESS)throw std::runtime_error("fake failed API");} while(0)
#define vkAllocateDescriptorSets jr::objectAllocateSets
#define vkUpdateDescriptorSets jr::objectDescriptors
#define vkDestroyDescriptorPool jr::objectDestroyPool
#include "joint_ssao_slots_methods.inc"
#undef vkAllocateDescriptorSets
#undef vkUpdateDescriptorSets
#undef vkDestroyDescriptorPool
// Resize resource construction is modeled; the exact resize method remains compiled.
void SSAOSystem::cleanupResources(){}
void SSAOSystem::initResources(uint32_t w,uint32_t hgt){_aoWidth=w/2;_aoHeight=hgt/2;_aoView=h<VkImageView>(225);}
void SSAOSystem::initFramebuffers(){}
int main(int argc,char**argv){
 using namespace jr;check(argc==2,"fresh raw output");fresh();VulkanContext ctx;SSAOSystem a{};a._ctx=&ctx;
 auto before=calls;a.initDescriptorPool();check(calls==before+1&&poolSets==2*kEngineFramesInFlight&&poolDescriptors==5*kEngineFramesInFlight,"actual bounded pool reservation");
 poolFail=true;try{a.initDescriptorPool();check(false,"pool failure throws");}catch(const std::runtime_error&){check(true,"pool failure preserved");}poolFail=false;
 uint64_t w[16]{111,~0ull};add(13,w,true);w[0]=112;add(13,w,true);
 a._ssaoDescSetLayout=h<VkDescriptorSetLayout>(111);a._blurDescSetLayout=h<VkDescriptorSetLayout>(112);
 allocFail=true;before=calls;try{a.initDescriptorSets();check(false,"allocation failure");}catch(const std::runtime_error&){check(calls==before+1&&!a._ssaoDescSets[0],"failed allocation no identity");}allocFail=false;
 before=calls;a.initDescriptorSets();check(calls==before+2*kEngineFramesInFlight,"all slot pairs allocated once");
 for(unsigned i=0;i<kEngineFramesInFlight;i++)for(unsigned j=0;j<kEngineFramesInFlight;j++){
  check(a._ssaoDescSets[i]!=a._blurDescSets[j],"separate pass sets");if(i!=j)check(a._ssaoDescSets[i]!=a._ssaoDescSets[j]&&a._blurDescSets[i]!=a._blurDescSets[j],"separate slot sets");
 }
 for(uint64_t raw:{222ull,223ull,224ull,225ull,226ull,227ull}){uint64_t v[16]{raw};add(3,v,true);}
 w[0]=333;w[1]=0;add(10,w,true);a._aoSampler=h<VkSampler>(333);a._noiseView=h<VkImageView>(224);a._aoView=h<VkImageView>(225);
 a._aoWidth=64;a._aoHeight=32;on=true;epoch=1;flushHistory();
 uint64_t ids[kEngineFramesInFlight]{};
 for(unsigned slot=0;slot<kEngineFramesInFlight;slot++){
  context.slot=slot;context.job=slot;
  a.recordSSAOPass(h<VkCommandBuffer>(99),slot,{},h<VkImageView>(222),h<VkImageView>(223),128,64);
  check(lastBound==a._ssaoDescSets[slot],"actual SSAO bind selects slot");
  ids[slot]=id(find(5,bits(a._ssaoDescSets[slot]),0));
  a.recordBlurPass(h<VkCommandBuffer>(99),slot,128,64);check(lastBound==a._blurDescSets[slot],"actual blur same slot");
 }
 check(byId(ids[0])->live.load()&&byId(ids[1])->live.load(),"alternate slot leaves prior immutable writes live");
 a.updateDescriptorSets(0,h<VkImageView>(222),h<VkImageView>(223));check(!byId(ids[0])->live.load()&&byId(ids[1])->live.load(),"equal reuse retires only selected slot");
 auto equal=id(find(5,bits(a._ssaoDescSets[0]),0));check(equal!=ids[0],"equal write remains distinct");
 auto count=accepted[8].load();a.recreateOnResize(256,128);
 check(accepted[8].load()==count,"resize keeps allocations");
 for(unsigned slot=0;slot<kEngineFramesInFlight;slot++){
  a.recordSSAOPass(h<VkCommandBuffer>(99),slot,{},h<VkImageView>(226),h<VkImageView>(227),256,128);
  auto* v=find(5,bits(a._ssaoDescSets[slot]),0);check(v->words[2]==objectResolve(3,226),"resize refresh actual current depth");
  a.recordBlurPass(h<VkCommandBuffer>(99),slot,256,128);
 }
 before=calls;try{a.recordSSAOPass(h<VkCommandBuffer>(99),kEngineFramesInFlight,{},h<VkImageView>(222),h<VkImageView>(223),128,64);check(false,"invalid slot");}catch(const std::out_of_range&){check(calls==before,"invalid SSAO slot before Vulkan");}
 try{a.recordBlurPass(h<VkCommandBuffer>(99),kEngineFramesInFlight,128,64);check(false,"invalid blur slot");}catch(const std::out_of_range&){check(calls==before,"invalid blur slot before Vulkan");}
 auto set=a._ssaoDescSets[0];a.cleanup();check(!a._ctx&&!a._ssaoDescSets[0]&&!a._blurDescSets[1],"cleanup clears local pair handles");
 check(!find(8,bits(set))->live.load(),"actual pool teardown retires allocation");
 before=calls;a.cleanup();check(calls==before,"second cleanup no Vulkan");
 FILE*f=fopen(argv[1],"wb");check(f&&fwrite(rows,sizeof(JRRecord),used,f)==used,"raw actual helper records");fclose(f);
 printf("PASS slot methods %u checks sizeofSSAO=%zu pairBytes=%zu records=%zu\n",checks,sizeof(SSAOSystem),sizeof(a._ssaoDescSets)+sizeof(a._blurDescSets),used);
}
