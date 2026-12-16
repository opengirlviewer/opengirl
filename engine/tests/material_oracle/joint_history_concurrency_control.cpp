// Actual observer, fake Vulkan only. No driver/renderer/provider execution.
#include "joint_objects.cpp"
#include "joint_resource_stages.cpp"
#include "joint_resource_prelude.cpp"
#include "joint_inputs.cpp"
#include <vector>
#include <thread>
#include <atomic>
#include <cstdio>
#include <cstdlib>
#include <new>
namespace {
JRRecord rows[8192];std::atomic<size_t> used{0};std::atomic<uint64_t> seq{0},epoch{0};uint64_t handle=100;std::atomic<bool> on{false};unsigned calls=0,checks=0;
std::atomic<unsigned> paused{0},releaseSink{0};unsigned pauseKind=0,pauseSub=0;unsigned failKind=0,failSub=0;bool flipEpoch=false,changeHistory=false;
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
uint64_t emit(JRRecord r){
 if(!on)return 0;
 if(r.kind==pauseKind && r.data[1]==pauseSub){paused=1;while(!releaseSink.load())std::this_thread::yield();}
 if(r.kind==failKind && r.data[1]==failSub)return 0;
 if(changeHistory && r.kind==40 && r.data[1]==25){++historyTotal;changeHistory=false;}
 if(flipEpoch && r.kind==40 && r.data[1]==25){++epoch;flipEpoch=false;}
 auto index=used.fetch_add(1);if(index>=8192)std::abort();
 r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();rows[index]=r;return r.eventOrdinal;
}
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
 reset();pauseKind=pauseSub=failKind=failSub=0;paused=releaseSink=0;flipEpoch=false;changeHistory=false;preludeOwner=0;total=0;commandTotal=0;exportEpoch=0;exportBusy=0;
 for(auto& e:entries)e.ready=0;for(auto& c:commands)c.ready=0;
}
void writeCase(const char* root,const char* name){
 char path[1024];std::snprintf(path,sizeof(path),"%s/%s.bin",root,name);FILE* f=std::fopen(path,"wb");check(f!=nullptr,"open controlled raw output");
 auto n=used.load();check(std::fwrite(rows,sizeof(JRRecord),n,f)==n,"write complete raw");std::fclose(f);
}
void seed(unsigned failuresN=0){
 fresh();uint64_t w[16]{777,64,1};jr::objectRetain(1,w,true,0);
 {jr::ResourcePreludeScope scope(1);} // bounded actual prelude begin/end
 for(unsigned i=0;i<failuresN;i++)jr::objectFailure(3,900+i,1,1,77);
 on=true;epoch=1;
}
void concurrent(const char* root,const char* name,unsigned n){
 seed(n);pauseKind=40;pauseSub=24;
 std::thread winner([]{jr::objectUse(1,777);});
 while(!paused.load())std::this_thread::yield();
 std::thread losers[16];for(auto& t:losers)t=std::thread([]{jr::objectUse(1,777);});for(auto& t:losers)t.join();
 check(historyBusy==1,"winner retains nonwaiting export ownership");
 releaseSink=1;winner.join();pauseKind=0;
 check(historyEpoch==1,"winner attempt ends");
 size_t gaps=0;for(size_t i=0;i<used;i++)if(rows[i].kind==JR_GAP)++gaps;
 check(gaps==n,"losers do not manufacture gaps");
 auto count=used.load();flushHistory();check(used==count,"no repeated export");
 writeCase(root,name);
}
int main(int argc,char** argv){
 check(argc==2,"fresh output directory argument");
 check(jr::objectStorageBytes()==249712 && jr::resourcePreludeBytes()==251944,"unchanged fixed metadata");
 concurrent(argv[1],"zero",0);concurrent(argv[1],"nonzero",2);
 seed();jr::objectRetire(1,777);flushHistory();writeCase(argv[1],"retired");
 seed();historyTotal=1;flushHistory();writeCase(argv[1],"pending");
 seed();failKind=40;failSub=25;flushHistory();writeCase(argv[1],"failed-counter");
 seed();failKind=40;failSub=10;flushHistory();writeCase(argv[1],"failed-object");
 seed();failKind=40;failSub=26;flushHistory();writeCase(argv[1],"failed-prelude");
 seed(1);failKind=JR_GAP;failSub=3;flushHistory();writeCase(argv[1],"failed-history");
 seed();failKind=40;failSub=30;flushHistory();writeCase(argv[1],"failed-terminal");
 seed();flipEpoch=true;flushHistory();writeCase(argv[1],"crossed-epoch");
 seed();changeHistory=true;flushHistory();writeCase(argv[1],"changed-history");
 seed();on=false;flushHistory();check(!used,"disabled no export");on=true;flushHistory();writeCase(argv[1],"after-disabled");
 seed();flushHistory();used=0;seq=0;epoch=2;flushHistory();writeCase(argv[1],"second-epoch");
 std::printf("PASS %u actual-helper checks\n",checks);return 0;
}
