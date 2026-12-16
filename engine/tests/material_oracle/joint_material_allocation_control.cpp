// Actual observer, fake Vulkan only. No driver/renderer/provider execution.
#include "joint_objects.cpp"
#include "joint_resource_stages.cpp"
#include "joint_resource_prelude.cpp"
#include "joint_inputs.cpp"
#include "joint_ownership.cpp"
#include <vector>
#include <thread>
#include <atomic>
#include <cstdio>
#include <cstdlib>
#include <new>
namespace {
JRRecord rows[8192];std::atomic<size_t> used{0};std::atomic<uint64_t> seq{0},epoch{0};uint64_t handle=100;std::atomic<bool> on{false};unsigned calls=0,checks=0;VkResult allocResult=VK_SUCCESS,freeResult=VK_SUCCESS,resetResult=VK_SUCCESS;
std::atomic<unsigned> paused{0},releaseSink{0};unsigned pauseKind=0,pauseSub=0;unsigned failKind=0,failSub=0;bool flipEpoch=false,changeHistory=false;
void check(bool ok,const char* name){++checks;printf("%s %s\n",ok?"OK":"FAIL",name);if(!ok)std::exit(1);}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
void reset(){used=0;seq=0;epoch=0;on=false;for(auto& p:passes){p.epoch=0;p.active=false;}for(auto& o:objects){o.~Object();new(&o)Object();}failures=0;historyTotal=0;historyEpoch=0;historyBusy=0;for(auto& f:history)f.ready=0;for(auto& a:attempts)a=0;for(auto& a:accepted)a=0;}
bool lastGap(uint64_t n){return used && rows[used-1].kind==JR_GAP && rows[used-1].data[1]==n;}
}
namespace jr {
void j7ClockAfterWrite(uint64_t,uint64_t,uint64_t,const void*,uint64_t){}
thread_local Context context{};
uint64_t fenceEpoch(uint64_t){return 1;}
uint64_t snapshotUBO(uint64_t,uint64_t,const void*,uint64_t){return nextId();}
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
 r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();r.clockTicks=tick();rows[index]=r;return r.eventOrdinal;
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
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice,const VkDescriptorSetAllocateInfo* ai,VkDescriptorSet* out){++calls;if(allocResult==VK_SUCCESS)for(uint32_t i=0;i<ai->descriptorSetCount;i++)out[i]=h<VkDescriptorSet>(++handle);return allocResult;}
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
extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkFreeDescriptorSets(VkDevice,VkDescriptorPool,uint32_t,const VkDescriptorSet*){++calls;return freeResult;}
VKAPI_ATTR VkResult VKAPI_CALL vkResetDescriptorPool(VkDevice,VkDescriptorPool,VkDescriptorPoolResetFlags){++calls;return resetResult;}
}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"output path");fresh();
 for(auto& m:materials){m.~MaterialState();new(&m)MaterialState();}identities=0;registryFull=0;preStartReject=0;
 auto bytes=ownershipStorageBytes();check(bytes<=32768 && objectStorageBytes()==249712,"unchanged bounded registries");
 VkDescriptorSetLayoutBinding binding{0,VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,1,VK_SHADER_STAGE_VERTEX_BIT,nullptr};
 VkDescriptorSetLayoutCreateInfo ci{};ci.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;ci.bindingCount=1;ci.pBindings=&binding;
 VkDescriptorSetLayout layout{},wrong{};resourceCreateSetLayout({},&ci,nullptr,&layout);
 binding.descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;resourceCreateSetLayout({},&ci,nullptr,&wrong);
 VkDescriptorSetLayout layouts[2]{layout,layout};VkDescriptorSetAllocateInfo ai{};ai.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;ai.descriptorPool=h<VkDescriptorPool>(888);ai.descriptorSetCount=2;ai.pSetLayouts=layouts;
 VkDescriptorSet sets[2]{};auto calls0=calls;check(materialAllocateSets(h<VkDevice>(777),&ai,sets,3000)==VK_SUCCESS && calls==calls0+1,"preStart two-set Vulkan allocation exactly once");
 check(used==0,"preStart no emitted records");
 auto g0=objectResolve(8,bits(sets[0])),g1=objectResolve(8,bits(sets[1]));auto* m0=findSet(bits(sets[0]));auto* m1=findSet(bits(sets[1]));
 check(g0 && g1 && g0!=g1 && m0 && m1 && m0->creation!=g0,"unequal registry identities retained");
 check(find(8,bits(sets[0]))->words[4]==objectResolve(13,bits(layout)) && find(8,bits(sets[1]))->words[3]==777,"actual per-frame layout pool device");
 on=true;epoch=1;freeResult=VK_ERROR_OUT_OF_HOST_MEMORY;calls0=calls;
 materialFreeSet(h<VkDevice>(777),ai.descriptorPool,&sets[0],3000,0);
 check(calls==calls0+1 && m0->live && objectResolve(8,bits(sets[0]))==g0,"failed free once retains both registries");
 auto a=rows[0]; // allocation may precede generic export; locate exact emitted material record.
 bool joined=false;for(size_t i=0;i<used;i++)if(rows[i].kind==JR_DESC_ALLOC && rows[i].data[0]==bits(sets[0]))joined=rows[i].data[9]==g0 && rows[i].data[10]==objectResolve(13,bits(layout));
 check(joined,"restored allocation links actual unequal generic identity");
 objectUse(8,bits(sets[0]));objectUse(13,bits(wrong));
 auto use=record(JR_EXTERNAL);emit(use);writeCase(argv[1],"allocation");
 uint64_t d[16]{bits(sets[0]),0,0};d[9]=g0;auto dep=objectRetain(9,d,true,0);
 freeResult=VK_SUCCESS;calls0=calls;materialFreeSet(h<VkDevice>(777),ai.descriptorPool,&sets[0],3000,0);
 check(calls==calls0+1 && !m0->live && !objectResolve(8,bits(sets[0])) && !byId(dep)->live,"successful free once retires set and dependent records");
 handle=bits(sets[0])-1;ai.descriptorSetCount=1;VkDescriptorSet reused{};materialAllocateSets(h<VkDevice>(777),&ai,&reused,3001);
 check(reused==sets[0] && objectResolve(8,bits(reused))!=g0 && findSet(bits(reused))->creation!=m0->creation,"raw handle reuse fresh both identities");
 check(!byId(g0)->live && !m0->live,"reuse never resurrects old identities");
 auto live=objectResolve(8,bits(reused));resetResult=VK_ERROR_OUT_OF_HOST_MEMORY;calls0=calls;materialResetPool({},ai.descriptorPool,0);
 check(calls==calls0+1 && objectResolve(8,bits(reused))==live && findSet(bits(reused))->live,"failed pool reset keeps identities");
 resetResult=VK_SUCCESS;calls0=calls;materialResetPool({},ai.descriptorPool,0);
 check(calls==calls0+1 && !objectResolve(8,bits(reused)) && !findSet(bits(reused))->live && !m1->live,"successful pool reset retires all frame sets both registries");
 layouts[0]=wrong;materialAllocateSets(h<VkDevice>(777),&ai,&reused,3002);
 check(find(8,bits(reused))->words[4]==objectResolve(13,bits(wrong)) && find(8,bits(reused))->words[4]!=objectResolve(13,bits(layout)),"actual wrong layout differs from pipeline intent");
 calls0=calls;materialDestroyPool({},ai.descriptorPool,nullptr);
 check(calls==calls0+1 && !objectResolve(8,bits(reused)) && !findSet(bits(reused))->live,"pool destroy once retires both registries");
 auto identities0=identities.load();allocResult=VK_ERROR_OUT_OF_HOST_MEMORY;calls0=calls;materialAllocateSets({},&ai,&reused,3003);
 check(calls==calls0+1 && identities==identities0 && !objectResolve(8,bits(reused)),"allocation failure no new identity");
 printf("PASS %u checks MATERIAL_BYTES %llu OBJECT_BYTES %llu\n",checks,(unsigned long long)bytes,(unsigned long long)objectStorageBytes());
}
