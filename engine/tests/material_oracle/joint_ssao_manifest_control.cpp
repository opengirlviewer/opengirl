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
JRRecord rows[8192];size_t used=0;uint64_t seq=0,epoch=0,handle=100;bool on=false;unsigned calls=0,checks=0;int dropPage=-1,epochPage=-1;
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
uint64_t emit(JRRecord r){if(!on)return 0;if(r.kind==40 && r.data[0]==4 && r.data[1]==33){int page=int(r.data[5]*2+r.data[6]);if(page==dropPage)return 0;if(page==epochPage)++epoch;}if(used==8192)std::abort();r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();rows[used++]=r;return r.eventOrdinal;}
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

void save(const char* root,const char* name){
 char path[1024];snprintf(path,sizeof(path),"%s/%s.bin",root,name);
 FILE*f=fopen(path,"wb");check(f!=nullptr,"fresh trace output");fwrite(rows,sizeof(JRRecord),used,f);fclose(f);
}
void fill(unsigned n){for(unsigned i=0;i<n;i++){uint64_t w[16]{10000+i};check(add(1,w,true)!=nullptr,"bounded immutable allocation");}}
unsigned subtype(unsigned n){unsigned count=0;for(unsigned i=0;i<used;i++)count+=rows[i].kind==40&&rows[i].data[0]==4&&rows[i].data[1]==n;return count;}
int main(int argc,char**argv){
 using namespace jr;check(argc==2,"fresh output directory");
 check(RESOURCE_OBJECT_CAPACITY==2048&&RESOURCE_PRELUDE_CAPACITY==768&&RESOURCE_METADATA_LIMIT==1048576,"fixed current capacities");
 check(objectStorageBytes()==470896&&resourcePreludeBytes()==302120&&objectStorageBytes()+resourcePreludeBytes()==773016,"compiled exact storage");
 fresh();fill(2048);
 for(unsigned id:{1024u,1025u,2048u}){check(byId(id)!=nullptr,"upper boundary identity");retireEntry(*byId(id));}
 on=true;epoch=1;flushHistory();
 check(subtype(29)==1&&subtype(33)==4&&subtype(30)==1&&!failures,"complete four-page export");
 save(argv[1],"upper");
 auto saved=objects[2047].words[0];uint64_t excess[16]{999999};check(add(1,excess,true)==nullptr&&objects[2047].words[0]==saved,"2049 rejects without overwrite");
 for(int mode=0;mode<2;mode++){
  fresh();fill(1025);dropPage=mode==0?1:-1;epochPage=mode==1?2:-1;on=true;epoch=1;flushHistory();
  check(mode==0?subtype(33)==3:subtype(30)==0,"failed page or epoch cannot complete");
  save(argv[1],mode==0?"missing-page":"epoch-crossing");dropPage=epochPage=-1;
 }
 fresh();for(unsigned i=0;i<768;i++){auto r=row(19);put(r);}
 check(total==768&&!failures&&entries[767].ready,"prelude768 fits");
 auto old=entries[767].r;auto extra=row(19);put(extra);
 check(total==769&&(failures.load()&(1ull<<25))&&!memcmp(&old,&entries[767].r,sizeof(old)),"prelude769 fails without overwrite");
 fresh();{
  ResourcePreludeScope scope(5);check(scope.acquired,"noise role5");
  auto b=h<VkBuffer>(7101);auto m=h<VkDeviceMemory>(7102);
  resourcePreludeMemory(b,m,64,1,0);void*p=nullptr;resourcePreludeMap({},m,0,64,0,&p);
  for(unsigned i=0;i<64;i++)static_cast<unsigned char*>(p)[i]=i^0xa5;
  auto before=total.load();resourcePreludeUpload(b,m,0,64,p);resourcePreludeUnmap({},m);
  auto&d=entries[before].r.data;check(d[17]==64&&!memcmp(&d[18],p,64),"actual noise64 inline bytes");
  unsigned char hash[32];resourceDigest(p,64,hash);check(!memcmp(hash,&d[12],32),"noise digest matches inline");
 }
 fresh();uint64_t w[16]{111,~0ull};add(13,w,true);w[0]=222;w[1]=0;add(3,w,true);w[0]=333;add(10,w,true);
 for(unsigned i=3;i<694;i++){uint64_t f[16]{10000+i};add(1,f,true);}
 VkDescriptorSetLayout layout=h<VkDescriptorSetLayout>(111);VkDescriptorSet sets[2]{};
 VkDescriptorSetAllocateInfo ai{};ai.descriptorPool=h<VkDescriptorPool>(444);ai.descriptorSetCount=1;ai.pSetLayouts=&layout;
 objectAllocateSets({},&ai,&sets[0]);objectAllocateSets({},&ai,&sets[1]);
 for(unsigned frame=0;frame<87;frame++){
  VkDescriptorImageInfo image{h<VkSampler>(333),h<VkImageView>(222),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};
  VkWriteDescriptorSet wr[3]{};for(unsigned i=0;i<3;i++){wr[i].dstSet=sets[0];wr[i].dstBinding=i;wr[i].descriptorCount=1;wr[i].descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;wr[i].pImageInfo=&image;}
  auto before=calls;objectDescriptors({},3,wr,0,nullptr);for(unsigned i=0;i<2;i++){wr[i].dstSet=sets[1];wr[i].dstBinding=i;}objectDescriptors({},2,wr,0,nullptr);
  check(calls==before+2,"each descriptor call once");
 }
 for(unsigned i=0;i<2;i++){uint64_t f[16]{90000+i};add(12,f,true);}
 for(unsigned i=0;i<646;i++){auto r=row(19);put(r);}
 check(!failures&&accepted[5]==435&&attempts[5]==435&&byId(1133)&&!byId(1134)&&total==646,"full1133objects646prelude435writes fits");
 printf("PASS current SSAO capacity/manifests %u checks; fake Vulkan/model only\n",checks);
}
