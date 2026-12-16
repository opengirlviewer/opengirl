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
int main(int argc,char** argv){
 using namespace jr;check(argc==5,"fresh raw and actual SPIR-V input arguments");fresh();
 check(digest("",0,"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"),"SHA256 empty independent golden");
 check(digest("abc",3,"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),"SHA256 abc independent golden");
 const char* longText="abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq";
 check(digest(longText,strlen(longText),"248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"),"SHA256 padding-crossing golden");
 check(objectStorageBytes()+resourcePreludeBytes()<=524288,"combined metadata fixed bound");
 printf("STORAGE object=%llu prelude=%llu combined=%llu\n",(unsigned long long)objectStorageBytes(),(unsigned long long)resourcePreludeBytes(),(unsigned long long)(objectStorageBytes()+resourcePreludeBytes()));
 VkSamplerCreateInfo sci{};sci.magFilter=VK_FILTER_LINEAR;sci.minFilter=VK_FILTER_NEAREST;sci.maxLod=4.0f;sci.maxAnisotropy=1;
 VkSampler sampler{};auto before=calls;objectCreateSampler({},&sci,nullptr,&sampler);
 check(calls==before+1 && objectResolve(10,bits(sampler)),"actual sampler create forwards once and retains");
 auto* sp=find(10,bits(sampler));check(sp->words[3]==uint64_t(VK_FILTER_LINEAR) && uint32_t(sp->words[9])==0x40800000,"distinct sampler words preserve filters and LOD");
 VkDescriptorSetLayoutBinding b{};b.binding=2;b.descriptorCount=1;b.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;b.stageFlags=VK_SHADER_STAGE_FRAGMENT_BIT;
 VkDescriptorSetLayoutCreateInfo dci{};dci.bindingCount=1;dci.pBindings=&b;VkDescriptorSetLayout layout{};
 resourceCreateSetLayout({},&dci,nullptr,&layout);auto layoutId=objectResolve(13,bits(layout));
 check(layoutId && byId(layoutId)->words[1]==~0ull,"layout lookup resolves header not latest binding");
 VkDescriptorSetAllocateInfo ai{};ai.descriptorPool=h<VkDescriptorPool>(71);ai.descriptorSetCount=1;ai.pSetLayouts=&layout;VkDescriptorSet set{};objectAllocateSets({},&ai,&set);
 check(find(8,bits(set))->words[4]==layoutId,"actual allocation binds immutable layout generation");
 VkPipelineLayoutCreateInfo pci{};pci.setLayoutCount=1;pci.pSetLayouts=&layout;VkPipelineLayout pl{};resourceCreatePipelineLayout({},&pci,nullptr,&pl);
 check(find(14,bits(pl))->words[4]==layoutId,"pipeline layout binds exact set layout");
 resourceDestroySetLayout({},layout,nullptr);check(!byId(layoutId)->live && objectResolve(13,bits(layout))==0,"layout destruction retires header exactly");
 on=true;epoch=1;objectArchive(objectResolve(14,bits(pl)));bool child=false;
 for(size_t i=0;i<used;i++)child|=rows[i].kind==40 && rows[i].data[1]==10 && rows[i].data[2]==13 && rows[i].data[13]==layoutId;
 check(child && failures==0,"archived layout children survive lawful creator destruction");
 auto oldLayout=layoutId;handle=bits(layout)-1;resourceCreateSetLayout({},&dci,nullptr,&layout);
 check(objectResolve(13,bits(layout))!=oldLayout && find(8,bits(set))->words[4]==oldLayout,"raw layout reuse cannot retarget allocation");
 VkImageCreateInfo ic{};ic.format=VK_FORMAT_R16G16B16A16_SFLOAT;ic.extent={64,64,1};ic.mipLevels=1;ic.arrayLayers=6;ic.samples=VK_SAMPLE_COUNT_1_BIT;ic.imageType=VK_IMAGE_TYPE_2D;
 VkImage image{};objectCreateImage({},&ic,nullptr,&image);VkImageViewCreateInfo vi{};vi.image=image;vi.format=ic.format;vi.viewType=VK_IMAGE_VIEW_TYPE_CUBE;vi.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,6};VkImageView view{};objectCreateView({},&vi,nullptr,&view);
 VkDescriptorImageInfo ii{sampler,view,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};VkWriteDescriptorSet dw{};dw.dstSet=set;dw.dstBinding=2;dw.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;dw.descriptorCount=1;dw.pImageInfo=&ii;
 objectDescriptors({},1,&dw,0,nullptr);auto write1=id(find(5,bits(set),2));before=calls;objectDescriptors({},1,&dw,0,nullptr);
 check(calls==before+1 && id(find(5,bits(set),2))!=write1 && !byId(write1)->live,"equal later descriptor replacement retains new write identity");
 check(find(5,bits(set),2)->words[10]==id(sp),"descriptor records actual sampler generation");
 objectDestroySampler({},sampler,nullptr);objectDescriptorUse(h<VkCommandBuffer>(99),bits(set));
 check((failures.load()&(1ull<<2))!=0,"retired sampled sampler remains unavailable");

 fresh();
 uint32_t code[5]{0x07230203,0x10000,0,1,0};VkShaderModuleCreateInfo sm{};sm.codeSize=sizeof(code);sm.pCode=code;VkShaderModule module{};
 before=calls;resourceCreateShader({},&sm,nullptr,&module);auto shaderGen=objectResolve(11,bits(module));uint64_t shaderWords[16]{};
 check(calls==before+1 && objectRead(shaderGen,shaderWords,11) && shaderWords[15],"actual shader bytes create identity");
 unsigned char expected[32];resourceDigest(code,sizeof(code),expected);check(!memcmp(expected,shaderWords+4,32),"shader module records actual pCode digest");
 VkSubpassDescription sub{};sub.pipelineBindPoint=VK_PIPELINE_BIND_POINT_GRAPHICS;VkRenderPassCreateInfo rpci{};rpci.subpassCount=1;rpci.pSubpasses=&sub;VkRenderPass rp{};objectCreateRenderPass({},&rpci,nullptr,&rp);
 VkPipelineLayoutCreateInfo empty{};VkPipelineLayout emptyLayout{};resourceCreatePipelineLayout({},&empty,nullptr,&emptyLayout);
 VkPipelineShaderStageCreateInfo stage{};stage.stage=VK_SHADER_STAGE_VERTEX_BIT;stage.module=module;stage.pName="main";
 VkPipelineMultisampleStateCreateInfo multi{};multi.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT;
 VkGraphicsPipelineCreateInfo gci{};gci.renderPass=rp;gci.layout=emptyLayout;gci.stageCount=1;gci.pStages=&stage;gci.pMultisampleState=&multi;
 resourcePipelineCreated({},gci,h<VkPipeline>(901),VK_SUCCESS);auto pipelineGen=objectResolve(12,901);
 check(pipelineGen && byId(pipelineGen)->words[7]==shaderGen && byId(pipelineGen)->words[15],"pipeline binds exact shader generation");
 resourceDestroyShader({},module,nullptr);resourceDestroyPipelineLayout({},emptyLayout,nullptr);objectDestroyRenderPass({},rp,nullptr);on=true;epoch=1;objectUse(12,901);
 check(!failures,"lawful shader/layout/renderpass destruction preserves pipeline creation provenance");
 fresh();{ResourcePreludeScope scope;uint64_t raster[32]{},vertex[32]{};
  for(unsigned i=0;i<32;i++){raster[i]=i+100;vertex[i]=i+200;}
  PipelineOverwrite overwrite{};auto initial=resourcePreludeCount();resourcePreludePipelineState(901,7,raster,vertex,&overwrite,sizeof(overwrite));
  check(resourcePreludeCount()==initial+10,"both full pipeline tables retain all chunks");
  for(unsigned table=0;table<2;table++){unsigned char rebuilt[256]{};for(uint64_t i=initial;i<total;i++){auto& d=entries[i].r.data;
   if(d[9]==table){check(d[2]==22 && d[7]==901 && d[8]==7 && d[10]==256 && d[11]+d[12]<=256,"pipeline chunk identity and bounds");memcpy(rebuilt+d[11],&d[13],d[12]);}}
   check(!memcmp(rebuilt,table?vertex:raster,256),"exact complete pipeline parameter bytes");}
 }
 fresh();VkBufferCreateInfo bc{};bc.size=256;VkBuffer buffer{};objectCreateBuffer({},&bc,nullptr,&buffer);
 const auto cmd=h<VkCommandBuffer>(123);VkCommandBufferBeginInfo bi{};bi.flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
 {
  ResourcePreludeScope scope;check(scope.acquired && resourcePreludeActive(),"bounded initialization scope owns actual thread");
  resourcePreludeBegin(cmd,&bi,VK_SUCCESS);resourcePreludeMemoryType(3,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
  resourcePreludeMemory(buffer,h<VkDeviceMemory>(17),256,3,0);void* mapped=nullptr;resourcePreludeMap({},h<VkDeviceMemory>(17),0,256,0,&mapped);
  memset(mapped,7,256);resourcePreludeUpload(buffer,h<VkDeviceMemory>(17),0,256,mapped);resourcePreludeUnmap({},h<VkDeviceMemory>(17));
  resourcePreludeEnd(cmd,VK_SUCCESS);VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;
  resourcePreludeSubmit(h<VkQueue>(81),1,&si,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(81),VK_SUCCESS);
 }
 check(!used && !preludeOwner && total==11,"initialization retained before Start without pretending live stream");
 on=true;epoch=1;objectUse(1,bits(buffer));size_t prelude=0;uint64_t last=0;bool submitted=false,completed=false,hash=false;
 for(size_t i=0;i<used;i++)if(rows[i].kind==40 && rows[i].data[1]==26){
  auto& r=rows[i];++prelude;check(r.data[3]>last && r.data[4] && r.data[5],"initialization ordinal thread clock retained");last=r.data[3];
  submitted|=r.data[2]==5 && r.data[6]==1 && r.data[7]==81 && r.data[9]==VK_SUCCESS && r.data[11]==1;
  completed|=r.data[2]==6 && r.data[7]==81 && r.data[8]==VK_SUCCESS;
  hash|=r.data[2]==8 && r.data[11]==256 && r.data[16]==1;
 }
 check(prelude==11 && submitted && completed && hash,"actual API arguments submission and completion remain separate records");
 FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"fresh raw rows preserved");fclose(f);
 auto beforeUsed=used;resourcePreludeExport();check(used==beforeUsed,"same-epoch immutable export reused");++epoch;resourcePreludeExport();check(used==beforeUsed+11,"new epoch retains original initialization IDs");
 fresh();{
  ResourcePreludeScope a;ResourcePreludeScope b;check(a.acquired && !b.acquired && (failures.load()&(1ull<<27)),"contended or nested scope explicit rejection");
 }
 fresh();{ResourcePreludeScope a;resourcePreludeEnd(cmd,VK_SUCCESS);check(failures.load()&(1ull<<26),"unknown initialization command generation rejected");}
 fresh();{ResourcePreludeScope a;for(unsigned i=0;i<65;i++)resourcePreludeBegin(h<VkCommandBuffer>(i+1),&bi,VK_SUCCESS);check(failures.load()&(1ull<<28),"finite initialization command generations reject 65th");}
 fresh();{ResourcePreludeScope a;for(unsigned i=0;i<RESOURCE_PRELUDE_CAPACITY;i++)resourcePreludeIdle(h<VkQueue>(81),VK_SUCCESS);check(total>RESOURCE_PRELUDE_CAPACITY && (failures.load()&(1ull<<25)),"prelude overflow preserved without growth");}
 fresh();for(unsigned i=0;i<1024;i++)objectCreateBuffer({},&bc,nullptr,&buffer);
 check(accepted[1]==1024 && failures==0,"exact 1024 immutable slots");objectCreateBuffer({},&bc,nullptr,&buffer);
 check(attempts[1]==1025 && accepted[1]==1024 && historyTotal==1 && history[0].words[4]==1024,"1025th typed table exhaustion");

 fresh();
 {
  ResourcePreludeScope scope;
  VkImageCreateInfo ci{};ci.format=VK_FORMAT_R16G16_SFLOAT;ci.extent={8,8,1};ci.mipLevels=ci.arrayLayers=1;ci.samples=VK_SAMPLE_COUNT_1_BIT;ci.imageType=VK_IMAGE_TYPE_2D;ci.usage=VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;
  VkImage target{};objectCreateImage({},&ci,nullptr,&target);
  VkImageViewCreateInfo viewCI{};viewCI.image=target;viewCI.format=ci.format;viewCI.viewType=VK_IMAGE_VIEW_TYPE_2D;viewCI.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};VkImageView targetView{};objectCreateView({},&viewCI,nullptr,&targetView);
  VkAttachmentDescription color{};color.format=ci.format;color.samples=VK_SAMPLE_COUNT_1_BIT;color.loadOp=VK_ATTACHMENT_LOAD_OP_DONT_CARE;color.storeOp=VK_ATTACHMENT_STORE_OP_STORE;color.finalLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
  VkAttachmentReference reference{0,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};VkSubpassDescription pass{};pass.pipelineBindPoint=VK_PIPELINE_BIND_POINT_GRAPHICS;pass.colorAttachmentCount=1;pass.pColorAttachments=&reference;
  VkRenderPassCreateInfo rc{};rc.attachmentCount=1;rc.pAttachments=&color;rc.subpassCount=1;rc.pSubpasses=&pass;VkRenderPass renderPass{};objectCreateRenderPass({},&rc,nullptr,&renderPass);
  VkFramebufferCreateInfo fc{};fc.renderPass=renderPass;fc.attachmentCount=1;fc.pAttachments=&targetView;fc.width=fc.height=8;fc.layers=1;VkFramebuffer frame{};objectCreateFramebuffer({},&fc,nullptr,&frame);
  VkPipelineLayoutCreateInfo lc{};VkPipelineLayout layout{};resourceCreatePipelineLayout({},&lc,nullptr,&layout);
  VkShaderModule modules[2]{};
  for(unsigned i=0;i<2;i++){
   FILE* shader=fopen(argv[3+i],"rb");check(shader!=nullptr,"actual retained SPIR-V file opens");fseek(shader,0,SEEK_END);auto bytes=ftell(shader);rewind(shader);
   check(bytes>0 && bytes<=1048576 && bytes%4==0,"actual SPIR-V byte bounds");std::vector<uint32_t> code(bytes/4);check(fread(code.data(),1,bytes,shader)==size_t(bytes),"full actual SPIR-V read");fclose(shader);
   VkShaderModuleCreateInfo mc{};mc.codeSize=bytes;mc.pCode=code.data();resourceCreateShader({},&mc,nullptr,&modules[i]);
  }
  VkPipelineShaderStageCreateInfo stages[2]{};
  for(unsigned i=0;i<2;i++){stages[i].stage=i?VK_SHADER_STAGE_FRAGMENT_BIT:VK_SHADER_STAGE_VERTEX_BIT;stages[i].module=modules[i];stages[i].pName="main";}
  VkViewport vp{0,0,8,8,0,1};VkRect2D sc{{0,0},{8,8}};VkPipelineViewportStateCreateInfo viewport{};viewport.viewportCount=viewport.scissorCount=1;viewport.pViewports=&vp;viewport.pScissors=&sc;
  VkPipelineRasterizationStateCreateInfo raster{};raster.frontFace=VK_FRONT_FACE_COUNTER_CLOCKWISE;raster.lineWidth=1;
  VkPipelineVertexInputStateCreateInfo vi{};VkPipelineMultisampleStateCreateInfo ms{};ms.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT;
  VkGraphicsPipelineCreateInfo pc{};pc.stageCount=2;pc.pStages=stages;pc.pViewportState=&viewport;pc.pRasterizationState=&raster;pc.pVertexInputState=&vi;pc.pMultisampleState=&ms;pc.layout=layout;pc.renderPass=renderPass;
  VkPipeline pipe{};before=calls;inputCreatePipelines({}, {},1,&pc,nullptr,&pipe);check(calls==before+1,"actual pipeline wrapper forwards once");
  for(auto shader:modules)resourceDestroyShader({},shader,nullptr);
  VkCommandBuffer c=h<VkCommandBuffer>(451);resourcePreludeBegin(c,&bi,VK_SUCCESS);VkRenderPassBeginInfo begin{};begin.renderPass=renderPass;begin.framebuffer=frame;begin.renderArea={{0,0},{8,8}};
  resourcePreludePass(c,&begin,VK_SUBPASS_CONTENTS_INLINE);resourcePreludePipeline(c,VK_PIPELINE_BIND_POINT_GRAPHICS,pipe);resourcePreludeDraw(c,3,1,0,0);resourcePreludeEndPass(c);resourcePreludeEnd(c,VK_SUCCESS);
  VkSubmitInfo submit{};submit.commandBufferCount=1;submit.pCommandBuffers=&c;resourcePreludeSubmit(h<VkQueue>(81),1,&submit,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(81),VK_SUCCESS);
  objectDestroyFramebuffer({},frame,nullptr);inputDestroyPipeline({},pipe,nullptr);resourceDestroyPipelineLayout({},layout,nullptr);objectDestroyRenderPass({},renderPass,nullptr);
 }
 on=true;epoch=1;flushHistory();check(!failures,"actual full initialization helper path has no resource gaps");
 FILE* full=fopen(argv[2],"wb");check(full && fwrite(rows,sizeof(JRRecord),used,full)==used,"full actual-helper producer stream retained");fclose(full);
 printf("PASS resource observation controls %u\n",checks);
}

