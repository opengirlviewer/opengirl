// Actual observer, fake Vulkan only. No driver/renderer/provider execution.
#include "joint_objects.cpp"
#include <cstdio>
#include <cstdlib>
#include <new>
namespace {
JRRecord rows[4096];size_t used=0;uint64_t seq=0,epoch=0,handle=100;bool on=false;unsigned calls=0,checks=0;
void check(bool ok,const char* name){++checks;printf("%s %s\n",ok?"OK":"FAIL",name);if(!ok)std::exit(1);}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
void reset(){used=0;seq=0;epoch=0;on=false;for(auto& p:passes){p.epoch=0;p.active=false;}for(auto& o:objects){o.~Object();new(&o)Object();}failures=0;historyTotal=0;historyEpoch=0;historyBusy=0;for(auto& f:history)f.ready=0;for(auto& a:attempts)a=0;for(auto& a:accepted)a=0;}
bool lastGap(uint64_t n){return used && rows[used-1].kind==JR_GAP && rows[used-1].data[1]==n;}
}
namespace jr {
thread_local Context context{};
bool enabled(){return on;}uint64_t observationEpoch(){return epoch;}uint64_t nextId(){return ++seq;}
uint64_t generation(uint64_t c){return c==99?900:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.slot=context.slot;r.job=context.job;return r;}
uint64_t bufferBytes(uint64_t logical,uint64_t type,const void* p,uint64_t n){
 auto snap=nextId();for(uint64_t off=0;off<n;off+=208){auto r=record(JR_BUFFER_BYTES);r.data[0]=logical;r.data[1]=type;r.data[2]=n;r.data[3]=snap;r.data[4]=off;r.data[5]=std::min<uint64_t>(208,n-off);memcpy(&r.data[6],static_cast<const char*>(p)+off,r.data[5]);emit(r);}return snap;
}
VkResult submit(VkQueue,uint32_t,const VkSubmitInfo*,VkFence,uint64_t route,uint64_t,uint64_t){check(route==4,"aux submission distinct route");return VK_SUCCESS;}
uint64_t emit(JRRecord r){if(!on)return 0;if(used==4096)std::abort();r.eventOrdinal=nextId();r.threadId=GetCurrentThreadId();rows[used++]=r;return r.eventOrdinal;}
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
int main(int argc,char** argv){
using namespace jr;check(argc==2,"output binding");reset();
printf("OBJECT_STORAGE_BYTES %llu\n",(unsigned long long)objectStorageBytes());
check(objectStorageBytes()<=73728,"finite resource registry");
VkBufferCreateInfo bc{};bc.size=4096;bc.usage=VK_BUFFER_USAGE_VERTEX_BUFFER_BIT;VkBuffer buffer{};
auto before=calls;objectCreateBuffer({},&bc,nullptr,&buffer);check(calls==before+1 && !used,"pre-Start create exactly once quiet");
auto first=id(find(1,bits(buffer)));on=true;epoch=1;objectUse(1,bits(buffer));check(used==2 && rows[1].data[3]==first && rows[1].data[8]==4096,"actual buffer generation and extent");
used=0;objectUse(1,bits(buffer));check(!used,"definition reused within epoch");
++epoch;objectUse(1,bits(buffer));check(used==2 && rows[1].data[3]==first,"creation identity retained across epochs");
objectDestroyBuffer({},buffer,nullptr);used=0;objectUse(1,bits(buffer));check(lastGap(2),"retired buffer rejects");
handle=bits(buffer)-1;objectCreateBuffer({},&bc,nullptr,&buffer);check(id(find(1,bits(buffer)))!=first,"raw-handle reuse new generation");
reset();VkImageCreateInfo ic{};ic.format=VK_FORMAT_D32_SFLOAT_S8_UINT;ic.extent={1536,864,1};ic.mipLevels=ic.arrayLayers=1;ic.samples=VK_SAMPLE_COUNT_1_BIT;ic.imageType=VK_IMAGE_TYPE_2D;
VkImage image{};objectCreateImage({},&ic,nullptr,&image);
VkImageViewCreateInfo vc{};vc.image=image;vc.format=ic.format;vc.subresourceRange={VK_IMAGE_ASPECT_DEPTH_BIT,0,1,0,1};VkImageView view{};objectCreateView({},&vc,nullptr,&view);
VkAttachmentDescription attachment{};attachment.format=ic.format;attachment.samples=VK_SAMPLE_COUNT_1_BIT;attachment.loadOp=VK_ATTACHMENT_LOAD_OP_CLEAR;attachment.storeOp=VK_ATTACHMENT_STORE_OP_STORE;attachment.finalLayout=VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
VkAttachmentReference depth{0,VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL};VkSubpassDescription sub{};sub.pipelineBindPoint=VK_PIPELINE_BIND_POINT_GRAPHICS;sub.pDepthStencilAttachment=&depth;
VkRenderPassCreateInfo rc{};rc.attachmentCount=1;rc.pAttachments=&attachment;rc.subpassCount=1;rc.pSubpasses=&sub;VkRenderPass rp{};objectCreateRenderPass({},&rc,nullptr,&rp);
VkFramebufferCreateInfo fc{};fc.renderPass=rp;fc.attachmentCount=1;fc.pAttachments=&view;fc.width=1536;fc.height=864;fc.layers=1;VkFramebuffer fb{};objectCreateFramebuffer({},&fc,nullptr,&fb);
check(!used,"whole pre-Start output lineage quiet");
on=true;epoch=1;context.valid=JR_V_SLOT|JR_V_JOB;context.job=74;
VkRenderPassBeginInfo begin{};begin.renderPass=rp;begin.framebuffer=fb;begin.renderArea={{2,3},{1530,860}};VkClearValue clear{};clear.depthStencil={1.0f,7};begin.clearValueCount=1;begin.pClearValues=&clear;
before=calls;objectBeginPass(h<VkCommandBuffer>(99),&begin,VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);
check(calls==before+1 && rows[used-1].data[1]!=13,"actual begin forwards once; incomplete pair remains unavailable");
objectEndPass(h<VkCommandBuffer>(99));check(calls==before+2 && rows[used-1].data[1]==13,"actual end completes one physical pair");
auto beginRow=rows[used-1];
check(beginRow.data[31]==1 && beginRow.data[26]<beginRow.data[27] && beginRow.data[27]<beginRow.eventOrdinal && beginRow.data[28]<=beginRow.data[29] && beginRow.data[30]>0,"both call identities/time/thread preserved");check(beginRow.commandGeneration==900 && beginRow.data[4]==id(find(4,bits(fb))) && beginRow.data[25]==id(find(6,bits(rp))),"framebuffer and renderpass generations joined");
check(!memcmp(&beginRow.data[5],&begin.renderArea,16) && !memcmp(&beginRow.data[9],&clear,16),"actual area/clear bytes");
check(find(4,bits(fb))->words[6]==id(find(3,bits(view))) && find(3,bits(view))->words[1]==id(find(2,bits(image))),"actual attachment view/image lineage");
check(find(6,bits(rp))->words[13]==(uint64_t(depth.attachment)|(uint64_t(depth.layout)<<32)),"actual depth attachment index/layout");

VkDescriptorSetLayout layout=h<VkDescriptorSetLayout>(77);VkDescriptorSetAllocateInfo ai{};ai.descriptorPool=h<VkDescriptorPool>(88);ai.descriptorSetCount=1;ai.pSetLayouts=&layout;VkDescriptorSet set{};objectAllocateSets({},&ai,&set);
VkDescriptorImageInfo ii{h<VkSampler>(66),view,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};VkWriteDescriptorSet dw{};dw.dstSet=set;dw.dstBinding=2;dw.descriptorCount=1;dw.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;dw.pImageInfo=&ii;
before=calls;objectDescriptors({},1,&dw,0,nullptr);check(calls==before+1,"actual descriptor update forwards once");
auto old=id(find(5,bits(set),2));objectDescriptorUse(h<VkCommandBuffer>(99),bits(set));check(rows[used-1].data[1]==15 && rows[used-1].data[5]==old,"actual descriptor binding joins exact completed write");
objectDescriptors({},1,&dw,0,nullptr);check(id(find(5,bits(set),2))!=old && !byId(old)->live.load(),"equal overwrite still creates new write identity");
VkBuffer counter{};objectCreateBuffer({},&bc,nullptr,&counter);
VkDescriptorBufferInfo counterInfo{counter,64,128};VkWriteDescriptorSet counterWrite{};
counterWrite.dstSet=set;counterWrite.dstBinding=3;counterWrite.descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;counterWrite.descriptorCount=1;counterWrite.pBufferInfo=&counterInfo;
before=calls;objectDescriptors({},1,&counterWrite,0,nullptr);check(calls==before+1 && find(9,bits(set),3),"actual postprocess storage descriptor forwards and records");
objectDescriptorUse(h<VkCommandBuffer>(99),bits(set));auto* counterDef=find(9,bits(set),3);
check(rows[used-1].data[3]==2 && counterDef->words[3]==64 && counterDef->words[4]==128 && counterDef->words[5]==7,"mixed image/storage set exact offset range type");
JRCapture meta{};meta.id=1;meta.width=1536;meta.height=864;meta.depthFormat=130;meta.colorFormat=50;meta.shadowFormat=126;meta.totalBytes=27394048;
for(unsigned i=0;i<16;i++){meta.view[i]=float(i+1);meta.projection[i]=float(i+21);meta.shadowVP[i]=float(i+41);}
objectCapture(h<VkCommandBuffer>(99),meta,bits(image),bits(image),bits(image));
check(rows[used-2].data[1]==16 && rows[used-2].data[12]==130 && rows[used-2].data[24]==27394048,"successful capture metadata exact");
check(rows[used-1].data[3]==rows[used-2].eventOrdinal && !memcmp(&rows[used-1].data[4],meta.view,192),"all192 matrices share actual capture identity");
unsigned char geometry[72];for(unsigned i=0;i<72;i++)geometry[i]=i*3;
objectGeometryWrite(91,1,401,402,0,128,72,geometry,true);
check(rows[used-1].data[1]==19 && rows[used-1].data[9]==rows[used-2].data[3] && !memcmp(&rows[used-2].data[6],geometry,72),"mapped geometry bytes and upload range");
before=calls;objectQueueIdle(h<VkQueue>(75));check(calls==before+1 && rows[used-1].data[1]==23 && rows[used-1].data[2]==75,"actual queue completion observation");
FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"raw control stream");fclose(f);
objectEndPass(h<VkCommandBuffer>(99));check(lastGap(18),"unmatched end explicitly rejects");
objectBeginPass(h<VkCommandBuffer>(99),&begin,VK_SUBPASS_CONTENTS_INLINE);
objectBeginPass(h<VkCommandBuffer>(99),&begin,VK_SUBPASS_CONTENTS_INLINE);check(lastGap(17),"nested begin explicitly rejects");
objectEndPass(h<VkCommandBuffer>(99));
objectBeginPass(h<VkCommandBuffer>(99),&begin,VK_SUBPASS_CONTENTS_INLINE);
++epoch;objectEndPass(h<VkCommandBuffer>(99));check(lastGap(18),"cross-epoch pending pass rejects");
for(auto& p:passes)p.thread=~0ull;
objectBeginPass(h<VkCommandBuffer>(99),&begin,VK_SUBPASS_CONTENTS_INLINE);check(lastGap(16),"finite pass thread categories reject saturation");
for(auto& p:passes){p.thread=0;p.active=false;}
objectDestroyView({},view,nullptr);used=0;objectDescriptorUse(h<VkCommandBuffer>(99),bits(set));bool rejected=false;for(size_t i=0;i<used;i++)rejected|=rows[i].kind==JR_GAP;check(rejected,"stale sampled image view rejected");
used=0;objectUse(1,987654);check(lastGap(5),"missing buffer rejected");

// Parent generations stay attached even when Vulkan reuses raw renderpass values.
reset();VkRenderPass oldRP{},newRP{};objectCreateRenderPass({},&rc,nullptr,&oldRP);
auto oldGen=id(find(6,bits(oldRP)));auto oldAttachment=id(::attachment(oldGen,0));
objectDestroyRenderPass({},oldRP,nullptr);handle=bits(oldRP)-1;
objectCreateRenderPass({},&rc,nullptr,&newRP);
check(bits(oldRP)==bits(newRP) && oldGen!=id(find(6,bits(newRP))),"same raw RP distinct generation");
check(::attachment(id(find(6,bits(newRP))),0)->words[11]!=byId(oldAttachment)->words[11],"attachment keeps exact parent generation");
// Lawful ignored arrays/null destruction must not fabricate a lifecycle misuse.
reset();VkRenderPassCreateInfo emptyRC{};emptyRC.subpassCount=1;emptyRC.pSubpasses=&sub;
VkSubpassDescription emptySub{};emptySub.pipelineBindPoint=VK_PIPELINE_BIND_POINT_GRAPHICS;emptyRC.pSubpasses=&emptySub;
VkRenderPass emptyRP{};objectCreateRenderPass({},&emptyRC,nullptr,&emptyRP);
VkFramebufferCreateInfo emptyFC{};emptyFC.renderPass=emptyRP;emptyFC.width=emptyFC.height=emptyFC.layers=1;VkFramebuffer emptyFB{};
objectCreateFramebuffer({},&emptyFC,nullptr,&emptyFB);check(find(4,bits(emptyFB))!=nullptr,"zero attachments allow null array");
before=calls;objectDestroyView({},VK_NULL_HANDLE,nullptr);check(calls==before+1 && historyTotal==0,"null destruction forwards without gap");
objectDestroyRenderPass({},emptyRP,nullptr);on=true;epoch=1;objectUse(4,bits(emptyFB));
check((failures.load()&(1ull<<2))!=0,"stale framebuffer parent rejected");
// Parent image absence is unsupported observation, with type/operation/detail and raw parent.
reset();vc.image=h<VkImage>(9876);objectCreateView({},&vc,nullptr,&view);
check(historyTotal==1 && history[0].words[2]==3 && history[0].words[3]==1 && history[0].words[4]==2 && history[0].words[5]==9876,"preStart missing image is typed");
on=true;epoch=1;objectUse(3,bits(view));check(rows[0].data[0]==3 && rows[0].data[1]==24 && rows[0].data[4]==1,"history advertised before first consumer");
bool typed=false;for(size_t i=0;i<used;i++)typed|=rows[i].kind==JR_GAP && rows[i].data[0]==63 && rows[i].data[1]==3 && rows[i].data[3]==3 && rows[i].data[4]==3 && rows[i].data[7]==9876;
check(typed,"typed failure exported with original parent");

reset();bc.pNext=reinterpret_cast<void*>(1);objectCreateBuffer({},&bc,nullptr,&buffer);bc.pNext=nullptr;
check(historyTotal==1 && history[0].words[4]==1,"unsupported pNext typed; successful driver call not called API misuse");
reset();objectCreateBuffer({},&bc,nullptr,&buffer);auto* liveBuffer=find(1,bits(buffer));liveBuffer->live=2;
on=true;epoch=1;objectUse(1,bits(buffer));check(lastGap(21),"contended retirement unavailable");
reset();VkImage swapImages[2]{h<VkImage>(991),h<VkImage>(992)};
objectSwapchainImages(771,VK_SUCCESS,2,swapImages,VK_FORMAT_B8G8R8A8_SRGB,{1536,864});
objectRetireSwapchain(771);check(!find(2,991)->live.load() && !find(2,992)->live.load(),"swapchain destroy retires owned image generations");
reset();objectAllocateSets({},&ai,&set);auto allocationId=id(find(8,bits(set)));
objectDestroyPool({},ai.descriptorPool,nullptr);check(!byId(allocationId)->live.load(),"descriptor pool retires allocation");
reset();historyBusy=1;on=true;epoch=1;flushHistory();check(lastGap(21),"concurrent history export rejects without waiting");
historyBusy=0;used=0;flushHistory();check(used==1 && rows[0].data[1]==24,"history export can complete after contention");
reset();historyTotal=1;on=true;epoch=1;flushHistory();check(lastGap(21),"uncommitted history record explicit contention");
reset();for(unsigned i=0;i<160;i++)objectCreateBuffer({},&bc,nullptr,&buffer);
objectCreateBuffer({},&bc,nullptr,&buffer);check(historyTotal==1 && history[0].words[0]==1 && history[0].words[2]==1,"preStart capacity cause preserved");
on=true;epoch=1;used=0;objectCreateBuffer({},&bc,nullptr,&buffer);check(lastGap(1),"registry saturation bounded");
reset();for(unsigned i=0;i<257;i++)objectDestroyBuffer({},h<VkBuffer>(9999),nullptr);
check(historyTotal==257,"bounded history counts overflow");
on=true;epoch=1;flushHistory();bool overflow=false;for(size_t i=0;i<used;i++)overflow|=rows[i].kind==JR_GAP && rows[i].data[1]==20;
check(overflow && used==258,"history overflow is explicit without filtering");
// Unmatched retirement remains a gap; it never names a Vulkan validation failure.
check(history[0].words[2]==1 && history[0].words[3]==2,"unmatched retirement typed as observer boundary");

printf("PASS actual object ownership helper %u\n",checks);
}
