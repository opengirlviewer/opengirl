// CPU helper control: actual joint_inputs.cpp, bounded recorder sink and explicit fake Vulkan.
// No renderer, Vulkan loader, window, or GPU. Internal contention is forced deterministically.
#include "joint_inputs.cpp"
#include <cstdio>
#include <cstdlib>
#include <thread>
namespace {
JRRecord rows[4096]; size_t used=0; uint64_t ep=0,seq=0; bool on=false;
uint64_t stubHandle=1000; unsigned creates=0,destroys=0,viewports=0,scissors=0,pushes=0,draws=0;
unsigned checks=0;
void check(bool x,const char* label){++checks;printf("%s %s\n",x?"OK":"FAIL",label);if(!x)std::exit(1);}
void clear(){used=0;}
size_t count(uint64_t k){size_t n=0;for(size_t i=0;i<used;i++)n+=rows[i].kind==k;return n;}
bool gapIs(uint64_t why){return used && rows[used-1].kind==JR_GAP && rows[used-1].data[0]==why;}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
}
namespace jr {
void objectUse(uint64_t,uint64_t){}
thread_local Context context{};
bool enabled(){return on;}
uint64_t observationEpoch(){return ep;}
uint64_t nextId(){return ++seq;}
uint64_t generation(uint64_t c){return c==99?11:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.iteration=context.iteration;r.job=context.job;r.slot=context.slot;return r;}
uint64_t emit(JRRecord r){if(used==4096)std::abort();r.eventOrdinal=nextId();rows[used++]=r;return r.eventOrdinal;}
void gap(uint64_t k,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=k;r.data[1]=a;r.data[2]=b;emit(r);}
}
extern "C" {
VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint32_t,const VkCopyDescriptorSet*){}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateGraphicsPipelines(VkDevice,VkPipelineCache,uint32_t n,const VkGraphicsPipelineCreateInfo*,const VkAllocationCallbacks*,VkPipeline* out){++creates;for(uint32_t i=0;i<n;i++)out[i]=h<VkPipeline>(stubHandle++);return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkDestroyPipeline(VkDevice,VkPipeline,const VkAllocationCallbacks*){++destroys;}
VKAPI_ATTR void VKAPI_CALL vkCmdSetViewport(VkCommandBuffer,uint32_t,uint32_t,const VkViewport*){++viewports;}
VKAPI_ATTR void VKAPI_CALL vkCmdSetScissor(VkCommandBuffer,uint32_t,uint32_t,const VkRect2D*){++scissors;}
VKAPI_ATTR void VKAPI_CALL vkCmdPushConstants(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*){++pushes;}
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t){++draws;}
}
int main(){
using namespace jr;
printf("STATE_BYTES %zu PIPELINES %zu CACHES %zu\n",sizeof(pipelines)+sizeof(inputs),sizeof(pipelines),sizeof(inputs));
check(sizeof(pipelines)+sizeof(inputs)+sizeof(sceneSets)<=163840,"bounded additional storage");
VkViewport vp{1,2,1536,864,0,1};VkRect2D sc{{3,4},{1536,864}};
VkPipelineRasterizationStateCreateInfo rs{};rs.frontFace=VK_FRONT_FACE_CLOCKWISE;rs.cullMode=VK_CULL_MODE_BACK_BIT;
VkPipelineViewportStateCreateInfo vs{};vs.viewportCount=vs.scissorCount=1;vs.pViewports=&vp;vs.pScissors=&sc;
VkGraphicsPipelineCreateInfo ci{};ci.pRasterizationState=&rs;ci.pViewportState=&vs;ci.layout=h<VkPipelineLayout>(77);ci.renderPass=h<VkRenderPass>(88);
VkVertexInputBindingDescription vb{0,52,VK_VERTEX_INPUT_RATE_VERTEX};
VkVertexInputAttributeDescription va[5]={{0,0,VK_FORMAT_R32G32B32_SFLOAT,0},{1,0,VK_FORMAT_R32G32B32_SFLOAT,12},{2,0,VK_FORMAT_R32G32_SFLOAT,24},{3,0,VK_FORMAT_R32G32B32A32_SFLOAT,32},{4,0,VK_FORMAT_R8G8B8A8_UNORM,48}};
VkPipelineVertexInputStateCreateInfo vi{};vi.vertexBindingDescriptionCount=1;vi.pVertexBindingDescriptions=&vb;vi.vertexAttributeDescriptionCount=5;vi.pVertexAttributeDescriptions=va;ci.pVertexInputState=&vi;
VkPipeline p{};auto make=[&](){return inputCreatePipelines({}, {},1,&ci,nullptr,&p);};
check(make()==VK_SUCCESS && creates==1 && used==0,"pre-Start creation forwards and remains quiet");
on=true;ep=1;context.valid=JR_V_SLOT|JR_V_JOB|JR_V_ITERATION;context.slot=0;context.job=40;context.iteration=20;
inputPipeline(bits(p));check(count(PIPELINE_STATE)==1 && rows[0].data[2]==1,"pre-Start creation identity retained at consumption");
check(rows[0].data[8]==VK_FRONT_FACE_CLOCKWISE && rows[0].data[9]==VK_CULL_MODE_BACK_BIT && !memcmp(&rows[0].data[24],&vp,24) && !memcmp(&rows[0].data[27],&sc,16),"actual raster and static viewport/scissor bytes");
check(rows[1].kind==40 && rows[1].data[1]==5 && rows[1].data[7]==52 && rows[1].data[29]==1,"actual vertex layout joins pipeline generation");
check(rows[1].data[11]==VK_FORMAT_R32G32B32_SFLOAT && rows[1].data[28]==48,"actual vertex formats and final offset");
inputPipeline(bits(p));check(count(PIPELINE_STATE)==1,"one definition per epoch");
++ep;inputPipeline(bits(p));check(count(PIPELINE_STATE)==2 && rows[2].data[2]==1,"new epoch preserves creation generation");
clear();inputPipeline(999);check(gapIs(44),"unknown pipeline rejected");
clear();inputDestroyPipeline({},p,nullptr);check(destroys==1 && gapIs(49),"active destruction explicit gap and unchanged forward call");
clear();inputPipeline(bits(p));check(gapIs(44),"destroyed pipeline rejected");
stubHandle=bits(p);make();clear();inputPipeline(bits(p));check(count(PIPELINE_STATE)==1 && rows[0].data[2]==2,"handle reuse gets fresh immutable creation");
VkDynamicState dyn[]={VK_DYNAMIC_STATE_VIEWPORT,VK_DYNAMIC_STATE_SCISSOR};VkPipelineDynamicStateCreateInfo ds{};ds.dynamicStateCount=2;ds.pDynamicStates=dyn;ci.pDynamicState=&ds;
make();clear();inputPipeline(bits(p));check(count(PIPELINE_STATE)==1 && rows[0].data[14]==3,"dynamic viewport/scissor definition");
dyn[0]=VK_DYNAMIC_STATE_CULL_MODE;make();clear();inputPipeline(bits(p));check(gapIs(43),"dynamic cull rejected");
dyn[0]=VK_DYNAMIC_STATE_FRONT_FACE;make();clear();inputPipeline(bits(p));check(gapIs(43),"dynamic frontFace rejected");
ci.pDynamicState=nullptr;ci.pNext=&ds;make();clear();inputPipeline(bits(p));check(gapIs(43),"unknown creation chain rejected");ci.pNext=nullptr;
vs.viewportCount=2;make();clear();inputPipeline(bits(p));check(gapIs(43),"multiple viewports rejected");vs.viewportCount=1;
unsigned char scene[832],light[12304];for(size_t i=0;i<sizeof(scene);i++)scene[i]=uint8_t(i*17+3);for(size_t i=0;i<sizeof(light);i++)light[i]=uint8_t(i*31+7);
clear();inputAfterWrite(1,501,scene,sizeof(scene));check(count(INPUT_BYTES)==4 && count(INPUT_WRITE)==1,"complete scene chunks plus actual write");
auto snapshot=rows[used-1].data[2];unsigned char decoded[832]{};size_t copied=0;for(size_t i=0;i<used;i++)if(rows[i].kind==INPUT_BYTES){auto&r=rows[i];memcpy(decoded+r.data[4],&r.data[6],size_t(r.data[5]));copied+=size_t(r.data[5]);}
check(copied==832 && !memcmp(decoded,scene,832),"independent byte reconstruction including tail");
clear();context.job=41;context.iteration=21;inputAfterWrite(1,501,scene,sizeof(scene));
check(used==1 && rows[0].kind==INPUT_WRITE && rows[0].data[2]==snapshot && rows[0].data[5]==0,"equal bytes still emit actual write reference");
check(rows[0].job==41 && rows[0].iteration==21 && rows[0].slot==0 && rows[0].eventOrdinal!=0,"equal write preserves new owner identity");
scene[831]^=1;clear();inputAfterWrite(1,501,scene,sizeof(scene));check(count(INPUT_BYTES)==4 && rows[used-1].data[2]!=snapshot,"last byte mutation invalidates cache");
clear();inputAfterWrite(1,502,scene,sizeof(scene));check(count(INPUT_BYTES)==4,"buffer identity invalidates cache");
clear();++ep;inputAfterWrite(1,502,scene,sizeof(scene));check(count(INPUT_BYTES)==4,"new epoch forces complete payload");
clear();context.slot=1;inputAfterWrite(1,502,scene,sizeof(scene));check(count(INPUT_BYTES)==4,"independent slot cache");
clear();inputAfterWrite(2,601,light,sizeof(light));check(count(INPUT_BYTES)==60 && count(INPUT_WRITE)==1 && rows[59].data[5]==32,"full light including last32 bytes");
clear();inputAfterWrite(2,601,light,sizeof(light));check(used==1 && rows[0].data[5]==0,"equal light still records write");
clear();context.valid=0;inputAfterWrite(1,502,scene,sizeof(scene));check(gapIs(40),"missing slot rejected");
context.valid=JR_V_SLOT|JR_V_JOB|JR_V_ITERATION;context.slot=2;clear();inputAfterWrite(1,502,scene,sizeof(scene));check(gapIs(40),"invalid slot rejected");
context.slot=0;clear();inputAfterWrite(3,502,scene,sizeof(scene));check(gapIs(40),"invalid role rejected");
clear();inputAfterWrite(1,0,scene,sizeof(scene));check(gapIs(40),"null resource rejected");
clear();inputAfterWrite(1,502,nullptr,sizeof(scene));check(gapIs(40),"null payload rejected");
clear();inputAfterWrite(1,502,scene,16385);check(gapIs(40),"oversized payload rejected before read");
inputs[0].busy.test_and_set(std::memory_order_acquire);clear();
std::thread contender([&](){context.valid=JR_V_SLOT;context.slot=0;inputAfterWrite(1,502,scene,sizeof(scene));});contender.join();
check(gapIs(41),"real competing OS thread rejects held cache without waiting");inputs[0].busy.clear(std::memory_order_release);
clear();inputAfterWrite(1,502,scene,sizeof(scene));check(count(INPUT_WRITE)==1,"cache usable after contention release");
auto cmd=h<VkCommandBuffer>(99);clear();inputViewport(cmd,0,1,&vp);inputScissor(cmd,0,1,&sc);
check(viewports==1 && scissors==1 && rows[0].commandGeneration==11 && rows[1].commandGeneration==11,"dynamic calls preserve forwarding and command ownership");
check(!memcmp(&rows[0].data[3],&vp,24) && !memcmp(&rows[1].data[3],&sc,16),"actual dynamic bytes exact");
clear();inputViewport(h<VkCommandBuffer>(98),0,1,&vp);check(count(JR_GAP)==1 && !(rows[used-1].valid&JR_V_COMMAND),"unknown command explicitly unavailable");
float push[4]={2.5f,1.0f,7.0f,0.0f};clear();inputPush(cmd,h<VkPipelineLayout>(77),VK_SHADER_STAGE_FRAGMENT_BIT,0,sizeof(push),push);
check(pushes==1 && rows[0].data[4]==16 && !memcmp(&rows[0].data[5],push,16),"actual composite push bytes");
clear();inputDraw(cmd,3,2,4,5);check(draws==1 && rows[0].data[1]==3 && rows[0].data[2]==2 && rows[0].data[3]==4 && rows[0].data[4]==5,"nonindexed draw arguments");
clear();inputViewport(cmd,1,1,&vp);check(gapIs(46),"unsupported viewport extent gap");
clear();inputScissor(cmd,0,0,nullptr);check(gapIs(47),"unsupported scissor extent gap");
clear();inputPush(cmd,h<VkPipelineLayout>(77),0,0,129,scene);check(gapIs(48),"unsupported push extent gap");
VkWriteDescriptorSet sw[12]{};VkDescriptorBufferInfo sb[3]={{h<VkBuffer>(501),0,832},{h<VkBuffer>(601),0,12304},{h<VkBuffer>(701),256,8192}};
for(unsigned j=0;j<12;j++){sw[j].dstBinding=j;sw[j].dstSet=h<VkDescriptorSet>(81);sw[j].descriptorCount=1;sw[j].descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;}
for(unsigned j=0;j<3;j++){auto k=j==0?0:j==1?5:6;sw[k].pBufferInfo=&sb[j];sw[k].descriptorType=j?VK_DESCRIPTOR_TYPE_STORAGE_BUFFER:VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;}
clear();inputSceneDescriptors({},12,sw);check(rows[0].data[0]==2 && rows[0].data[5]==1 && rows[0].data[20]==701 && rows[0].data[21]==256 && rows[0].data[22]==8192,"actual binding6 includes nonzero independent offset and extent");
clear();inputSceneBind(cmd,h<VkPipelineLayout>(77),h<VkDescriptorSet>(81));check(rows[used-1].data[3]==1,"actual set0 use joins new scene schema");
sb[2].range=63;clear();inputSceneDescriptors({},12,sw);check(gapIs(51),"short transform descriptor rejected");sb[2].range=8192;
sw[6].descriptorCount=2;clear();inputSceneDescriptors({},12,sw);check(gapIs(51),"transform descriptor count rejected without extra dereference");
on=false;clear();inputAfterWrite(1,502,scene,sizeof(scene));check(used==0,"stopped input helper quiet");
for(size_t i=0;i<128;i++)make();on=true;clear();inputPipeline(bits(p));check(gapIs(44),"pre-Start registry saturation remains unavailable at consumption");
clear();make();check(gapIs(42),"active registry saturation explicit");
printf("PASS input helper CPU controls %u; no Vulkan loader or GPU\n",checks);
}
