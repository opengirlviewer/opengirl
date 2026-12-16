// Actual joint_inputs.cpp wrapper with bounded fake Vulkan and registry/sink.
// No Vulkan loader, renderer, or GPU. Generic object origins remain a model.
#include "joint_inputs.cpp"
#include <cstdio>
#include <cstdlib>
namespace {
JRRecord rows[1024]{};size_t used=0;uint64_t seq=0,ep=0,handle=1000,gen=200;
bool on=false;unsigned creates=0,destroys=0,checks=0,preludes=0;
VkResult result=VK_SUCCESS;const VkGraphicsPipelineCreateInfo* forwarded=nullptr;
jr::PipelineOverwrite preludeSnapshot{};
void check(bool b,const char* s){++checks;printf("%s %s\n",b?"OK":"FAIL",s);if(!b)std::exit(1);}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
void clear(){used=0;}
}
namespace jr {
thread_local Context context{};
bool enabled(){return on;}uint64_t observationEpoch(){return ep;}uint64_t nextId(){return ++seq;}
uint64_t generation(uint64_t){return 1;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.threadId=GetCurrentThreadId();return r;}
uint64_t emit(JRRecord r){if(used==1024)std::abort();r.eventOrdinal=nextId();rows[used++]=r;return r.eventOrdinal;}
void gap(uint64_t k,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=k;r.data[1]=a;r.data[2]=b;emit(r);}
void objectUse(uint64_t,uint64_t){}
void objectRetire(uint64_t,uint64_t){}
uint64_t objectResolve(uint64_t,uint64_t,uint64_t){return gen;}
void objectRecordDescriptors(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint32_t,const VkCopyDescriptorSet*){}
void resourcePipelineCreated(VkDevice,const VkGraphicsPipelineCreateInfo&,VkPipeline,VkResult){++gen;}
void resourcePreludePipelineState(uint64_t,uint64_t,const uint64_t*,const uint64_t*,const void* p,uint32_t n){
 ++preludes;if(n!=sizeof(preludeSnapshot))std::abort();memcpy(&preludeSnapshot,p,n);
}
void j7ClockAfterWrite(uint64_t,uint64_t,uint64_t,const void*,uint64_t){}
}
extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkCreateGraphicsPipelines(VkDevice,VkPipelineCache,uint32_t n,const VkGraphicsPipelineCreateInfo* p,const VkAllocationCallbacks*,VkPipeline* out){++creates;forwarded=p;for(unsigned i=0;i<n;i++)out[i]=h<VkPipeline>(handle++);return result;}
VKAPI_ATTR void VKAPI_CALL vkDestroyPipeline(VkDevice,VkPipeline,const VkAllocationCallbacks*){++destroys;}
VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint32_t,const VkCopyDescriptorSet*){}
VKAPI_ATTR void VKAPI_CALL vkCmdSetViewport(VkCommandBuffer,uint32_t,uint32_t,const VkViewport*){}
VKAPI_ATTR void VKAPI_CALL vkCmdSetScissor(VkCommandBuffer,uint32_t,uint32_t,const VkRect2D*){}
VKAPI_ATTR void VKAPI_CALL vkCmdPushConstants(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*){}
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t){}
}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"fresh raw output path supplied");
 printf("STORAGE pipeline=%zu input=%zu scene=%zu new=%zu total=%zu\n",sizeof(pipelines),sizeof(inputs),sizeof(sceneSets),128*sizeof(PipelineOverwrite),sizeof(pipelines)+sizeof(inputs)+sizeof(sceneSets));
 check(128*sizeof(PipelineOverwrite)==98304,"exact fixed addition below 128KiB");
 VkPipelineInputAssemblyStateCreateInfo ia{};ia.topology=VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
 VkPipelineColorBlendAttachmentState ca[8]{};ca[0]={1,VK_BLEND_FACTOR_SRC_ALPHA,VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,VK_BLEND_OP_SUBTRACT,VK_BLEND_FACTOR_ONE,VK_BLEND_FACTOR_ZERO,VK_BLEND_OP_MAX,5};
 VkPipelineColorBlendStateCreateInfo cb{};cb.attachmentCount=1;cb.pAttachments=ca;cb.logicOpEnable=1;cb.logicOp=VK_LOGIC_OP_XOR;cb.blendConstants[2]=0.25f;
 VkPipelineDepthStencilStateCreateInfo ds{};ds.depthTestEnable=1;ds.depthWriteEnable=1;ds.depthCompareOp=VK_COMPARE_OP_GREATER;ds.stencilTestEnable=1;
 ds.front={VK_STENCIL_OP_REPLACE,VK_STENCIL_OP_INCREMENT_AND_WRAP,VK_STENCIL_OP_DECREMENT_AND_CLAMP,VK_COMPARE_OP_NOT_EQUAL,0x1234,0x8765,17};
 ds.back={VK_STENCIL_OP_ZERO,VK_STENCIL_OP_INVERT,VK_STENCIL_OP_KEEP,VK_COMPARE_OP_ALWAYS,0xabcd,0xef01,23};
 ds.minDepthBounds=0.125f;ds.maxDepthBounds=0.875f;
 VkSampleMask mask[2]={0x55555555,0xaaaaaaaa};
 VkPipelineMultisampleStateCreateInfo ms{};ms.rasterizationSamples=VK_SAMPLE_COUNT_64_BIT;ms.pSampleMask=mask;ms.alphaToCoverageEnable=1;ms.alphaToOneEnable=1;ms.sampleShadingEnable=1;ms.minSampleShading=0.5f;
 VkPipelineRasterizationStateCreateInfo rs{};rs.lineWidth=1;rs.depthBiasConstantFactor=2.25f;
 VkViewport vp{0,0,768,432,0,1};VkRect2D sc{{0,0},{768,432}};
 VkPipelineViewportStateCreateInfo vs{};vs.viewportCount=vs.scissorCount=1;vs.pViewports=&vp;vs.pScissors=&sc;
 VkPipelineVertexInputStateCreateInfo vi{};
 VkGraphicsPipelineCreateInfo ci{};ci.layout=h<VkPipelineLayout>(77);ci.renderPass=h<VkRenderPass>(88);ci.pVertexInputState=&vi;ci.pViewportState=&vs;
 ci.pInputAssemblyState=&ia;ci.pColorBlendState=&cb;ci.pDepthStencilState=&ds;ci.pMultisampleState=&ms;ci.pRasterizationState=&rs;
 VkPipeline p{};auto make=[&](){return inputCreatePipelines({}, {},1,&ci,nullptr,&p);};
 check(make()==VK_SUCCESS && creates==1 && forwarded==&ci && used==0,"one actual call and pre-Start quiet");
 auto first=preludeSnapshot;auto* v=first.value;
 check(preludes==1 && first.identity[1]==bits(p) && first.identity[2]==201 && first.identity[3]==1,"actual raw generic and local identities separate");
 check(first.identity[4]==0 && first.identity[5]>0 && first.identity[6]>0 && first.identity[7]==1,"pre-Start origin and completeness retained");
 check(v[3]==3 && v[6]==1 && v[7]==VK_LOGIC_OP_XOR && v[8]==1,"assembly and actual logic/count");
 check(v[12]==pipelineFloat(0.25f) && v[64]==1 && v[67]==VK_BLEND_OP_SUBTRACT && v[71]==5,"blend constants operations write components");
 check(v[15]==1 && v[16]==1 && v[17]==VK_COMPARE_OP_GREATER && v[19]==1,"actual depth stencil enables");
 check(v[26]==0x1234 && v[27]==0x8765 && v[28]==17 && v[33]==0xabcd && v[35]==23,"independent stencil masks and reference");
 check(v[37]==64 && v[40]==1 && v[41]==2 && v[42]==mask[0] && v[43]==mask[1],"all sample mask words");
 check(v[44]==1 && v[45]==1 && v[39]==pipelineFloat(0.5f),"alpha and sample shading fields");
 on=true;ep=1;inputPipeline(bits(p));check(used==6,"raster vertex plus four complete operand chunks");
 PipelineOverwrite decoded{};for(unsigned i=0;i<4;i++){auto& r=rows[2+i];check(r.kind==40 && r.data[0]==4 && r.data[1]==32 && r.data[3]==201 && r.data[6]==192*i && r.data[7]==192,"chunk identity offset and span");memcpy(reinterpret_cast<unsigned char*>(&decoded)+r.data[6],&r.data[8],192);}
 check(!memcmp(&decoded,&first,768),"lossless actual wrapper to exported payload");
 FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"complete raw helper export");fclose(f);
 inputPipeline(bits(p));check(used==6,"same epoch no duplicate definition");
 ++ep;inputPipeline(bits(p));check(used==12 && rows[8].data[3]==201,"next epoch retains same creation");
 clear();inputDestroyPipeline({},p,nullptr);check(destroys==1,"one actual destroy");
 clear();inputPipeline(bits(p));check(used==1 && rows[0].data[0]==44,"retired identity cannot be consumed");
 handle=bits(p);make();check(preludeSnapshot.identity[2]==202 && preludeSnapshot.identity[3]==2,"reuse fresh generic and registry generations");
 ms.pSampleMask=nullptr;make();check(preludeSnapshot.value[40]==0 && preludeSnapshot.value[42]==0,"null mask presence not fabricated sample bits");
 ci.pDepthStencilState=nullptr;make();check(!(preludeSnapshot.value[0]&4),"optional depth structure absence recorded");ci.pDepthStencilState=&ds;
 cb.attachmentCount=9;make();check(preludeSnapshot.value[1]&8 && !preludeSnapshot.identity[7],"oversize blend bounded rejected");cb.attachmentCount=1;
 cb.pAttachments=nullptr;make();check(preludeSnapshot.value[1]&8,"missing nonzero attachment array rejected");cb.pAttachments=ca;
 ms.rasterizationSamples=VkSampleCountFlagBits(3);make();check(preludeSnapshot.value[1]&32,"invalid sample count before mask dereference");ms.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT;
 ds.pNext=&cb;make();check(preludeSnapshot.value[1]&16,"depth extension incomplete");ds.pNext=nullptr;
 VkDynamicState dyn[9]{};VkPipelineDynamicStateCreateInfo dy{};dy.dynamicStateCount=9;dy.pDynamicStates=dyn;ci.pDynamicState=&dy;
 make();check(preludeSnapshot.value[1]&512,"oversize dynamic list bounded rejected");ci.pDynamicState=nullptr;
 result=VK_ERROR_OUT_OF_HOST_MEMORY;make();clear();inputPipeline(bits(p));check(used==1 && rows[0].data[0]==43,"failed aggregate pipeline call unavailable");result=VK_SUCCESS;
 pipelines[0].state.store(1);clear();inputPipeline(first.identity[1]);check(!(used>1 && rows[2].data[3]==201),"pending old state not read");
 printf("PASS pipeline actual-helper %u checks; registry and Vulkan modeled\n",checks);
}
