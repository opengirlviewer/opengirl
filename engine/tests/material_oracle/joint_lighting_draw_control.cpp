// Actual joint_inputs.cpp wrapper with bounded fake Vulkan and registry/sink.
// No Vulkan loader, renderer, or GPU. Generic object origins remain a model.
#include "joint_inputs.cpp"
#include <cstdio>
#include <cstdlib>
namespace {
JRRecord rows[1024]{};size_t used=0;uint64_t seq=0,ep=0,handle=1000,gen=200;
uint64_t commandGen=1;unsigned draws=0;uint64_t drawArgs[5]{};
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
uint64_t generation(uint64_t){return commandGen;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.threadId=GetCurrentThreadId();r.pass=context.pass;r.job=context.job;r.iteration=context.iteration;return r;}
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
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer c,uint32_t a,uint32_t b,uint32_t d,uint32_t e){++draws;drawArgs[0]=jr::bits(c);drawArgs[1]=a;drawArgs[2]=b;drawArgs[3]=d;drawArgs[4]=e;}
}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"raw output path");auto cmd=h<VkCommandBuffer>(1234);
 context.pass=4;context.job=0;context.iteration=74;on=true;
 inputDraw(cmd,3,1,0,0);
 check(draws==1 && drawArgs[0]==1234 && drawArgs[1]==3 && drawArgs[2]==1 && !drawArgs[3] && !drawArgs[4],"one exact lighting Vulkan call");
 check(used==1 && rows[0].kind==34 && rows[0].pass==4 && rows[0].job==0 && rows[0].iteration==74,"pass4 and valid zero job recorded");
 check(rows[0].command==1234 && rows[0].commandGeneration==1 && (rows[0].valid&JR_V_COMMAND),"actual command generation");
 check(rows[0].data[1]==3 && rows[0].data[2]==1 && !rows[0].data[3] && !rows[0].data[4],"recorded exact draw arguments");
 FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"actual raw record");fclose(f);
 clear();inputDraw(cmd,7,2,4,9);check(draws==2 && drawArgs[1]==7 && drawArgs[2]==2 && drawArgs[3]==4 && drawArgs[4]==9 && rows[0].data[3]==4 && rows[0].data[4]==9,"nondefault arguments preserved");
 on=false;clear();inputDraw(cmd,3,1,0,0);check(draws==3 && !used,"disabled still one Vulkan call no event");
 on=true;commandGen=0;clear();inputDraw(cmd,3,1,0,0);
 check(draws==4 && used==2 && rows[0].kind==JR_GAP && rows[1].kind==34 && !(rows[1].valid&JR_V_COMMAND),"unknown generation explicit gap not accepted");
 printf("PASS lighting draw %u; actual inputDraw fake Vulkan/model context; no GPU\n",checks);
}
