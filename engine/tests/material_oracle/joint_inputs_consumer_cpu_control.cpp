// Actual observer helper; retained control supplies only fake Vulkan/model sink.
// The old44-check main is compiled but NOT run. This main exercises only new joins.
#define main retained_helper_main
#include "joint_inputs_cpu_control.cpp"
#undef main
static unsigned descriptorCalls=0; static uint32_t forwardedCount=0; static const VkWriteDescriptorSet* forwardedWrites=nullptr;
extern "C" VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t n,const VkWriteDescriptorSet* w,uint32_t,const VkCopyDescriptorSet*){++descriptorCalls;forwardedCount=n;forwardedWrites=w;}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"output argument");
 printf("STATE_BYTES %zu SCENE_REGISTRY %zu\n",sizeof(pipelines)+sizeof(inputs)+sizeof(sceneSets),sizeof(sceneSets));
 check(sizeof(pipelines)+sizeof(inputs)+sizeof(sceneSets)<=131072,"unchanged metadata cap includes scene registry");
 VkDescriptorBufferInfo buffers[2]={{h<VkBuffer>(501),0,832},{h<VkBuffer>(601),0,12304}};
 VkWriteDescriptorSet w[12]{};for(unsigned i=0;i<12;i++){w[i].dstSet=h<VkDescriptorSet>(700);w[i].dstBinding=i;w[i].descriptorCount=1;w[i].descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;}
 w[0].descriptorType=VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;w[0].pBufferInfo=&buffers[0];
 w[5].descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;w[5].pBufferInfo=&buffers[1];
 inputSceneDescriptors({},12,w);check(descriptorCalls==1 && forwardedCount==12 && forwardedWrites==w && used==0,"actual argument forwarding before Start");
 on=true;ep=1;context.valid=JR_V_SLOT|JR_V_JOB|JR_V_ITERATION;context.slot=0;context.job=101;context.iteration=21;
 auto cmd=h<VkCommandBuffer>(99);auto layout=h<VkPipelineLayout>(77);
 inputSceneBind(cmd,layout,h<VkDescriptorSet>(700));
 check(count(SCENE_DESCRIPTOR)==1 && count(SCENE_DESCRIPTOR_USE)==1,"retained scene descriptor published on actual bind");
 check(rows[0].data[6]==501 && rows[0].data[8]==832 && rows[0].data[12]==601 && rows[0].data[14]==12304,"both actual descriptor buffer identities and extents");
 check(rows[0].data[2]==1 && rows[0].data[19]==0 && rows[1].commandGeneration==11,"creation identity and bind command generation");
 inputSceneBind(cmd,layout,h<VkDescriptorSet>(700));check(count(SCENE_DESCRIPTOR)==1 && count(SCENE_DESCRIPTOR_USE)==2,"definition reuse keeps every actual bind use");
 ++ep;clear();inputSceneBind(cmd,layout,h<VkDescriptorSet>(700));check(rows[0].data[2]==1 && count(SCENE_DESCRIPTOR)==1,"epoch preserves pre-Start descriptor generation");
 clear();inputSceneBind(cmd,layout,h<VkDescriptorSet>(999));check(used==1 && rows[0].data[3]==0,"unknown set explicitly unclassified");
 clear();buffers[0].range=831;inputSceneDescriptors({},12,w);check(gapIs(51),"wrong scene extent rejects");
 clear();inputSceneBind(cmd,layout,h<VkDescriptorSet>(700));check(gapIs(51),"bad reused generation cannot fall back to earlier good generation");
 buffers[0].range=832;clear();inputSceneDescriptors({},12,w);check(rows[0].data[2]==3 && rows[0].data[5]==1,"new complete set generation");
 clear();w[5].descriptorCount=2;inputSceneDescriptors({},12,w);check(gapIs(51),"array count rejected before second buffer read");w[5].descriptorCount=1;
 clear();buffers[1].offset=16;inputSceneDescriptors({},12,w);check(gapIs(51),"nonzero light offset rejected");buffers[1].offset=0;
 clear();w[5].dstSet=h<VkDescriptorSet>(701);inputSceneDescriptors({},12,w);check(gapIs(51),"mixed destination sets rejected");w[5].dstSet=h<VkDescriptorSet>(700);
 clear();inputSceneDescriptors({},11,w);check(gapIs(51),"incomplete source write batch rejected");
 clear();inputSceneDescriptors({},12,w);check(rows[0].data[5]==1,"restored valid descriptor scope");
 // Fresh model trace for offline byte -> descriptor -> bind -> submit checks.
 ++ep;clear();float scene[208]{};float light[3076]{};
 scene[0]=1;scene[16]=1;scene[44]=1; // finite distinct scene, light count0/padding0
 inputAfterWrite(1,501,scene,sizeof(scene));
 auto initial=rows[used-1].data[2];inputAfterWrite(2,601,light,sizeof(light));
 scene[44]=2;scene[59]=3; // actual helper call after modeled late lightSpaceVP patch176..239
 inputAfterWrite(1,501,scene,sizeof(scene));
 auto late=rows[used-1].data[2];check(late!=initial,"late shadow patch creates distinct complete snapshot");
 size_t before=used;context.job=102;context.iteration=22;
 inputAfterWrite(1,501,scene,sizeof(scene));inputAfterWrite(2,601,light,sizeof(light));
 check(used==before+2 && rows[before].data[5]==0 && rows[before].job==102,"equal scene/light writes retain new owner references");
 // Synthetic already-accepted command/submit envelope; not actual Vulkan submission.
 auto begin=record(JR_COMMAND);begin.command=99;begin.commandGeneration=11;begin.valid|=JR_V_COMMAND;begin.data[0]=1;emit(begin);
 auto b=record(JR_BIND);b.command=99;b.commandGeneration=11;b.valid|=JR_V_COMMAND;b.data[0]=VK_PIPELINE_BIND_POINT_GRAPHICS;b.data[1]=77;b.data[2]=0;b.data[3]=1;b.data[4]=700;b.data[6]=0;emit(b);
 inputSceneBind(cmd,layout,h<VkDescriptorSet>(700));
 auto d=record(NONINDEXED_DRAW);d.command=99;d.commandGeneration=11;d.valid|=JR_V_COMMAND;d.data[0]=1;d.data[1]=3;d.data[2]=1;emit(d);
 auto end=begin;end.data[0]=2;emit(end);
 auto q=record(JR_SUBMIT);q.command=99;q.commandGeneration=11;q.submit=801;q.valid|=JR_V_COMMAND|JR_V_SUBMIT;q.data[0]=1;q.data[5]=99;q.data[8]=1;q.data[9]=1;q.data[13]=1;emit(q);q.data[13]=2;q.data[3]=0;emit(q);
 FILE* f=fopen(argv[1],"wb");check(f!=nullptr,"raw model trace opens");check(fwrite(rows,sizeof(JRRecord),used,f)==used,"all actual helper records retained");fclose(f);
 clear();on=false;for(int i=0;i<33;i++)inputSceneDescriptors({},12,w);on=true;clear();inputSceneDescriptors({},12,w);check(gapIs(50),"scene registry saturation remains bounded");
 printf("PASS new input consumer helper controls %u; submission envelope synthetic\n",checks);
 return 0;
}
