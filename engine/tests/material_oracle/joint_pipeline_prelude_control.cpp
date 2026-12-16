// Existing actual registry/prelude with fake Vulkan; historical main not executed.
#define main historical_observer_main
#include "joint_resource_observation_control.cpp"
#undef main
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"output path");
 uint64_t raster[32]{},vertex[32]{};PipelineOverwrite snapshot{};
 snapshot.value[0]=31;snapshot.value[3]=3;snapshot.value[8]=snapshot.value[9]=1;
 snapshot.value[37]=snapshot.value[41]=1;snapshot.value[71]=15;
 snapshot.identity[0]=1;snapshot.identity[1]=901;snapshot.identity[2]=7;snapshot.identity[3]=1;
 snapshot.identity[5]=GetCurrentThreadId();snapshot.identity[6]=1;snapshot.identity[7]=1;
 {ResourcePreludeScope scope;check(scope.acquired,"actual named pre-Start scope");
  resourcePreludePipelineState(901,7,raster,vertex,&snapshot,sizeof(snapshot));
 }
 check(resourcePreludeCount()==12 && used==0,"two legacy tables and complete new table retained before Start");
 on=true;epoch=1;resourcePreludeExport();check(used==12 && !failures,"all retained prelude entries exported");
 unsigned char bytes[768]{};unsigned parts=0,copied=0;
 for(size_t i=0;i<used;i++){auto& d=rows[i].data;if(d[2]!=22 || d[9]!=2)continue;
  check(d[7]==901 && d[8]==7 && d[10]==768 && d[11]==copied && d[12]==std::min(152u,768-copied),"actual prelude chunk identity and consecutive range");
  memcpy(bytes+copied,&d[13],d[12]);copied+=d[12];++parts;
 }
 check(parts==6 && copied==768 && !memcmp(bytes,&snapshot,768),"complete prelude payload reconstruction");
 auto old=used;resourcePreludeExport();check(used==old,"same epoch no prelude duplicate");
 ++epoch;resourcePreludeExport();check(used==2*old,"next epoch restores complete pre-Start table");
 FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),old,f)==old,"raw original prelude records");fclose(f);
 auto retained=total.load();
 {ResourcePreludeScope scope(2);resourcePreludePipelineState(901,7,raster,vertex,&snapshot,767);}
 check(failures>0 && total==retained+2,"wrong payload extent explicit failure without partial table");
 total=RESOURCE_PRELUDE_CAPACITY;
 {ResourcePreludeScope scope(3);}
 check(total>RESOURCE_PRELUDE_CAPACITY && failures>1,"fixed prelude saturation retained as failure");
 printf("PASS prelude helper %u; fake Vulkan/model lifecycle; no GPU\n",checks);
}
