// Actual fixed prelude implementation; fake Vulkan/model sink. Historical main is not run.
#define main historical_observer_main
#include "joint_resource_observation_control.cpp"
#undef main
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){}
int main(int argc,char** argv){
 using namespace jr;
 check(argc==2,"fresh raw output");
 check(RESOURCE_PRELUDE_CAPACITY==640 && sizeof(Entry)==392,"exact 640 x 392 entry contract");
 check(resourcePreludeBytes()==251944 && objectStorageBytes()==249712 &&
       objectStorageBytes()+resourcePreludeBytes()==501656,"actual fixed metadata bytes");
 check(resourcePreludeBytes()<=262144 && objectStorageBytes()+resourcePreludeBytes()<=524288,"both existing metadata bounds");
 check(601+3*6==619 && 640-619==21,"retained projection arithmetic only");
 for(unsigned count: {619u,640u}){
  fresh();
  for(unsigned i=0;i<count;i++){auto r=row(19);r.data[7]=i;put(r);}
  check(total==count && !failures && !used,"all requested records retained before Start");
  on=true;epoch=1;resourcePreludeExport();
  check(used==count && !failures,"complete fixed export");
  bool complete=true;
  for(unsigned i=0;i<count;i++)complete &= rows[i].data[3]==i+1 && rows[i].data[7]==i;
  check(complete,"lossless identity and payload sequence");
  resourcePreludeExport();check(used==count,"same epoch no duplication");
  ++epoch;resourcePreludeExport();check(used==count*2,"new epoch complete restoration");
  if(count==640){
   FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),count,f)==count,"actual boundary raw records");fclose(f);
   auto saved=entries[639].r;auto r=row(19);put(r);
   check(total==641 && failures>0 && !memcmp(&saved,&entries[639].r,sizeof(saved)),"641 explicitly rejects without overwrite");
  }
 }
 fresh();auto r=row(19);put(r);entries[0].ready=0;on=true;epoch=1;resourcePreludeExport();
 check(failures>0,"incomplete entry explicitly unavailable");
 printf("PASS prelude640 %u; actual helper, fake Vulkan/model sink; no GPU\n",checks);
}
