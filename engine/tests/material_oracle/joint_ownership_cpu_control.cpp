// Real material provenance helper; fake bounded recorder sink, no Vulkan load/call.
#include "joint_ownership.cpp"
#include <cstdio>
#include <cstdlib>
#include <new>
namespace {
JRRecord output[4096];size_t used=0;uint64_t sequence=0,runEpoch=0;bool running=false;
unsigned checks=0;
void check(bool x,const char* why){++checks;printf("%s %s\n",x?"OK":"FAIL",why);if(!x)std::exit(1);}
void clear(){used=0;}
void reset(){
 running=false;clear();sequence=runEpoch=0;
 for(auto& m:materials){m.~MaterialState();new(&m)MaterialState();}
 identities=0;registryFull=0;preStartReject=0;
}
template<class T>T h(uint64_t x){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(x);else return T(x);}
size_t count(uint64_t kind){size_t n=0;for(size_t i=0;i<used;i++)n+=output[i].kind==kind;return n;}
bool gap(uint64_t reason){return used && output[used-1].kind==JR_GAP && output[used-1].data[0]==60 && output[used-1].data[1]==reason;}
struct Fixture {
 VkWriteDescriptorSet writes[10]{};VkDescriptorBufferInfo buffer{h<VkBuffer>(501),768,368};
 VkDescriptorImageInfo images[9]{};unsigned char bytes[368]{};uint64_t textures[10]{};
 Fixture(){
  for(unsigned i=0;i<368;i++)bytes[i]=uint8_t(i*13+7);
  for(unsigned i=0;i<10;i++){auto& w=writes[i];w.dstSet=h<VkDescriptorSet>(70);w.dstBinding=i;w.descriptorCount=1;
   w.descriptorType=i?VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER:VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
   if(i){images[i-1]={h<VkSampler>(600+i),h<VkImageView>(700+i),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};w.pImageInfo=&images[i-1];textures[i]=800+i;}
   else w.pBufferInfo=&buffer;}
 }
 uint64_t write(){return jr::ownershipWrites(h<VkDevice>(50),10,writes,90,1,bytes,368,textures,1);}
 void allocate(){jr::ownershipAllocation(90,70,80,1,VK_SUCCESS,true);}
};
}
namespace jr {
void objectUse(uint64_t,uint64_t){}
thread_local Context context{};
bool enabled(){return running;}uint64_t observationEpoch(){return runEpoch;}
uint64_t nextId(){return ++sequence;}uint64_t fenceEpoch(uint64_t){return 3;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.job=context.job;r.slot=context.slot;return r;}
uint64_t emit(JRRecord r){if(!running)return 0;if(used>=4096)std::abort();r.eventOrdinal=nextId();output[used++]=r;return r.eventOrdinal;}
void gap(uint64_t why,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=why;r.data[1]=a;r.data[2]=b;emit(r);}
uint64_t snapshotUBO(uint64_t mat,uint64_t slot,const void* p,uint64_t n){
 auto id=nextId();for(uint64_t off=0;off<n;off+=232){auto r=record(JR_UBO_BYTES);r.material=mat;r.slot=slot;
 r.data[0]=id;r.data[1]=off;r.data[2]=std::min<uint64_t>(232,n-off);memcpy(&r.data[3],static_cast<const char*>(p)+off,r.data[2]);emit(r);}return id;
}
}
int main(int argc,char** argv){
 check(argc==2,"raw output argument");reset();Fixture f;
 check(jr::ownershipStorageBytes()<=32768,"finite actual cache storage");printf("MATERIAL_STORAGE_BYTES %llu\n",(unsigned long long)jr::ownershipStorageBytes());
 f.allocate();auto call=f.write();jr::ownershipWriteComplete(call,90,1);
 check(used==0 && call>0,"pre-Start actual allocation/write retained silently");
 running=true;runEpoch=1;jr::ownershipUse(70);
 check(count(JR_DESC_ALLOC)==1 && count(JR_DESC_WRITE)==11 && count(JR_UBO_BYTES)==2,"first effective bind restores complete allocation/tuple/snapshot");
 check(output[0].data[4]>0 && output[0].data[5]==0 && output[0].data[6]==1 && output[0].data[7]>0 && output[0].data[8]>0,"original allocation provenance distinguished from current observation");
 auto creation=output[0].data[4];size_t first=0;while(first<used && output[first].kind!=JR_DESC_WRITE)++first;
 check(output[first].data[11]==501 && output[first].data[12]==768 && output[first].data[13]==368,"pooled UBO offset preserved");
 check(output[first].data[31]==1 && output[first].data[16]==creation && output[first].data[17]==0,"restored tuple original generation/epoch explicit");
 unsigned char decoded[368]{};for(size_t i=0;i<used;i++)if(output[i].kind==JR_UBO_BYTES)memcpy(decoded+output[i].data[1],&output[i].data[3],output[i].data[2]);
 check(!memcmp(decoded,f.bytes,368),"complete exact retained UBO bytes");
 auto n=used;jr::ownershipUse(70);check(used==n,"same generation snapshot emits once per epoch");
 clear();++runEpoch;jr::ownershipUse(70);check(output[0].data[4]==creation && count(JR_DESC_WRITE)==11,"new Start epoch retains immutable creation identity");
 clear();f.bytes[7]^=1;call=f.write();
 check(count(JR_DESC_ALLOC)==0 && count(JR_DESC_WRITE)==10 && !output[2].data[31],"current actual write uses normal argument records");
 jr::ownershipWriteComplete(call,90,1);check(count(JR_DESC_WRITE)==11,"actual completion before restored availability");
 clear();jr::ownershipUse(70);check(used==0,"completed current write is not relabeled as replay");
 clear();jr::ownershipAllocation(90,70,80,1,VK_SUCCESS,false);check(count(JR_DESC_FREE)==1,"actual retirement records generation");
 clear();jr::ownershipUse(70);check(gap(12),"retired allocation rejects");
 clear();f.allocate();call=f.write();jr::ownershipWriteComplete(call,90,1);
 check(count(JR_DESC_ALLOC)==1 && output[0].data[4]!=creation,"same raw handle uses fresh allocation generation");
 // Preserve a normal produced helper trace for the Python allocation regression.
 reset();f.allocate();call=f.write();jr::ownershipWriteComplete(call,90,1);running=true;runEpoch=1;jr::ownershipUse(70);
 FILE* file=fopen(argv[1],"wb");check(file!=nullptr,"raw trace open");check(fwrite(output,sizeof(JRRecord),used,file)==used,"complete helper trace");fclose(file);
 reset();running=true;runEpoch=1;jr::ownershipUse(999);check(used==0,"unrelated descriptor namespace stays unclassified");
 f.allocate();clear();call=f.write();jr::ownershipUse(70);check(gap(12),"unfinished Vulkan write cannot seed a consumer");
 reset();f.allocate();running=true;runEpoch=1;materials[0].busy.test_and_set();jr::ownershipUse(70);check(gap(2),"contention rejected without waiting");materials[0].busy.clear();
 reset();f.allocate();f.writes[3].dstBinding=2;running=true;runEpoch=1;check(f.write()==0 && gap(9),"duplicate binding rejected");f.writes[3].dstBinding=3;
 reset();f.allocate();f.writes[0].descriptorCount=2;running=true;runEpoch=1;check(f.write()==0 && gap(9),"count rejected without second descriptor dereference");f.writes[0].descriptorCount=1;
 reset();f.allocate();f.buffer.range=367;running=true;runEpoch=1;check(f.write()==0 && gap(9),"undersized actual UBO span rejected");f.buffer.range=368;
 reset();f.allocate();f.buffer.offset=~0ull-100;running=true;runEpoch=1;check(f.write()==0 && gap(9),"pooled offset overflow rejected");f.buffer.offset=768;
 reset();f.allocate();jr::ownershipAllocation(90,70,80,1,VK_SUCCESS,true);running=true;runEpoch=1;jr::ownershipUse(70);
 check(gap(13),"pre-Start duplicate allocation failure cannot disappear");
 reset();for(unsigned i=0;i<32;i++)jr::ownershipAllocation(90+i,70+i,80,i%2,VK_SUCCESS,true);
 jr::ownershipAllocation(999,999,80,0,VK_SUCCESS,true);running=true;runEpoch=1;jr::ownershipUse(999);check(gap(13),"pre-Start saturation remains explicit after Start");
 printf("PASS actual material ownership helper %u\n",checks);return 0;
}
