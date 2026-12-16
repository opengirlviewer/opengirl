#include "joint_transform.cpp"
#include <cstdio>
#include <cstdlib>
namespace {
JRRecord rows[4096];size_t used=0;uint64_t ep=1,seq=0;bool on=true;unsigned checks=0;
void check(bool b,const char* n){++checks;printf("%s %s\n",b?"OK":"FAIL",n);if(!b)std::exit(1);}
void clear(){used=0;}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
bool gapIs(uint64_t n){return used && rows[used-1].kind==JR_GAP && rows[used-1].data[1]==n;}
}
namespace jr {
thread_local Context context{};
bool enabled(){return on;}uint64_t observationEpoch(){return ep;}uint64_t nextId(){return ++seq;}uint64_t generation(uint64_t cmd){return cmd==99?900:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.job=context.job;r.slot=context.slot;return r;}
uint64_t emit(JRRecord r){if(used==4096)std::abort();r.eventOrdinal=nextId();rows[used++]=r;return r.eventOrdinal;}
void gap(uint64_t k,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=k;r.data[1]=a;r.data[2]=b;emit(r);}
}
int main(int argc,char** argv){
using namespace jr;check(argc==2,"raw path");check(transformStorageBytes()<=2048,"unchanged bounded metadata");
context.valid=JR_V_SLOT|JR_V_JOB;context.slot=0;context.job=0;
float data[16*32]{};uint32_t hashes[32]{};hashes[3]=0x7fc00000u;
auto r=record(JR_DRAW_OWNER);r.valid|=JR_V_MATERIAL|JR_V_OWNER;r.material=90;r.data[1]=3;r.data[3]=310001;
transformOwner(r,501,601,sizeof(data),true);auto owner=rows[0].eventOrdinal;
transformHashUpload(h<VkCommandBuffer>(99),0,701,801,sizeof(hashes),hashes,true);
auto& a=rows[used-1];check(a.kind==40 && a.data[1]==27 && a.data[2]==owner,"actual selected J7 owner");
check(a.job==0 && a.commandGeneration==900 && a.data[10]==0x7fc00000u,"valid zero job and uint32 NaN-shaped hash");
check(a.data[4]==701 && a.data[5]==801 && a.data[6]==128 && a.data[7]==3 && a.data[8]==12 && a.data[9]==1 && a.data[11]==9 && a.data[12]==4,"actual source destination index and binding");
FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"actual owner/upload raw records");fclose(f);
clear();context.slot=1;context.job=1;transformCopy(1,0,501,502,602,sizeof(data),data);auto copied=rows[0].eventOrdinal;
hashes[3]=0xfedcba98;transformHashUpload(h<VkCommandBuffer>(99),1,702,802,sizeof(hashes),hashes,true);
check(rows[used-1].data[3]==copied && rows[used-1].data[10]==0xfedcba98,"cached membership reads actual destination hash bytes");
clear();r.slot=1;r.data[3]=300003;transformOwner(r,502,602,sizeof(data),true);auto replacement=rows[0].eventOrdinal;
transformHashUpload(h<VkCommandBuffer>(99),1,702,802,sizeof(hashes),hashes,true);
check(rows[used-1].data[2]==replacement && replacement!=owner,"selected overwrite replaces owner");
clear();r.data[3]=999;transformOwner(r,502,602,sizeof(data),true);clear();transformHashUpload(h<VkCommandBuffer>(99),1,702,802,sizeof(hashes),hashes,true);check(!used,"unrelated overwrite clears membership");
clear();r.data[3]=310002;transformOwner(r,502,602,sizeof(data),true);clear();
transformHashUpload(h<VkCommandBuffer>(99),1,702,802,12,hashes,true);check(gapIs(14),"short selected range rejected");
clear();transformHashUpload(h<VkCommandBuffer>(99),1,702,802,127,hashes,true);check(gapIs(13),"non-u32 byte count rejected");
clear();transformHashUpload(h<VkCommandBuffer>(99),1,702,802,128,nullptr,true);check(gapIs(13),"null upload rejected");
clear();transformHashUpload(h<VkCommandBuffer>(98),1,702,802,128,hashes,true);check(gapIs(11),"unknown command rejected");
clear();transformHashUpload(h<VkCommandBuffer>(99),1,702,802,128,hashes,false);check(gapIs(13),"false host mode rejected");
clear();transformHashUpload(h<VkCommandBuffer>(99),1,802,802,128,hashes,false);check(used==1 && rows[0].data[9]==0,"host-visible mode explicit");
clear();slots[1].busy.test_and_set();transformHashUpload(h<VkCommandBuffer>(99),1,702,802,128,hashes,true);check(gapIs(2),"contention rejected");slots[1].busy.clear();
clear();++ep;transformHashUpload(h<VkCommandBuffer>(99),1,702,802,128,hashes,true);check(!used,"epoch clears old membership");
printf("PASS actual UUID hash upload helper %u\n",checks);
}
