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
using namespace jr;check(argc==2,"raw path");check(transformStorageBytes()<=2048,"fixed selected transform state");printf("TRANSFORM_STORAGE_BYTES %llu\n",(unsigned long long)transformStorageBytes());
context.valid=JR_V_SLOT|JR_V_JOB;context.slot=0;context.job=74;
float data[16*32];for(unsigned i=0;i<512;i++)data[i]=float(i+1);
auto r=record(JR_DRAW_OWNER);r.valid|=JR_V_MATERIAL|JR_V_OWNER;r.material=90;r.data[1]=3;r.data[3]=300002;memcpy(&r.data[8],data+48,64);
transformOwner(r,501,601,sizeof(data),true);check(used==1 && rows[0].data[2]==2,"actual owner/write link");
auto owner=rows[0].eventOrdinal,write=rows[0].eventOrdinal;
check(rows[0].data[28]==501 && rows[0].data[29]==601 && rows[0].data[1]*64==192 && !memcmp(&rows[0].data[8],data+48,64),"actual staging/destination/range/matrix");
clear();transformUpload(h<VkCommandBuffer>(99),0,501,601,sizeof(data),data,true);
check(used==1 && rows[0].data[2]==owner && rows[0].data[3]==write && rows[0].data[10]==1,"actual upload refers to owner/write with staged mode");
check(!memcmp(&rows[0].data[11],data+48,64) && rows[0].commandGeneration==900,"final mapped bytes and upload command");
data[50]=123.75f;clear();transformWrite(0,501,601,3,data+48,2);check(used==1 && rows[0].data[2]==owner && rows[0].data[7]==2,"late overlapping write identity retained");
auto late=rows[0].eventOrdinal;clear();transformUpload(h<VkCommandBuffer>(99),0,501,601,sizeof(data),data,true);check(rows[0].data[3]==late && !memcmp(&rows[0].data[11],data+48,64),"late bytes are consumed not stale original");
clear();context.slot=1;context.job=75;transformCopy(1,0,501,502,602,sizeof(data),data);check(used==1 && rows[0].data[2]==owner && rows[0].data[3]==late && rows[0].data[4]==0,"cached cross-slot copy preserves causal source");
auto copy=rows[0].eventOrdinal;clear();transformUpload(h<VkCommandBuffer>(99),1,502,602,sizeof(data),data,true);check(rows[0].data[3]==copy && rows[0].job==75 && rows[0].data[5]==602,"copied owner joins new slot destination and job");
FILE* f=fopen(argv[1],"wb");check(f && fwrite(rows,sizeof(JRRecord),used,f)==used,"raw upload stream");fclose(f);
clear();VkMemoryBarrier mb{};mb.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;mb.dstAccessMask=VK_ACCESS_SHADER_READ_BIT;
transformBarrier(h<VkCommandBuffer>(99),VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,mb);
check(rows[0].data[1]==4 && rows[0].data[4]==mb.srcAccessMask && rows[0].data[5]==mb.dstAccessMask,"exact transfer-to-vertex barrier args");
clear();transformUpload(h<VkCommandBuffer>(99),1,999,602,sizeof(data),data,true);check(gapIs(10),"wrong source buffer rejected");
clear();transformUpload(h<VkCommandBuffer>(98),1,502,602,sizeof(data),data,true);check(gapIs(11),"unknown command rejected");
clear();transformCopy(1,1,502,502,602,sizeof(data),data);check(gapIs(6),"same-slot copy rejected");
clear();slots[1].busy.test_and_set();transformUpload(h<VkCommandBuffer>(99),1,502,602,sizeof(data),data,true);check(gapIs(2),"contention rejects without wait");slots[1].busy.clear();
clear();++ep;transformUpload(h<VkCommandBuffer>(99),1,502,602,sizeof(data),data,true);check(!used,"new epoch does not invent old owner");
context.slot=0;clear();for(unsigned i=0;i<17;i++){r.slot=0;r.data[1]=i;transformOwner(r,501,601,sizeof(data),true);}check(gapIs(4),"selected owner cap enforced");
clear();++ep;r.data[1]=3;transformOwner(r,501,501,sizeof(data),false);clear();transformUpload(h<VkCommandBuffer>(99),0,501,501,sizeof(data),data,false);check(used==1 && rows[0].data[10]==0,"explicit host-visible mode no invented transfer");
clear();r.data[3]=0;transformOwner(r,501,501,sizeof(data),false);clear();transformUpload(h<VkCommandBuffer>(99),0,501,501,sizeof(data),data,false);check(!used,"nonselected overwrite invalidates previous selected membership");
printf("PASS actual transform ownership helper %u\n",checks);
}
