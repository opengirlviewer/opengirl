#include "joint_transform.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <windows.h>
namespace {
JRRecord rows[128]{};uint64_t used=0,seq=100000;unsigned checks=0;
void check(bool v,const char* n){++checks;if(!v){fprintf(stderr,"FAIL %s\n",n);std::exit(3);}}
template<class T>T h(uint64_t n){if constexpr(std::is_pointer<T>::value)return reinterpret_cast<T>(n);else return T(n);}
}
namespace jr {
thread_local Context context{};
bool enabled(){return true;}uint64_t observationEpoch(){return 1;}uint64_t generation(uint64_t n){return n==100?1:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;r.valid=context.valid;r.job=context.job;r.slot=context.slot;r.iteration=context.iteration;return r;}
uint64_t emit(JRRecord r){check(used<128,"bounded sink");r.eventOrdinal=++seq;r.producer=0;r.threadId=77;r.clockTicks=seq;rows[used++]=r;return seq;}
void gap(uint64_t k,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=k;r.data[1]=a;r.data[2]=b;emit(r);}
}
int main(int argc,char**argv){
 using namespace jr;check(argc==5,"root mode output old-scope");auto root=strtoull(argv[1],nullptr,10);unsigned mode=unsigned(strtoul(argv[2],nullptr,10));bool old=atoi(argv[4])!=0;
 check(mode<6,"mode bound");check(transformStorageBytes()<=2048,"unchanged storage cap");
 context.valid=JR_V_JOB|JR_V_SLOT|JR_V_ITERATION;context.job=0;context.slot=0;context.iteration=0;
 float data[256]{};float* m=data+9*16;for(unsigned i=0;i<16;i++)m[i]=(i%5==0)?1.f:0.f;
 auto r=record(JR_DRAW_OWNER);r.valid|=JR_V_OWNER|JR_V_MATERIAL;r.material=root==310002?106:105;
 r.data[1]=9;r.data[3]=root;r.data[4]=root==300002?24:0;r.data[5]=6;r.data[24]=root==310002?103:101;r.data[25]=root==310002?104:102;r.data[26]=1;
 memcpy(&r.data[8],m,64);if(mode==5)r.valid&=~JR_V_OWNER;
 transformOwner(r,9001,9002,sizeof(data),true);
 bool selected=mode!=5 && ((root>=300001&&root<=300003)||(!old&&(root==310001||root==310002)));
 if(mode==2){m[12]=1;transformWrite(0,9001,9002,9,m,2);}
 if(mode==3){r.data[3]=399999;transformOwner(r,9001,9002,sizeof(data),true);selected=false;}
 uint64_t source=9001,dest=9002;
 if(mode==1||mode==4){
  context.slot=1;context.job=1;context.iteration=1;source=9003;dest=9004;
  if(mode==4){
   r.slot=1;r.job=1;transformOwner(r,9003,9004,sizeof(data),true);
   auto dead=r;dead.slot=0;dead.job=0;dead.data[3]=399999;transformOwner(dead,9001,9002,sizeof(data),true);selected=false;
  }
  transformCopy(1,0,9001,9003,9004,sizeof(data),data);
 }
 transformUpload(h<VkCommandBuffer>(100),context.slot,source,dest,sizeof(data),data,true);
 unsigned uploads=0,copies=0,writes=0;const JRRecord* upload=nullptr;
 for(unsigned i=0;i<used;i++)if(rows[i].kind==40){if(rows[i].data[1]==3){uploads++;upload=&rows[i];}if(rows[i].data[1]==2)copies++;if(rows[i].data[1]==1)writes++;}
 check(uploads==(selected?1u:0u),"actual collector membership");
 if(selected){check(upload->data[2]>100000&&upload->data[3]>100000,"actual source ordinals");check(!memcmp(&upload->data[11],m,64),"actual final bytes");check(upload->job==context.job&&upload->slot==context.slot,"actual zero/copy job slot");}
 if(mode==1 && selected)check(copies==1,"actual cross-slot copy");
 if(mode==2 && selected)check(writes==1&&upload->data[3]!=upload->data[2],"overwrite supersedes inline write");
 FILE* f=fopen(argv[3],"wb");check(f&&fwrite(rows,sizeof(JRRecord),used,f)==used,"raw stream");fclose(f);
 printf("{\"root\":%llu,\"mode\":%u,\"oldScope\":%s,\"checks\":%u,\"rows\":%llu,\"uploads\":%u,\"storage\":%llu}\n",root,mode,old?"true":"false",checks,used,uploads,(unsigned long long)transformStorageBytes());
}
