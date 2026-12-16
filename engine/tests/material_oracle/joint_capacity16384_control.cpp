#include "joint_recorder_internal.h"
#include <cstdio>
#include <cstdlib>
#include <vector>
#include <thread>
#include <cstring>
extern "C" int joint_c_abi(void);
static unsigned checks=0;void ck(bool v,const char* n){++checks;if(!v){fprintf(stderr,"FAIL %s\n",n);exit(1);}}
static JRConfig config(){JRConfig c{};c.version=1;c.bytes=sizeof(c);c.recordBytes=384;c.producerCount=32;c.capacity=16384;c.framesInFlight=c.jobDepth=2;c.runId=166;return c;}
static void save(const char* root,const char* name,const void* bytes,size_t n){char p[1024];snprintf(p,sizeof(p),"%s/%s",root,name);auto*f=fopen(p,"wb");ck(f!=nullptr,"fresh file");ck(fwrite(bytes,1,n,f)==n,"full write");fclose(f);}
int main(int argc,char**argv){ck(argc==3,"mode/output");ck(joint_c_abi()==0,"C ABI");auto c=config();for(uint64_t old:{4096,8192}){auto b=c;b.capacity=old;ck(JointRecorder_Start(&b,sizeof(b))==JR_BAD_SCHEMA,"old variant reject");}ck(JointRecorder_Start(&c,sizeof(c))==JR_OK,"start");
const bool overflow=!strcmp(argv[1],"overflow"),upper=!strcmp(argv[1],"upper");
auto fill=[](){JRRecord r{};r.kind=JR_EXTERNAL;for(unsigned i=0;i<16384;i++){r.data[0]=i;if(JointRecorder_Emit(&r,sizeof(r))!=JR_OK)std::abort();}};
if(upper){for(unsigned p=0;p<32;p++){std::thread t(fill);t.join();}}else fill();
if(overflow){JRRecord r{};r.kind=JR_EXTERNAL;ck(JointRecorder_Emit(&r,sizeof(r))==JR_CAPACITY_ERROR,"first over cap rejects");}
ck(JointRecorder_Stop()==JR_OK,"stop");JRHeader h{};auto guard=h;ck(JointRecorder_Header(&h,639)==JR_CAPACITY_ERROR && !memcmp(&guard,&h,640),"short header untouched");ck(JointRecorder_Header(&h,640)==0,"header");
ck(h.capacity==16384 && h.recordStorageBytes==201326592 && h.captureStorageBytes==268435456 && h.captureSlots==8 && h.captureSlotBytes==33554432,"exact advertised storage");
save(argv[2],"header.bin",&h,640);
JRRecord one{},prior{};memset(&one,0xA7,384);prior=one;uint64_t total=999;
if(overflow){ck(h.stored[0]==16384 && h.dropped[0]==1 && h.overflow==1,"overflow counters preserved");ck(JointRecorder_Read(0,0,&one,1,&total)==JR_CAPACITY_ERROR && total==999 && !memcmp(&one,&prior,384),"overflow blocks export untouched");}
else{
 ck(!h.overflow && !h.rejected,"clean counters");uint64_t sum=0;for(unsigned p=0;p<32;p++)sum+=h.stored[p];ck(sum==(upper?524288:16384),"upper configured count");
 ck(JointRecorder_Read(0,16383,&one,0,&total)==JR_CAPACITY_ERROR && total==999 && !memcmp(&one,&prior,384),"incomplete read untouched");
 ck(JointRecorder_Read(0,16383,&one,1,&total)==0 && total==16384 && one.data[0]==16383,"last record boundary");
 ck(JointRecorder_Read(0,16384,nullptr,0,&total)==0 && total==16384,"EOS");ck(JointRecorder_Read(0,16385,nullptr,0,&total)==JR_BAD_SCHEMA,"past EOS");ck(JointRecorder_Read(0,~0ull,nullptr,0,&total)==JR_BAD_SCHEMA,"huge first no wrap");ck(JointRecorder_Read(32,0,nullptr,0,&total)==JR_BAD_SCHEMA,"producer upper bound");
 std::vector<JRRecord> records(16386);memset(records.data(),0xA7,records.size()*384);prior=records.front();ck(JointRecorder_Read(0,0,records.data()+1,16384,&total)==0 && total==16384,"full stream read");ck(!memcmp(&records.front(),&prior,384) && !memcmp(&records.back(),&prior,384),"read span canaries");for(unsigned i=0;i<16384;i++)ck(records[i+1].data[0]==i,"no loss/order");
 if(!upper){save(argv[2],"records0.bin",records.data()+1,16384*384);save(argv[2],"native-stream-0.bin",records.data()+1,16384*384);save(argv[2],"native-header.bin",&h,640);}
}
printf("PASS %s %u checks; real recorder core/JR_CPU_TEST capture stubs, capacity16384\n",argv[1],checks);
}
