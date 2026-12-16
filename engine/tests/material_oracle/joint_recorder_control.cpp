#include "joint_recorder_internal.h"
#include <cstdio>
#include <cstdlib>
#include <vector>
#include <thread>
#include <set>
#include <algorithm>
#include <cstddef>
extern "C" int joint_c_abi(void);
static unsigned checks=0;
static void require(bool ok,const char* label){
 ++checks;if(!ok){fprintf(stderr,"FAIL %s\n",label);std::exit(1);}
}
static JRConfig config(){
 JRConfig c{};c.version=1;c.bytes=128;c.recordBytes=384;c.producerCount=32;
 c.capacity=JR_CAPACITY;c.framesInFlight=2;c.jobDepth=2;c.runId=19;return c;
}
static std::vector<JRRecord> read(){
 JRHeader h{};require(JointRecorder_Stop()==JR_OK,"stop");require(JointRecorder_Header(&h,sizeof(h))==JR_OK,"header");
 require(!h.overflow && !h.rejected,"complete streams");
 std::vector<JRRecord> all;
 for(uint64_t p=0;p<32;p++){
  std::vector<JRRecord> rows(size_t(h.stored[p]));uint64_t total=~0ull;
  require(JointRecorder_Read(p,0,rows.data(),rows.size(),&total)==JR_OK && total==rows.size(),"read exact");
  all.insert(all.end(),rows.begin(),rows.end());
  total=~0ull;require(JointRecorder_Read(p,rows.size(),nullptr,0,&total)==JR_OK && total==rows.size(),"end of stream");
 }
 return all;
}
static void normal(){
 auto c=config();auto bad=c;bad.recordBytes=383;
 require(JointRecorder_Start(&bad,sizeof(bad))==JR_BAD_SCHEMA,"bad schema");
 require(JointRecorder_Start(&c,sizeof(c))==JR_OK,"start");
 JRHeader guard;memset(&guard,0xA5,sizeof(guard));auto copy=guard;
 require(JointRecorder_Header(&guard,sizeof(guard))==JR_BUSY && !memcmp(&guard,&copy,sizeof(guard)),"live export untouched");
 JointRecorder_Context(0,0);require((jr::context.valid&JR_V_ITERATION)!=0,"iteration zero valid");
 JointRecorder_ClearContext();require(jr::context.valid==0,"context clear");
 JointRecorder_Context(7,55);JointRecorder_Mutation(1,2,31,77);jr::publish(0,1,0);
 std::thread job([]{jr::enterJob(0,1);require(jr::context.iteration==7 && jr::context.job==0 &&
   (jr::context.valid&JR_V_JOB) && !(jr::context.valid&JR_V_MUTATION),"publication copies iteration clears mutation");});
 job.join();
 JointRecorder_Context(8,0);require(!(jr::context.valid&JR_V_JOB) && !(jr::context.valid&JR_V_MUTATION),"quiet context resets");
 uint8_t bytes[368];for(unsigned i=0;i<368;i++)bytes[i]=uint8_t(i*37+11);
 auto snap=jr::snapshotUBO(99,1,bytes,368);require(snap!=0,"snapshot ID");
 auto g1=jr::beginCommand(1000,1,0);jr::endCommand(1000,0);
 auto gp=jr::beginCommand(2000,0,0);jr::execute(2000,1000,true);
 require(jr::generation(1000)==g1 && gp!=g1,"cached retains generation");
 auto g2=jr::beginCommand(1000,1,0);require(g2!=g1,"recording generation changes");
 std::thread workers[4];
 for(unsigned t=0;t<4;t++)workers[t]=std::thread([t]{
  JointRecorder_Context(100+t,0);
  for(unsigned i=0;i<100;i++){auto r=jr::record(JR_EXTERNAL);r.data[0]=t;r.data[1]=i;
   if(JointRecorder_Emit(&r,sizeof(r))!=JR_OK)std::abort();}
 });
 for(auto& w:workers)w.join();
 auto rows=read();uint8_t actual[368]{};bool seen[368]{};unsigned chunks=0,events=0;std::set<uint64_t> ord;
 for(auto& r:rows){
  require(ord.insert(r.eventOrdinal).second,"unique observation ordinal");
  if(r.kind==JR_EXTERNAL){events++;require(r.data[1]<100 && r.iteration==100+r.data[0],"thread-local payload");}
  if(r.kind==JR_UBO_BYTES){chunks++;require(r.data[0]==snap && r.data[1]+r.data[2]<=368,"snapshot chunk extent");
   for(uint64_t i=0;i<r.data[2];i++){require(!seen[r.data[1]+i],"snapshot no overlap");seen[r.data[1]+i]=true;}
   memcpy(actual+r.data[1],&r.data[3],size_t(r.data[2]));
  }
 }
 require(events==400 && chunks==2 && !memcmp(actual,bytes,368),"full UBO and concurrent payload");
 JRRecord sentinel;memset(&sentinel,0x5A,sizeof(sentinel));auto before=sentinel;uint64_t total=123;
 require(JointRecorder_Read(0,0,&sentinel,0,&total)==JR_CAPACITY_ERROR && total==123 &&
   !memcmp(&before,&sentinel,sizeof(before)),"undersized export cannot write");
 require(JointRecorder_Read(0,UINT64_MAX,&sentinel,1,&total)==JR_BAD_SCHEMA && total==123,"bad range untouched");
 require(joint_c_abi()==0,"independent C ABI extents");
 printf("PASS normal ABI/context/UBO/concurrency/export checks=%u\n",checks);
}
static void overflowControl(){
 auto c=config();require(JointRecorder_Start(&c,sizeof(c))==JR_OK,"overflow start");
 JRRecord r{};r.kind=JR_EXTERNAL;
 for(unsigned i=0;i<JR_CAPACITY;i++)require(JointRecorder_Emit(&r,sizeof(r))==JR_OK,"capacity fill");
 require(JointRecorder_Emit(&r,sizeof(r))==JR_CAPACITY_ERROR,"record capacity+1 rejected");
 require(JointRecorder_Stop()==JR_OK,"overflow stop");JRHeader h{};
 require(JointRecorder_Header(&h,sizeof(h))==JR_OK && h.overflow==1 && h.stored[0]==JR_CAPACITY && h.dropped[0]==1,"overflow header retained");
 JRRecord guard;memset(&guard,0x7B,sizeof(guard));auto copy=guard;uint64_t total=222;
 require(JointRecorder_Read(0,0,&guard,1,&total)==JR_CAPACITY_ERROR && total==222 && !memcmp(&guard,&copy,sizeof(copy)),"overflow export rejection");
 printf("PASS expected capacity-overflow rejection checks=%u\n",checks);
}
static void faultControl(){
 auto c=config();require(JointRecorder_Start(&c,sizeof(c))==JR_OK,"fault start");
 JRFaultScope f{};f.version=1;f.bytes=sizeof(f);f.mode=JR_FAULT_STATIC_DIRTY;f.uuidLo=1;f.uuidHi=2;f.versionOrdinal=31;
 require(JointRecorder_Fault(&f,sizeof(f))==JR_OK,"arm exact fault");
 uint64_t uuid[2]={1,2};uint64_t wrong[2]={3,4};
 JointRecorder_Context(7,0);JointRecorder_Mutation(1,2,31,77);
 require(!jr::dropDirty((const uint8_t*)uuid,false,1),"equal cannot fire");
 require(!jr::dropDirty((const uint8_t*)wrong,true,1),"wrong material cannot fire");
 JointRecorder_Mutation(1,2,30,77);require(!jr::dropDirty((const uint8_t*)uuid,true,1),"wrong version cannot fire");
 JointRecorder_Mutation(1,2,31,77);require(jr::dropDirty((const uint8_t*)uuid,true,1),"selected changed publication suppressed");
 require(!jr::dropDirty((const uint8_t*)uuid,true,1),"fault exactly once");
 JointRecorder_Mutation(0,0,0,0);require(!(jr::context.valid&JR_V_MUTATION),"mutation clear");
 auto rows=read();unsigned fired=0;for(auto& r:rows)if(r.kind==JR_FAULT){fired++;require(r.data[0]==JR_FAULT_STATIC_DIRTY && r.data[4]==1,"named fault record");}
 require(fired==1,"one fault record");
 printf("PASS exact static-dirty CPU fault sensitivity checks=%u\n",checks);
}
static void liveFault(){
 auto c=config();require(JointRecorder_Start(&c,sizeof(c))==JR_OK,"live start");
 require(JointRecorder_LeaseTexture(101)==JR_OK,"lease selection");
 require(!jr::holdTexture(102,501),"unselected lease unchanged");
 require(jr::holdTexture(101,501),"old physical view lease");
 JRFaultScope f{};f.version=1;f.bytes=sizeof(f);f.mode=JR_FAULT_LIVE_A;f.material=99;
 f.binding=6;f.slot=1;f.oldTexture=101;f.newTexture=202;f.oldView=501;
 require(JointRecorder_Fault(&f,sizeof(f))==JR_OK,"live fault arm");
 uint64_t view=502;
 require(!jr::substitute(99,1,6,202,view,true) && view==502,"no retired submission cannot fire");
 jr::noteSubmit(1,41,71,true);jr::fenceWait(1,71,0);
 require(!jr::substitute(99,0,6,202,view,true),"wrong slot cannot fire");
 require(!jr::substitute(99,1,6,202,view,false),"nondeferred cannot fire");
 require(jr::substitute(99,1,6,202,view,true) && view==501,"only final view changes");
 view=502;require(!jr::substitute(99,1,6,202,view,true) && view==502,"live exactly once");
 auto rows=read();unsigned fired=0;for(auto& r:rows)if(r.kind==JR_FAULT){fired++;require(r.data[1]==502 && r.data[2]==501,"before and after views");}
 require(fired==1,"one live fault record");jr::releaseLease();
 printf("PASS exact deferred live-A CPU fault sensitivity checks=%u\n",checks);
}
int main(int argc,char** argv){
 require(argc==2,"mode");
 if(!strcmp(argv[1],"normal"))normal();
 else if(!strcmp(argv[1],"overflow"))overflowControl();
 else if(!strcmp(argv[1],"dirty-fault"))faultControl();
 else if(!strcmp(argv[1],"live-fault"))liveFault();
 else require(false,"known mode");
 return 0;
}
