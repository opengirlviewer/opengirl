#include "joint_recorder_internal.h"
#include "j7_clock.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include <thread>
#include <atomic>
#include <cmath>
#include <windows.h>
static unsigned checks=0;
static void ck(bool x,const char* n){++checks;if(!x){fprintf(stderr,"FAIL %s\n",n);exit(1);}}
static uint32_t bits(float f){uint32_t u;memcpy(&u,&f,4);return u;}
static JRConfig cfg(){JRConfig c{};c.version=1;c.bytes=128;c.recordBytes=384;c.producerCount=32;c.capacity=JR_CAPACITY;c.framesInFlight=c.jobDepth=2;c.runId=123;return c;}
static void start(){auto c=cfg();ck(JointRecorder_Start(&c,sizeof(c))==0,"start");}
static void file(const char* root,const char* name,const void* p,size_t n){char s[1024];snprintf(s,sizeof(s),"%s/%s",root,name);FILE*f=fopen(s,"wb");ck(f && fwrite(p,1,n,f)==n,"export");fclose(f);}
static void finish(const char* root){
 ck(JointRecorder_Stop()==0,"stop");JRHeader h{};ck(JointRecorder_Header(&h,sizeof(h))==0,"header");
 ck(h.capacity==16384 && h.recordStorageBytes==201326592 && h.captureStorageBytes==268435456,"advertised capacity");
 ck(!h.overflow && !h.rejected && h.clockFrequency>0,"complete real-clock header");file(root,"header.bin",&h,sizeof(h));file(root,"native-header.bin",&h,sizeof(h));
 for(unsigned i=0;i<32;i++){std::vector<JRRecord> r(h.stored[i]);uint64_t total=0;ck(JointRecorder_Read(i,0,r.data(),r.size(),&total)==0 && total==r.size(),"read");
 char n[64];snprintf(n,sizeof(n),"records%u.bin",i);file(root,n,r.data(),r.size()*384);snprintf(n,sizeof(n),"native-stream-%u.bin",i);file(root,n,r.data(),r.size()*384);}
}
static void scene(float elapsed,uint64_t snapshot,uint64_t buffer,bool wrong){
 unsigned char bytes[832]{};float effective=jr::j7ShaderTime(elapsed);memcpy(bytes+444,&effective,4);
 if(wrong){float other=99;memcpy(bytes+444,&other,4);}
 for(uint64_t off=0;off<832;off+=208){auto r=jr::record(28);r.data[0]=1;r.data[1]=1;r.data[2]=snapshot;r.data[3]=832;r.data[4]=off;r.data[5]=208;memcpy(&r.data[6],bytes+off,208);jr::emit(r);}
 auto r=jr::record(29);r.data[0]=1;r.data[1]=1;r.data[2]=snapshot;r.data[3]=buffer;r.data[4]=832;r.data[5]=1;
 auto id=jr::emit(r);jr::j7ClockAfterWrite(snapshot,id,buffer,bytes,832);
}
int main(int argc,char** argv){
 ck(argc==3,"mode/root");const char* mode=argv[1];
 if(!strcmp(mode,"capacity")){
  auto c=cfg();c.capacity=4096;ck(JointRecorder_Start(&c,sizeof(c))==JR_BAD_SCHEMA,"old config rejected");start();
  JRRecord r{};r.kind=1;for(unsigned i=0;i<16384;i++){r.data[0]=i;ck(JointRecorder_Emit(&r,sizeof(r))==0,"all16384");}
  ck(JointRecorder_Stop()==0,"stop full");JRRecord guard{};memset(&guard,0xA7,sizeof(guard));auto before=guard;uint64_t total=999;
  ck(JointRecorder_Read(0,16383,&guard,0,&total)==JR_CAPACITY_ERROR && total==999 && !memcmp(&guard,&before,384),"short read untouched");
  ck(JointRecorder_Read(0,16384,nullptr,0,&total)==0 && total==16384,"EOS full");
  ck(JointRecorder_Read(0,16385,nullptr,0,&total)==JR_BAD_SCHEMA,"past EOS");finish(argv[2]);
 }else if(!strcmp(mode,"fixed") || !strcmp(mode,"wrong")){
  for(uint64_t u:{0x100000000ull,0x7fc00000ull,0x7f800000ull,0xbf800000ull,0x80000000ull})ck(J7Fixture_ShaderTime(u)==JR_BAD_SCHEMA,"invalid constant");
  ck(J7Fixture_ShaderTime(0x41480000)==0,"configure12.5");ck(J7Fixture_ShaderTime(0)==JR_BAD_STATE,"one-shot");
  ck(bits(jr::j7ShaderTime(900))==0x41480000,"prestart fixed");start();ck(J7Fixture_ShaderTime(0)==JR_BAD_STATE,"active immutable");
  JointRecorder_Context(0,0);jr::publish(0,0,1);jr::enterJob(0,0);
  scene(1,100,200,false);scene(20,101,200,!strcmp(mode,"wrong"));
  if(!strcmp(mode,"wrong")){ck(JointRecorder_Stop()==0,"wrong stop");JRHeader h{};ck(JointRecorder_Header(&h,sizeof(h))==0,"wrong header");uint64_t total=0;std::vector<JRRecord> r(h.stored[0]);ck(JointRecorder_Read(0,0,r.data(),r.size(),&total)==0,"wrong read");bool gap=false;for(auto x:r)if(x.kind==JR_GAP && x.data[0]==74)gap=true;ck(gap,"wrong actual uptake explicit");}
  finish(argv[2]);
 }else if(!strcmp(mode,"default")){
  for(uint32_t u:{0u,0x3f800000u,0x7fc12345u,0xbf800000u}){float f;memcpy(&f,&u,4);ck(bits(jr::j7ShaderTime(f))==u,"default bits untouched");}
  start();ck(J7Fixture_ShaderTime(0)==JR_BAD_STATE,"late optin rejected");
  ck(jr::j7ShaderTime(17.25f)==17.25f,"default after start");finish(argv[2]);
 }else if(!strcmp(mode,"race")){
  std::atomic<bool> go{false};int ret=9;std::thread t([&]{while(!go.load()){}ret=J7Fixture_ShaderTime(0x41480000);});
  go=true;start();t.join();ck(ret==0 || ret==JR_BAD_STATE,"linearized config");ck(jr::j7ShaderTime(99)==(ret==0?12.5f:99.f),"no torn/racing config");finish(argv[2]);
 }else ck(false,"unknown mode");
 printf("PASS %s checks=%u capacity=%u bytes=%llu\n",mode,checks,JR_CAPACITY,(unsigned long long)JR_RECORD_STORAGE_BYTES);
}
