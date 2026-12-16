#include "j7_clock.h"
#include "joint_recorder_internal.h"
#include <atomic>
#include <cmath>
#include <cstring>
namespace {
constexpr uint64_t ENABLED=1ull<<32,FROZEN=1ull<<33;
std::atomic<uint64_t> input{0},intent{0};
uint32_t bits(float f){uint32_t u;memcpy(&u,&f,4);return u;}
JRRecord event(uint64_t sub){auto r=jr::record(JR_EXTERNAL);r.data[0]=72;r.data[1]=1;r.data[2]=sub;return r;}
}
int32_t J7Fixture_ShaderTime(uint64_t float32Bits){
 if(float32Bits>UINT32_MAX)return JR_BAD_SCHEMA;
 uint32_t u=uint32_t(float32Bits);float f;memcpy(&f,&u,4);
 if(!std::isfinite(f) || (u>>31))return JR_BAD_SCHEMA;
 uint64_t expected=0;
 return input.compare_exchange_strong(expected,ENABLED|u,std::memory_order_acq_rel)?JR_OK:JR_BAD_STATE;
}
namespace jr {
void j7ClockSeal(){input.fetch_or(FROZEN,std::memory_order_acq_rel);}
void j7ClockStart(){
 auto v=input.load(std::memory_order_acquire);intent.store(0);
 if(v&ENABLED){
  auto r=event(1);r.data[3]=uint32_t(v);r.data[4]=444;r.data[5]=832;r.data[6]=1;
  intent.store(emit(r),std::memory_order_release);
 }
}
float j7ShaderTime(float elapsed){
 auto v=input.load(std::memory_order_acquire);
 if(!(v&ENABLED))return elapsed;
 uint32_t u=uint32_t(v);float f;memcpy(&f,&u,4);return f;
}
void j7ClockAfterWrite(uint64_t snapshot,uint64_t write,uint64_t buffer,const void* p,uint64_t size){
 auto v=input.load(std::memory_order_acquire);if(!(v&ENABLED) || !enabled())return;
 if(size!=832 || !p || !snapshot || !write || !buffer){gap(73,size,write);return;}
 uint32_t actual;memcpy(&actual,static_cast<const char*>(p)+444,4);
 auto r=event(2);r.data[3]=intent.load(std::memory_order_acquire);
 r.data[4]=write;r.data[5]=snapshot;r.data[6]=buffer;r.data[7]=actual;
 r.data[8]=uint32_t(v);r.data[9]=444;r.data[10]=size;emit(r);
 // Every write remains visible, including the wrong-value observation and gap.
 if(!r.data[3] || actual!=uint32_t(v))gap(74,actual,uint32_t(v));
}
}
