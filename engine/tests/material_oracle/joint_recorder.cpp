#define JR_BUILD
#include "joint_recorder_internal.h"
#include "j7_clock.h"
#include <windows.h>
#include <algorithm>
namespace {
struct Stream { std::atomic<uint64_t> count{0}, dropped{0}; JRRecord records[JR_CAPACITY]; };
Stream streams[JR_PRODUCERS];
std::atomic<uint64_t> state{0}, active{0}, epoch{0}, producers{0}, sequence{0};
std::atomic<uint64_t> overflow{0}, rejected{0};
JRConfig config{};
uint64_t frequency=0;
thread_local uint64_t localEpoch=~0ull, localProducer=JR_PRODUCERS;
struct Mapping { std::atomic<uint64_t> key{0}, generation{0}, shadow{0}; };
Mapping commands[4096];
struct Slot { std::atomic<uint64_t> epoch{0}, submit{0}, fence{0}; };
Slot slots[4];
struct Job { std::atomic<uint64_t> id{~0ull}; jr::Context context; };
Job jobs[64]; // One publisher; a slot is reused only after original engine handoff.
struct Selection { uint64_t material=0, owner=0; };
Selection selections[8];
JRFaultScope scope{};
std::atomic<uint64_t> fired{0}, lease{0}, oldView{0}, leaseTarget{0}, scopeReady{0};

Mapping* mapping(uint64_t key,bool create) {
 if(!key)return nullptr;
 for(uint64_t n=0;n<4096;n++) {
  auto& m=commands[((key>>3)+n)&4095]; auto k=m.key.load(std::memory_order_acquire);
  if(k==key)return &m;
  if(k==0 && create && m.key.compare_exchange_strong(k,key))return &m;
  if(k==0 && !create)return nullptr;
 }
 overflow.store(1); return nullptr;
}
struct Admission {
 bool ok=false;
 Admission() {
  if(state.load(std::memory_order_acquire)!=1)return;
  active.fetch_add(1,std::memory_order_acq_rel);
  ok=state.load(std::memory_order_acquire)==1;
  if(!ok)active.fetch_sub(1,std::memory_order_release);
 }
 ~Admission(){if(ok)active.fetch_sub(1,std::memory_order_release);}
};
}
namespace jr {
thread_local Context context{};
bool enabled(){return state.load(std::memory_order_acquire)==1;}
uint64_t observationEpoch(){return epoch.load(std::memory_order_acquire);}
bool prefixValid(const Prefix& p){
 return p.admitted && state.load(std::memory_order_acquire)==1 &&
 p.epoch==epoch.load(std::memory_order_acquire) && !overflow.load() && !rejected.load();
}
void prefixRelease(Prefix& p){if(p.admitted){p.admitted=false;active.fetch_sub(1,std::memory_order_release);}}
bool prefixRead(Prefix& p){
 if(state.load(std::memory_order_acquire)!=1)return false;
 active.fetch_add(1,std::memory_order_acq_rel);p.admitted=true;
 p.epoch=epoch.load(std::memory_order_acquire);
 if(!prefixValid(p)){prefixRelease(p);return false;}
 for(uint64_t i=0;i<JR_PRODUCERS;i++){
  p.counts[i]=streams[i].count.load(std::memory_order_acquire);
  if(p.counts[i]>JR_CAPACITY || streams[i].dropped.load()){prefixRelease(p);return false;}
 }
 if(!prefixValid(p)){prefixRelease(p);return false;}return true;
}
const JRRecord* prefixAt(const Prefix& p,uint64_t producer,uint64_t index){
 if(!p.admitted || producer>=JR_PRODUCERS || index>=p.counts[producer])return nullptr;
 return &streams[producer].records[index];
}
uint64_t nextId(){return sequence.fetch_add(1,std::memory_order_relaxed)+1;}
JRRecord record(uint64_t kind) {
 JRRecord r{};r.kind=kind;r.valid=context.valid;r.iteration=context.iteration;
 r.externalOrdinal=context.externalOrdinal;r.job=context.job;r.slot=context.slot;r.pass=context.pass;
 if(r.valid&JR_V_SLOT)r.fenceEpoch=fenceEpoch(r.slot);
 return r;
}
uint64_t emit(JRRecord r) {
 Admission a;if(!a.ok)return 0;
 auto e=epoch.load(std::memory_order_relaxed);
 if(localEpoch!=e){localEpoch=e;localProducer=producers.fetch_add(1);}
 if(localProducer>=JR_PRODUCERS){overflow.store(1);rejected.fetch_add(1);return 0;}
 auto& s=streams[localProducer];auto i=s.count.load(std::memory_order_relaxed);
 if(i==JR_CAPACITY){s.dropped.fetch_add(1);overflow.store(1);return 0;}
 r.eventOrdinal=nextId();r.producer=localProducer;r.threadId=GetCurrentThreadId();
 LARGE_INTEGER t;QueryPerformanceCounter(&t);r.clockTicks=t.QuadPart;
 s.records[i]=r;s.count.store(i+1,std::memory_order_release);return r.eventOrdinal;
}
void gap(uint64_t reason,uint64_t a,uint64_t b){auto r=record(JR_GAP);r.data[0]=reason;r.data[1]=a;r.data[2]=b;emit(r);}
bool selected(uint64_t material){for(auto& s:selections)if(s.material && s.material==material)return true;return false;}
uint64_t owner(uint64_t material){for(auto& s:selections)if(s.material==material)return s.owner;return 0;}
uint64_t generation(uint64_t cmd){auto m=mapping(cmd,false);return m?m->generation.load(std::memory_order_acquire):0;}
uint64_t beginCommand(uint64_t cmd,uint64_t level,int32_t result){
 auto m=mapping(cmd,true);auto gen=nextId();
 if(m){m->generation.store(result==0?gen:0,std::memory_order_release);m->shadow.store(0);}
 auto r=record(JR_COMMAND);r.command=cmd;r.commandGeneration=gen;r.valid|=JR_V_COMMAND;
 r.data[0]=1;r.data[1]=uint64_t(int64_t(result));r.data[2]=level;emit(r);return gen;
}
void endCommand(uint64_t cmd,int32_t result){
 auto r=record(JR_COMMAND);r.command=cmd;r.commandGeneration=generation(cmd);
 if(r.commandGeneration)r.valid|=JR_V_COMMAND;else gap(1,cmd);
 r.data[0]=2;r.data[1]=uint64_t(int64_t(result));emit(r);
}
void execute(uint64_t primary,uint64_t secondary,bool cached,uint64_t pass){
 auto r=record(JR_EXECUTE);r.command=primary;r.commandGeneration=generation(primary);
 r.data[0]=secondary;r.data[1]=generation(secondary);r.data[2]=cached;r.pass=pass?pass:r.pass;
 if(r.commandGeneration && r.data[1])r.valid|=JR_V_COMMAND;else gap(2,primary,secondary);
 emit(r);
 auto shadow=commandShadowWriter(secondary);if(shadow)setOutputWriter(primary,shadow);
}
void publish(uint64_t job,uint64_t slot,uint64_t token){
 auto c=context;c.job=job;c.slot=slot;c.valid|=JR_V_JOB|JR_V_SLOT;
 c.valid&=~JR_V_MUTATION;c.uuidLo=0;c.uuidHi=0;c.version=0;c.mutationOrdinal=0;
 auto& j=jobs[job%64];j.context=c;j.id.store(job,std::memory_order_release);
 auto r=record(JR_JOB);r.job=job;r.slot=slot;r.valid|=JR_V_JOB|JR_V_SLOT;
 r.data[0]=token;r.data[1]=1;emit(r);admitCapture(job,c);
}
void enterJob(uint64_t job,uint64_t slot){
 auto& j=jobs[job%64];
 if(j.id.load(std::memory_order_acquire)==job)context=j.context;
 else {context={};context.job=job;context.slot=slot;context.valid=JR_V_JOB|JR_V_SLOT;gap(3,job);}
}
void enterSlot(uint64_t slot){context.slot=slot;context.valid|=JR_V_SLOT;context.valid&=~JR_V_JOB;context.job=0;}
uint64_t fenceEpoch(uint64_t slot){return slot<4?slots[slot].epoch.load():0;}
uint64_t priorSubmit(uint64_t slot){return slot<4?slots[slot].submit.load():0;}
void fenceWait(uint64_t slot,uint64_t fence,int32_t result){
 if(slot>=4){gap(4,slot);return;}
 auto& s=slots[slot];auto prior=s.submit.load();auto priorFence=s.fence.load();
 if(priorFence && priorFence!=fence){gap(5,fence,priorFence);prior=0;}
 if(result==0)s.epoch.fetch_add(1);
 auto r=record(JR_SLOT_WAIT);r.slot=slot;r.valid|=JR_V_SLOT;r.fenceEpoch=s.epoch.load();
 r.data[0]=fence;r.data[1]=uint64_t(int64_t(result));r.data[2]=prior;
 r.data[3]=0;r.data[4]=priorFence==0; // initial ownership unknown; never fabricate signaled provenance
  emit(r);
 if(result==0 && prior)completeCaptures(slot,fence,prior);
}
void noteSubmit(uint64_t slot,uint64_t submit,uint64_t fence,bool success){
 if(slot>=4){gap(4,slot);return;}
 if(success){slots[slot].fence.store(fence);slots[slot].submit.store(submit);}
}
bool dropDirty(const uint8_t uuid[16],bool changed,uint64_t action){
 uint64_t u[2];memcpy(u,uuid,16);
 bool joined=context.uuidLo==u[0] && context.uuidHi==u[1] && (context.valid&JR_V_MUTATION);
 bool target=scopeReady.load(std::memory_order_acquire)==2 && scope.mode==JR_FAULT_STATIC_DIRTY && changed && joined
  && u[0]==scope.uuidLo && u[1]==scope.uuidHi && context.version==scope.versionOrdinal;
 uint64_t expected=0;bool drop=target && fired.compare_exchange_strong(expected,1);
 auto r=record(JR_STATIC_DIRTY);r.data[0]=u[0];r.data[1]=u[1];r.data[2]=changed;
 r.data[3]=changed;r.data[4]=drop;r.data[5]=context.version;r.data[6]=context.mutationOrdinal;
 r.data[7]=action;r.data[8]=joined;r.valid|=JR_V_UUID;emit(r);
 if(drop){auto f=record(JR_FAULT);f.data[0]=JR_FAULT_STATIC_DIRTY;f.data[4]=1;f.data[6]=context.version;f.data[7]=context.mutationOrdinal;emit(f);}
 return drop;
}
bool holdTexture(uint64_t handle,uint64_t view){
 if(!leaseTarget.load(std::memory_order_acquire) || handle!=leaseTarget.load())return false;
 uint64_t expected=0;if(!lease.compare_exchange_strong(expected,1)){gap(6,handle);return false;}
 oldView.store(view);return true;
}
void textureRetired(uint64_t handle,uint64_t view){
 auto r=record(JR_TEXTURE);r.data[0]=2;r.data[1]=handle;r.data[2]=view;r.data[6]=lease.load();emit(r);
}
bool leaseLive(){return lease.load()==1;}
void releaseLease(){lease.store(0);}
JRFaultScope faultScope(){return scopeReady.load(std::memory_order_acquire)==2?scope:JRFaultScope{};}
bool substitute(uint64_t material,uint64_t slot,uint64_t binding,uint64_t logicalTexture,uint64_t& view,bool deferred){
 if(scopeReady.load(std::memory_order_acquire)!=2 || scope.mode!=JR_FAULT_LIVE_A || !deferred || material!=scope.material || slot!=scope.slot ||
 binding!=scope.binding || logicalTexture!=scope.newTexture || scope.oldTexture!=leaseTarget.load() || !leaseLive() || !fenceEpoch(slot) || !priorSubmit(slot))return false;
 auto a=oldView.load();
 if(!a || a==view || (scope.oldView && a!=scope.oldView)){gap(7,view,a);return false;}
 uint64_t expected=0;if(!fired.compare_exchange_strong(expected,1))return false;
 auto r=record(JR_FAULT);r.material=material;r.slot=slot;r.valid|=JR_V_MATERIAL|JR_V_SLOT;
 r.data[0]=JR_FAULT_LIVE_A;r.data[1]=view;r.data[2]=a;r.data[3]=binding;r.data[4]=1;r.data[5]=1;
 emit(r);view=a;return true;
}
void pending(uint64_t material,uint64_t set,uint64_t slot,uint64_t reason){
 auto r=record(JR_PENDING);r.material=material;r.slot=slot;
 r.valid|=JR_V_MATERIAL|JR_V_SLOT;r.data[0]=set;r.data[1]=reason;emit(r);
}
void descriptorLifetime(uint64_t material,uint64_t set,uint64_t pool,uint64_t slot,int32_t result,bool allocate){
 auto r=record(allocate?JR_DESC_ALLOC:JR_DESC_FREE);r.material=material;r.slot=slot;r.valid|=JR_V_MATERIAL|JR_V_SLOT;
 r.data[0]=set;r.data[1]=pool;r.data[3]=uint64_t(int64_t(result));emit(r);
}
uint64_t snapshotUBO(uint64_t material,uint64_t slot,const void* bytes,uint64_t count){
 if(!bytes){gap(8,material);return 0;}auto id=nextId();
 for(uint64_t at=0;at<count;at+=232){
  auto r=record(JR_UBO_BYTES);r.material=material;r.slot=slot;r.valid|=JR_V_MATERIAL|JR_V_SLOT;
  r.data[0]=id;r.data[1]=at;r.data[2]=std::min(uint64_t(232),count-at);
  memcpy(&r.data[3],static_cast<const char*>(bytes)+at,size_t(r.data[2]));emit(r);
 }return id;
}
uint64_t bufferBytes(uint64_t handle,uint64_t type,const void* bytes,uint64_t count){
 // Own source upload, bounded independently of the stream's fixed capacity.
 if(!bytes || !handle || !count || count>16384){gap(30,handle,count);return 0;}
 auto id=nextId();
 for(uint64_t at=0;at<count;at+=208){
  auto r=record(JR_BUFFER_BYTES);r.data[0]=handle;r.data[1]=type;r.data[2]=count;
  r.data[3]=id;r.data[4]=at;r.data[5]=std::min(uint64_t(208),count-at);
  memcpy(&r.data[6],static_cast<const char*>(bytes)+at,size_t(r.data[5]));emit(r);
 }
 return id;
}
void setOutputWriter(uint64_t cmd,uint64_t shadow){
 if(auto m=mapping(cmd,true))m->shadow.store(shadow);
 auto r=record(JR_OUTPUT_WRITER);r.command=cmd;r.commandGeneration=generation(cmd);r.data[0]=shadow;emit(r);
}
uint64_t commandShadowWriter(uint64_t cmd){auto m=mapping(cmd,false);return m?m->shadow.load():0;}
}
extern "C" {
int32_t JointRecorder_Start(const JRConfig* c,uint64_t bytes){
 if(!c || bytes!=sizeof(*c) || c->version!=JR_VERSION || c->bytes!=sizeof(*c) ||
 c->recordBytes!=JR_RECORD_BYTES || c->producerCount!=JR_PRODUCERS || c->capacity!=JR_CAPACITY ||
 c->framesInFlight!=2 || c->jobDepth!=2)return JR_BAD_SCHEMA;
 if(state.load()==1 || active.load() || lease.load())return JR_BAD_STATE;
 for(auto& s:streams){s.count=0;s.dropped=0;}
 for(auto& m:commands){m.key=0;m.generation=0;m.shadow=0;}
 for(auto& s:slots){s.epoch=0;s.submit=0;s.fence=0;}
 for(auto& j:jobs)j.id=~0ull;
 config=*c;producers=0;sequence=0;overflow=0;rejected=0;fired=0;
 LARGE_INTEGER f;QueryPerformanceFrequency(&f);frequency=f.QuadPart;
 epoch.fetch_add(1);jr::context={};jr::j7ClockSeal();state.store(1,std::memory_order_release);jr::j7ClockStart();return JR_OK;
}
int32_t JointRecorder_Stop(){
 state.store(2,std::memory_order_release);
 return active.load(std::memory_order_acquire)?JR_BUSY:JR_OK;
}
int32_t JointRecorder_Header(JRHeader* h,uint64_t bytes){
 if(!h || bytes<sizeof(*h))return JR_CAPACITY_ERROR;
 if(state.load()!=2 || active.load(std::memory_order_acquire))return JR_BUSY;
 *h={};h->version=JR_VERSION;h->bytes=sizeof(*h);h->recordBytes=JR_RECORD_BYTES;h->producerCount=JR_PRODUCERS;
 h->capacity=JR_CAPACITY;h->state=state.load();h->eventCount=sequence.load();h->overflow=overflow.load();h->rejected=rejected.load();
 h->clockFrequency=frequency;h->recordStorageBytes=JR_RECORD_STORAGE_BYTES;h->captureStorageBytes=JR_CAPTURE_STORAGE_BYTES;
 h->captureSlots=JR_CAPTURE_SLOTS;h->captureSlotBytes=JR_CAPTURE_SLOT_BYTES;h->runId=config.runId;
 for(uint64_t i=0;i<JR_PRODUCERS;i++){h->stored[i]=streams[i].count.load();h->dropped[i]=streams[i].dropped.load();}
 return JR_OK;
}
int32_t JointRecorder_Read(uint64_t producer,uint64_t first,JRRecord* out,uint64_t capacity,uint64_t* total){
 if(!total || producer>=JR_PRODUCERS)return JR_BAD_SCHEMA;
 if(state.load()!=2 || active.load(std::memory_order_acquire))return JR_BUSY;
 if(overflow.load() || rejected.load())return JR_CAPACITY_ERROR;
 auto n=streams[producer].count.load();
 if(first>n)return JR_BAD_SCHEMA;
 auto count=n-first;if(capacity<count || (count && !out))return JR_CAPACITY_ERROR;
 if(count)memcpy(out,streams[producer].records+first,size_t(count)*sizeof(JRRecord));
 *total=n;
 return JR_OK;
}
int32_t JointRecorder_Emit(const JRRecord* r,uint64_t bytes){
 if(!r || bytes!=sizeof(*r) || r->kind!=JR_EXTERNAL)return JR_BAD_SCHEMA;
 return jr::emit(*r)?JR_OK:JR_CAPACITY_ERROR;
}
int32_t JointRecorder_Context(uint64_t iteration,uint64_t ordinal){
 jr::context={};jr::context.iteration=iteration;jr::context.externalOrdinal=ordinal;jr::context.valid|=JR_V_ITERATION;return JR_OK;
}
int32_t JointRecorder_ClearContext(){jr::context={};return JR_OK;}
int32_t JointRecorder_Mutation(uint64_t lo,uint64_t hi,uint64_t version,uint64_t ordinal){
 if(ordinal)jr::context.valid|=JR_V_MUTATION;else jr::context.valid&=~JR_V_MUTATION;
 jr::context.uuidLo=lo;jr::context.uuidHi=hi;jr::context.version=version;jr::context.mutationOrdinal=ordinal;return JR_OK;
}
int32_t JointRecorder_LeaseTexture(uint64_t handle){
 if(!handle)return JR_BAD_SCHEMA;
 uint64_t expected=0;
 return leaseTarget.compare_exchange_strong(expected,handle)?JR_OK:JR_BAD_STATE;
}
int32_t JointRecorder_SelectMaterial(uint64_t material,uint64_t owner){
 if(jr::enabled())return JR_BAD_STATE;
 if(!material)return JR_BAD_SCHEMA;
 for(auto& s:selections)if(s.material==material || s.material==0){s={material,owner};return JR_OK;}
 return JR_CAPACITY_ERROR;
}
int32_t JointRecorder_Fault(const JRFaultScope* s,uint64_t bytes){
 if(!s || bytes!=sizeof(*s) || s->version!=JR_VERSION || s->bytes!=sizeof(*s) ||
 s->mode>JR_FAULT_STATIC_DIRTY || s->slot>=2 || (s->mode==JR_FAULT_LIVE_A && (s->binding<5 || s->binding>9)))return JR_BAD_SCHEMA;
 uint64_t expected=0;
 if(!scopeReady.compare_exchange_strong(expected,1))return JR_BAD_STATE;
 scope=*s;fired=0;scopeReady.store(2,std::memory_order_release);return JR_OK;
}
}
#ifdef JR_CPU_TEST
namespace jr {
void admitCapture(uint64_t,const Context&){}
void completeCaptures(uint64_t,uint64_t,uint64_t){}
void submitCaptures(uint64_t,uint64_t,bool){}
}
#endif
