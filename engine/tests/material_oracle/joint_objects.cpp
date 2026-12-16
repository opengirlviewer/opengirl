#include "joint_objects.h"
#include "joint_resource_schema.h"
#include "joint_resource_prelude.h"
#include <cmath>
#include <windows.h>
#include <algorithm>
namespace {
using namespace jr;
struct Object {
 std::atomic<uint64_t> state{0},live{0},emitted{0},retireEmitted{0};
 uint64_t retiredThread=0,retiredTick=0,retiredEpoch=0;
 uint64_t type=0,born=0,thread=0,tick=0,words[16]{};
};
Object objects[RESOURCE_OBJECT_CAPACITY];
std::atomic<uint64_t> failures{0};
struct PassState {
 std::atomic<uint64_t> thread{0};
 uint64_t epoch=0;bool active=false;JRRecord begin{};
};
PassState passes[4]; // selected primary render-pass thread categories; no dynamic allocation

// Bounded process-lifetime failures survive Start. No filesystem or renderer wait.
struct Failure { std::atomic<uint64_t> ready{0}; uint64_t words[12]{}; };
Failure history[RESOURCE_HISTORY_CAPACITY];
std::atomic<uint64_t> historyTotal{0},historyEpoch{0},historyBusy{0};
std::atomic<uint64_t> attempts[RESOURCE_TYPE_COUNT+1]{},accepted[RESOURCE_TYPE_COUNT+1]{};
uint64_t tick(){LARGE_INTEGER t;QueryPerformanceCounter(&t);return t.QuadPart;}
static_assert(sizeof(objects)+sizeof(failures)+sizeof(passes)+sizeof(history)+sizeof(historyTotal)+sizeof(historyEpoch)+sizeof(historyBusy)+sizeof(attempts)+sizeof(accepted)<=RESOURCE_METADATA_LIMIT/2,"fixed resource provenance half-budget");
uint64_t detailGap(const uint64_t* w,uint64_t historyIndex=0){
 auto r=jr::record(JR_GAP);r.data[0]=63;r.data[1]=w[0];r.data[2]=w[1];
 r.data[3]=3;memcpy(&r.data[4],w+2,10*sizeof(uint64_t));r.data[13]=historyIndex;return jr::emit(r);
}
void fail(uint64_t reason,uint64_t handle,uint64_t type=0,uint64_t operation=0,uint64_t detail=0,uint64_t parent=0,uint64_t parentGeneration=0){
 failures.fetch_or(1ull<<std::min<uint64_t>(reason,63));
 uint64_t w[12]{reason,handle,type,operation,detail,parent,parentGeneration,GetCurrentThreadId(),tick(),jr::observationEpoch(),jr::enabled()?1ull:0ull,0};
 if(jr::enabled()){detailGap(w);return;}
 auto n=historyTotal.fetch_add(1);if(n>=RESOURCE_HISTORY_CAPACITY){if(jr::enabled()){detailGap(w);jr::gap(63,20,n+1);}return;}
 memcpy(history[n].words,w,sizeof(w));history[n].ready.store(1,std::memory_order_release);
 // Start may have raced the pre-Start classification. Never lose this failure.
 if(jr::enabled())detailGap(w);
}
void emitObject(Object&);
void flushHistory(){
 if(!jr::enabled())return;auto epoch=jr::observationEpoch();
 if(historyEpoch.load(std::memory_order_acquire)==epoch)return;
 uint64_t free=0;if(!historyBusy.compare_exchange_strong(free,1))return; // another exporter owns this epoch; completion is checked from its records
 if(historyEpoch.load()==epoch){historyBusy.store(0);return;}
 auto total=historyTotal.load();auto r=jr::record(40);r.valid=0;
 r.iteration=r.job=r.externalOrdinal=r.command=r.commandGeneration=r.pass=r.material=r.slot=r.fenceEpoch=r.submit=0;
 r.data[0]=RESOURCE_SCHEMA;r.data[1]=24;r.data[2]=RESOURCE_OBJECT_CAPACITY;r.data[3]=RESOURCE_HISTORY_CAPACITY;r.data[4]=total;
 r.data[5]=std::min<uint64_t>(total,RESOURCE_HISTORY_CAPACITY);r.data[6]=failures.load();r.data[7]=jr::objectStorageBytes();
 r.data[8]=RESOURCE_TYPE_COUNT;r.data[9]=RESOURCE_PRELUDE_CAPACITY;r.data[10]=resourcePreludeBytes();r.data[11]=resourcePreludeCount();r.data[12]=objectStorageBytes()+resourcePreludeBytes();
 if(r.data[12]>RESOURCE_METADATA_LIMIT)fail(30,r.data[12],0,6,RESOURCE_METADATA_LIMIT);
 r.data[13]=sizeof(Object);r.data[14]=sizeof(Failure);r.data[16]=sizeof(PassState);r.data[17]=4;
 auto preludeCount=r.data[11];
 auto census=jr::emit(r);
 auto counts=jr::record(40);counts.data[0]=RESOURCE_SCHEMA;counts.data[1]=25;counts.data[2]=census;counts.data[3]=RESOURCE_TYPE_COUNT;
 for(unsigned i=1;i<=RESOURCE_TYPE_COUNT;i++){counts.data[3+i]=attempts[i].load();counts.data[3+RESOURCE_TYPE_COUNT+i]=accepted[i].load();}
 auto countOrdinal=jr::emit(counts);
 uint64_t status=(!census || !countOrdinal)?1:0,copied=0,objectCount=0,retiredCount=0;
 static_assert(RESOURCE_OBJECT_CAPACITY==2048,"indexed two-page masks");
 uint64_t objectMask[32]{},retiredMask[32]{};
 if(total>RESOURCE_HISTORY_CAPACITY){fail(20,total,0,6,RESOURCE_HISTORY_CAPACITY);status|=2;}
 for(uint64_t i=0;i<std::min<uint64_t>(total,RESOURCE_HISTORY_CAPACITY);i++){
  if(!history[i].ready.load(std::memory_order_acquire)){fail(21,i,0,6,1);status|=4;continue;}
  if(detailGap(history[i].words,i+1))++copied;else status|=8;
 }
 for(size_t i=0;i<RESOURCE_OBJECT_CAPACITY;i++){
  auto& e=objects[i];auto state=e.state.load(std::memory_order_acquire);
  if(state==1){status|=16;continue;}
  if(state!=2)continue;
  objectMask[i/64]|=1ull<<(i%64);++objectCount;
  auto live=e.live.load(std::memory_order_acquire);
  if(live==2)status|=32;
  if(live==0){retiredMask[i/64]|=1ull<<(i%64);++retiredCount;}
  emitObject(e);
 }
 resourcePreludeExport();
 if(resourcePreludeCount()!=preludeCount)status|=64;
 if(historyTotal.load(std::memory_order_acquire)!=total)status|=128;
 // Stop/Start crossing cannot publish successful completion into another epoch.
 if(!jr::enabled() || jr::observationEpoch()!=epoch){
  historyEpoch.store(epoch,std::memory_order_release);historyBusy.store(0,std::memory_order_release);return;
 }
 // These bounded manifests record the exact obligation set. Completion requires
 // all referenced records in the stopped trace, not merely reaching this point.
 auto manifest=jr::record(40);manifest.valid=0;
 manifest.iteration=manifest.job=manifest.externalOrdinal=manifest.command=manifest.commandGeneration=manifest.pass=manifest.material=manifest.slot=manifest.fenceEpoch=manifest.submit=0;
 manifest.data[0]=RESOURCE_SCHEMA;manifest.data[1]=29;manifest.data[2]=census;manifest.data[3]=countOrdinal;
 manifest.data[4]=epoch;manifest.data[5]=total;manifest.data[6]=copied;manifest.data[7]=preludeCount;
 manifest.data[8]=status;manifest.data[9]=objectCount;manifest.data[10]=retiredCount;
 manifest.data[11]=2;manifest.data[12]=4;manifest.data[13]=32;manifest.data[14]=RESOURCE_OBJECT_CAPACITY;
 auto manifestOrdinal=jr::emit(manifest);
 uint64_t previous=manifestOrdinal,copiedPages=0;
 for(unsigned kind=0;kind<2;kind++)for(unsigned page=0;page<2;page++){
  auto chunk=manifest;memset(chunk.data,0,sizeof(chunk.data));
  chunk.data[0]=RESOURCE_SCHEMA;chunk.data[1]=33;chunk.data[2]=census;chunk.data[3]=manifestOrdinal;
  chunk.data[4]=epoch;chunk.data[5]=kind;chunk.data[6]=page;chunk.data[7]=2;
  chunk.data[8]=page*16;chunk.data[9]=16;chunk.data[10]=previous;
  memcpy(&chunk.data[16],(kind?retiredMask:objectMask)+page*16,16*sizeof(uint64_t));
  auto emitted=jr::emit(chunk);if(emitted){previous=emitted;++copiedPages;}else status|=256;
 }
 auto end=manifest;end.data[1]=30;end.data[2]=manifestOrdinal;end.data[3]=census;end.data[8]=status;
 end.data[16]=previous;end.data[17]=copiedPages;
 if(manifestOrdinal && jr::enabled() && jr::observationEpoch()==epoch)jr::emit(end);
 // Attempted and completed are distinct: the checker rejects missing/failed
 // manifests or any missing definition/history/prelude, with no retry duplicates.
 historyEpoch.store(epoch,std::memory_order_release);historyBusy.store(0,std::memory_order_release);
}
Object* find(uint64_t type,uint64_t handle,uint64_t binding=~0ull) {
 for(size_t i=RESOURCE_OBJECT_CAPACITY;i>0;--i){auto& e=objects[i-1];if(e.state.load(std::memory_order_acquire)==2 && e.type==type && e.words[0]==handle && ((binding==~0ull && type!=13) || e.words[1]==binding))return &e;}
 return nullptr;
}
uint64_t id(Object* p){return p?uint64_t(p-objects)+1:0;}
Object* byId(uint64_t n){if(!n || n>RESOURCE_OBJECT_CAPACITY)return nullptr;auto* e=&objects[n-1];return e->state.load(std::memory_order_acquire)==2?e:nullptr;}
void emitObject(Object& e) {
 if(!jr::enabled())return;
 if(e.emitted.exchange(jr::observationEpoch())!=jr::observationEpoch()){
  auto r=jr::record(40);r.valid=0;r.iteration=r.job=r.externalOrdinal=r.command=r.commandGeneration=r.pass=r.material=r.slot=r.fenceEpoch=r.submit=0;
  r.data[0]=2;r.data[1]=10;r.data[2]=e.type;r.data[3]=id(&e);r.data[4]=e.born;r.data[5]=e.thread;r.data[6]=e.tick;
  memcpy(&r.data[7],e.words,sizeof(e.words));jr::emit(r);
 }
 if(!e.live.load(std::memory_order_acquire) && e.retireEmitted.exchange(jr::observationEpoch())!=jr::observationEpoch()){
  auto r=jr::record(40);r.data[0]=2;r.data[1]=11;r.data[2]=e.type;r.data[3]=e.words[0];r.data[4]=id(&e);
  r.data[5]=e.retiredEpoch;r.data[6]=e.retiredThread;r.data[7]=e.retiredTick;jr::emit(r);
 }
}
void retireEntry(Object& e,const jr::RetirementOrigin* origin=nullptr){
 uint64_t live=1;if(!e.live.compare_exchange_strong(live,2)){fail(live==2?21:22,e.words[0],e.type,2,0,0,id(&e));return;}
 auto at=origin?*origin:jr::retirementOrigin();
 e.retiredEpoch=at.epoch;e.retiredThread=at.thread;e.retiredTick=at.tick;
 e.live.store(0,std::memory_order_release);emitObject(e);
}
Object* add(uint64_t type,const uint64_t (&words)[16],bool valid,uint64_t detail=1,uint64_t parentRaw=0,uint64_t parentId=0){
 if(type<=RESOURCE_TYPE_COUNT)attempts[type].fetch_add(1);
 if(!valid){fail(3,words[0],type,1,detail,parentRaw,parentId);return nullptr;}
 Object* found=nullptr;for(auto& e:objects){uint64_t z=0;if(e.state.compare_exchange_strong(z,1)){found=&e;break;}}
 if(!found){fail(1,words[0],type,1,RESOURCE_OBJECT_CAPACITY);return nullptr;}
 found->type=type;found->born=jr::observationEpoch();found->thread=GetCurrentThreadId();LARGE_INTEGER t;QueryPerformanceCounter(&t);found->tick=t.QuadPart;
 memcpy(found->words,words,sizeof(words));found->live.store(1);found->state.store(2,std::memory_order_release);
 // Creation is retained before Start; every actual creation during collection has an identity.
 if(type<=RESOURCE_TYPE_COUNT)accepted[type].fetch_add(1);emitObject(*found);return found;
}
void retire(uint64_t type,uint64_t raw){
 if(!raw)return; // Vulkan null destruction is a lawful no-op.
 auto* e=find(type,raw);if(!e){fail(4,raw,type,2);return;}
 retireEntry(*e);
}
Object* attachment(uint64_t parent,uint64_t index){
 for(auto& e:objects)if(e.state.load(std::memory_order_acquire)==2 && e.type==7 && e.words[11]==parent && e.words[1]==index)return &e;
 return nullptr;
}
void use(Object* e,unsigned depth=0){
 if(!e||depth>4){fail(5,e?e->words[0]:0,e?e->type:0,3,depth,e?e->words[0]:0,id(e));return;}
 if(e->live.load()==2){fail(21,e->words[0],e->type,3,0,0,id(e));return;}
 if(!e->live.load()){emitObject(*e);fail(2,e->words[0],e->type,3,0,0,id(e));return;}
 if(e->type==8)objectArchive(e->words[4]);
 if(e->type==3)use(byId(e->words[1]),depth+1);
 if(e->type==4){use(byId(e->words[14]),depth+1);for(uint64_t i=0;i<e->words[5];i++)use(byId(e->words[6+i]),depth+1);}
 if(e->type==5 || e->type==9){use(byId(e->words[2]),depth+1);use(byId(e->words[9]),depth+1);}
 if(e->type==5)use(byId(e->words[10]),depth+1);
 // Vulkan permits shader modules / creation layouts and render passes to be
 // destroyed after pipeline creation. Archive their original parameters; do not
 // mistake that lawful destruction for retirement of the reached pipeline.
 if(e->type==12){
  if(!e->words[15])fail(24,e->words[0],12,3);
  for(unsigned i: {1u,4u,7u,8u})if(e->words[i])objectArchive(e->words[i]);
 }
 if(e->type==14){
  if(!e->words[15])fail(24,e->words[0],14,3);
  for(uint64_t i=0;i<std::min<uint64_t>(e->words[2],4);i++)if(e->words[4+i])objectArchive(e->words[4+i]);
 }
 if(e->type==6)for(uint64_t i=0;i<e->words[1];i++){auto* a=attachment(id(e),i);use(a,depth+1);}
 emitObject(*e);
}
PassState* passState(){
 auto thread=uint64_t(GetCurrentThreadId());
 for(auto& p:passes){auto t=p.thread.load(std::memory_order_acquire);
  if(t==thread)return &p;
  uint64_t zero=0;if(t==0 && p.thread.compare_exchange_strong(zero,thread))return &p;
 }
 fail(16,thread);return nullptr;
}
JRRecord command(uint64_t subtype,VkCommandBuffer cmd){
 auto r=jr::record(40);r.data[0]=2;r.data[1]=subtype;r.command=jr::bits(cmd);r.commandGeneration=jr::generation(r.command);
 if(r.commandGeneration)r.valid|=JR_V_COMMAND;else fail(6,r.command);
 return r;
}
}
namespace jr {
RetirementOrigin retirementOrigin(){return {observationEpoch(),GetCurrentThreadId(),tick()};}
uint64_t objectRetain(uint64_t type,const uint64_t (&w)[16],bool valid,uint64_t detail){return id(add(type,w,valid,detail));}
uint64_t objectResolve(uint64_t type,uint64_t raw,uint64_t binding){auto* p=find(type,raw,binding);return p && p->live.load()==1?id(p):0;}
bool objectRead(uint64_t generation,uint64_t (&w)[16],uint64_t type){auto* p=byId(generation);if(!p || p->type!=type)return false;memcpy(w,p->words,sizeof(w));return true;}
void objectArchive(uint64_t generation){
 auto* p=byId(generation);if(!p){fail(5,generation,0,3);return;}
 emitObject(*p);
 // Immutable creation parameters survive lawful creator-object destruction.
 // Child definitions join by generation, never a possibly reused raw handle.
 if(p->type==13 && p->words[1]==~0ull){
  if(!p->words[15])fail(24,p->words[0],13,3);
  for(auto& child:objects)if(child.state.load(std::memory_order_acquire)==2 && child.type==13 && child.words[1]!=~0ull && child.words[6]==generation)emitObject(child);
 }else if(p->type==14){
  if(!p->words[15])fail(24,p->words[0],14,3);
  for(uint64_t i=0;i<std::min<uint64_t>(p->words[2],4);i++)objectArchive(p->words[4+i]);
 }else if(p->type==6){
  for(uint64_t i=0;i<std::min<uint64_t>(p->words[1],8);i++){auto* a=attachment(generation,i);if(a)emitObject(*a);else fail(5,p->words[0],7,3,i,0,generation);}
 }
}
void objectRetire(uint64_t type,uint64_t raw){retire(type,raw);}
void objectFailure(uint64_t reason,uint64_t raw,uint64_t type,uint64_t op,uint64_t detail){fail(reason,raw,type,op,detail);}
uint64_t objectStorageBytes(){return sizeof(objects)+sizeof(failures)+sizeof(passes)+sizeof(history)+sizeof(historyTotal)+sizeof(historyEpoch)+sizeof(historyBusy)+sizeof(attempts)+sizeof(accepted);}
void objectGeometryWrite(uint64_t logical,uint64_t type,uint64_t source,uint64_t destination,uint64_t sourceOffset,uint64_t destinationOffset,uint64_t bytes,const void* data,bool staged){
 if(!enabled())return;
 auto snapshot=bufferBytes(logical,type,data,bytes);auto r=record(40);r.data[0]=2;r.data[1]=19;
 r.data[2]=logical;r.data[3]=source;r.data[4]=destination;r.data[5]=sourceOffset;r.data[6]=destinationOffset;
 r.data[7]=bytes;r.data[8]=staged;r.data[9]=snapshot;emit(r);
}
VkResult objectTransferSubmit(VkQueue q,uint32_t n,const VkSubmitInfo* i,VkFence f){auto r=submit(q,n,i,f,4,context.slot,0);resourcePreludeSubmit(q,n,i,f,r);return r;}
VkResult objectQueueIdle(VkQueue q){
 auto res=::vkQueueWaitIdle(q);resourcePreludeIdle(q,res);if(enabled()){auto r=record(40);r.data[0]=2;r.data[1]=23;r.data[2]=bits(q);r.data[3]=uint64_t(int64_t(res));emit(r);}return res;
}
VkResult objectTransferWait(VkDevice d,uint32_t count,const VkFence* fences,VkBool32 all,uint64_t timeout){
 auto result=::vkWaitForFences(d,count,fences,all,timeout);
 if(enabled()){auto r=record(40);r.data[0]=2;r.data[1]=22;r.data[2]=count;r.data[3]=all;r.data[4]=timeout;r.data[5]=uint64_t(int64_t(result));
  if(count==1 && fences)r.data[6]=bits(fences[0]);else gap(63,15,count);emit(r);}
 return result;
}
VkResult objectCreateRenderPass(VkDevice d,const VkRenderPassCreateInfo* ci,const VkAllocationCallbacks* a,VkRenderPass* out){
 auto res=::vkCreateRenderPass(d,ci,a,out);
 if(res!=VK_SUCCESS || !ci || !out)return res;
 bool ok=!ci->pNext && ci->subpassCount==1 && ci->pSubpasses && ci->attachmentCount<=8 && (!ci->attachmentCount || ci->pAttachments);
 uint64_t w[16]{bits(*out),ci->attachmentCount,ci->subpassCount};
 if(ci->pSubpasses && ci->subpassCount==1){
  const auto& p=ci->pSubpasses[0];w[3]=p.pipelineBindPoint;w[4]=p.colorAttachmentCount;
  ok=ok && p.colorAttachmentCount<=8 && (!p.colorAttachmentCount || p.pColorAttachments) && !p.inputAttachmentCount && (!p.pResolveAttachments || !p.colorAttachmentCount) && !p.preserveAttachmentCount;
  for(uint32_t i=0;p.pColorAttachments && i<std::min(p.colorAttachmentCount,8u);i++)w[5+i]=uint64_t(p.pColorAttachments[i].attachment)|(uint64_t(p.pColorAttachments[i].layout)<<32);
  w[13]=p.pDepthStencilAttachment?(uint64_t(p.pDepthStencilAttachment->attachment)|(uint64_t(p.pDepthStencilAttachment->layout)<<32)):~0ull;
 }
 uint64_t detail=(ci->pNext?1:0)|(ci->subpassCount!=1?2:0)|(!ci->pSubpasses?4:0)|(ci->attachmentCount>8?8:0)|((ci->attachmentCount && !ci->pAttachments)?16:0);
 if(ci->pSubpasses && ci->subpassCount==1){const auto& q=ci->pSubpasses[0];detail|=(q.colorAttachmentCount>8?32:0)|((q.colorAttachmentCount && !q.pColorAttachments)?64:0)|(q.inputAttachmentCount?128:0)|((q.colorAttachmentCount && q.pResolveAttachments)?256:0)|(q.preserveAttachmentCount?512:0);}
 w[14]=ci->flags;w[15]=ci->dependencyCount;
 auto* rp=add(6,w,ok,detail);
 for(uint32_t i=0;ci->pAttachments && i<std::min(ci->attachmentCount,8u);i++){
  auto& q=ci->pAttachments[i];uint64_t arow[16]{bits(*out),i,q.format,q.samples,q.loadOp,q.storeOp,q.stencilLoadOp,q.stencilStoreOp,q.initialLayout,q.finalLayout,q.flags,id(rp)};
  add(7,arow,ok && rp,detail|(!rp?1024:0),bits(*out),id(rp));
 }
 resourcePreludeRenderPass(*out,ci);
 return res;
}
void objectDestroyRenderPass(VkDevice d,VkRenderPass rp,const VkAllocationCallbacks* a){
 auto* p=find(6,bits(rp));if(p)for(uint64_t i=0;i<p->words[1];i++){auto* c=attachment(id(p),i);if(c)retireEntry(*c);}
 retire(6,bits(rp));::vkDestroyRenderPass(d,rp,a);
}
VkResult objectAllocateSets(VkDevice d,const VkDescriptorSetAllocateInfo* ai,VkDescriptorSet* out){
 auto res=::vkAllocateDescriptorSets(d,ai,out);
 if(res==VK_SUCCESS && ai && out)for(uint32_t i=0;i<ai->descriptorSetCount;i++){
  uint64_t w[16]{bits(out[i]),bits(ai->descriptorPool),ai->pSetLayouts?bits(ai->pSetLayouts[i]):0,bits(d)};
  w[4]=objectResolve(13,w[2]);add(8,w,!ai->pNext && ai->pSetLayouts && w[4],!w[4]?2:0,w[2],w[4]);
 }
 return res;
}

void objectRetireSwapchain(uint64_t raw){
 if(!raw)return;for(auto& e:objects)if(e.state.load()==2 && e.type==2 && e.words[15]==1 && e.words[13]==raw && e.live.load())retireEntry(e);
}
void objectRetireSet(uint64_t raw,uint64_t pool,const RetirementOrigin* origin){
 auto* e=find(8,raw);if(!e || !e->live.load() || e->words[1]!=pool){fail(30,raw,8,4,0,pool);return;}
 for(auto& v:objects)if(v.state.load()==2 && (v.type==5 || v.type==9) && v.words[9]==id(e) && v.live.load())retireEntry(v,origin);
 retireEntry(*e,origin);
}
void objectRetirePool(uint64_t raw,const RetirementOrigin* origin){
 if(!raw)return;
 for(auto& e:objects)if(e.state.load()==2 && e.type==8 && e.words[1]==raw && e.live.load()){
  for(auto& v:objects)if(v.state.load()==2 && (v.type==5 || v.type==9) && v.words[9]==id(&e) && v.live.load())retireEntry(v,origin);
  retireEntry(e,origin);
 }
}
void objectDestroyPool(VkDevice d,VkDescriptorPool p,const VkAllocationCallbacks* a){objectRetirePool(bits(p));::vkDestroyDescriptorPool(d,p,a);}

void objectUse(uint64_t type,uint64_t handle){if(!enabled())return;flushHistory();auto* e=find(type,handle);if(!e){fail(5,handle,type,3);return;}use(e);}
VkResult objectCreateBuffer(VkDevice d,const VkBufferCreateInfo* ci,const VkAllocationCallbacks* a,VkBuffer* out){
 auto res=::vkCreateBuffer(d,ci,a,out);if(res==VK_SUCCESS && ci && out){uint64_t w[16]{bits(*out),ci->size,ci->usage,ci->flags,ci->sharingMode};add(1,w,!ci->pNext);}return res;
}
void objectDestroyBuffer(VkDevice d,VkBuffer b,const VkAllocationCallbacks* a){retire(1,bits(b));::vkDestroyBuffer(d,b,a);}
VkResult objectCreateSampler(VkDevice d,const VkSamplerCreateInfo* ci,const VkAllocationCallbacks* a,VkSampler* out){
 auto res=::vkCreateSampler(d,ci,a,out);
 if(res!=VK_SUCCESS || !ci || !out)return res;
 uint64_t w[16]{bits(*out),bits(d),ci->flags,uint64_t(ci->magFilter)|(uint64_t(ci->minFilter)<<32),
  uint64_t(ci->mipmapMode)|(uint64_t(ci->addressModeU)<<32),uint64_t(ci->addressModeV)|(uint64_t(ci->addressModeW)<<32)};
 uint32_t f[4];memcpy(&f[0],&ci->mipLodBias,4);memcpy(&f[1],&ci->maxAnisotropy,4);
 memcpy(&f[2],&ci->minLod,4);memcpy(&f[3],&ci->maxLod,4);
 w[6]=uint64_t(f[0])|(uint64_t(ci->anisotropyEnable)<<32);
 w[7]=uint64_t(f[1])|(uint64_t(ci->compareEnable)<<32);
 w[8]=uint64_t(ci->compareOp)|(uint64_t(f[2])<<32);
 w[9]=uint64_t(f[3])|(uint64_t(ci->borderColor)<<32);w[10]=ci->unnormalizedCoordinates;
 bool finite=std::isfinite(ci->mipLodBias)&&std::isfinite(ci->maxAnisotropy)&&std::isfinite(ci->minLod)&&std::isfinite(ci->maxLod);
 add(10,w,!ci->pNext && finite,(ci->pNext?1:0)|(!finite?2:0));return res;
}
void objectDestroySampler(VkDevice d,VkSampler sampler,const VkAllocationCallbacks* a){retire(10,bits(sampler));::vkDestroySampler(d,sampler,a);}
VkResult objectCreateImage(VkDevice d,const VkImageCreateInfo* ci,const VkAllocationCallbacks* a,VkImage* out){
 auto res=::vkCreateImage(d,ci,a,out);if(res==VK_SUCCESS && ci && out){uint64_t w[16]{bits(*out),ci->format,ci->extent.width,ci->extent.height,ci->extent.depth,ci->mipLevels,ci->arrayLayers,ci->samples,ci->usage,ci->initialLayout,ci->flags,ci->imageType,ci->tiling};add(2,w,!ci->pNext);}return res;
}
void objectDestroyImage(VkDevice d,VkImage b,const VkAllocationCallbacks* a){retire(2,bits(b));::vkDestroyImage(d,b,a);}
void objectSwapchainImages(uint64_t swapchain,VkResult result,uint32_t count,const VkImage* images,VkFormat format,VkExtent2D extent){
 if(result!=VK_SUCCESS || !images){fail(7,swapchain);return;}
 for(uint32_t i=0;i<count;i++){uint64_t w[16]{bits(images[i]),uint64_t(format),extent.width,extent.height,1,1,1,VK_SAMPLE_COUNT_1_BIT,0,0,0,VK_IMAGE_TYPE_2D,VK_IMAGE_TILING_OPTIMAL,swapchain,i,1};add(2,w,true);}
}
VkResult objectCreateView(VkDevice d,const VkImageViewCreateInfo* ci,const VkAllocationCallbacks* a,VkImageView* out){
 auto res=::vkCreateImageView(d,ci,a,out);if(res==VK_SUCCESS && ci && out){auto* image=find(2,bits(ci->image));
 uint64_t w[16]{bits(*out),id(image),bits(ci->image),ci->format,ci->subresourceRange.aspectMask,ci->subresourceRange.baseMipLevel,ci->subresourceRange.levelCount,ci->subresourceRange.baseArrayLayer,ci->subresourceRange.layerCount,ci->viewType,ci->components.r,ci->components.g,ci->components.b,ci->components.a};add(3,w,!ci->pNext && image && image->live.load(),(ci->pNext?1:0)|(!image?2:0)|(image && !image->live.load()?4:0),bits(ci->image),id(image));}return res;
}
void objectDestroyView(VkDevice d,VkImageView b,const VkAllocationCallbacks* a){retire(3,bits(b));::vkDestroyImageView(d,b,a);}
VkResult objectCreateFramebuffer(VkDevice d,const VkFramebufferCreateInfo* ci,const VkAllocationCallbacks* a,VkFramebuffer* out){
 auto res=::vkCreateFramebuffer(d,ci,a,out);if(res==VK_SUCCESS && ci && out){
 auto* parent=find(6,bits(ci->renderPass));
 uint64_t w[16]{bits(*out),bits(ci->renderPass),ci->width,ci->height,ci->layers,ci->attachmentCount};w[14]=id(parent);bool ok=parent && parent->live.load() && !ci->pNext && ci->attachmentCount<=8 && (!ci->attachmentCount || ci->pAttachments);
 for(uint32_t i=0;ci->pAttachments && i<std::min(ci->attachmentCount,8u);i++){auto* v=find(3,bits(ci->pAttachments[i]));w[6+i]=id(v);ok=ok && v && v->live.load();}
 add(4,w,ok,(!ci->pNext?0:1)|(!parent?2:0)|(parent && !parent->live.load()?4:0)|(ci->attachmentCount>8?8:0)|((ci->attachmentCount && !ci->pAttachments)?16:0)|(!ok?32:0),bits(ci->renderPass),id(parent));}return res;
}
void objectDestroyFramebuffer(VkDevice d,VkFramebuffer b,const VkAllocationCallbacks* a){retire(4,bits(b));::vkDestroyFramebuffer(d,b,a);}
void objectDescriptors(VkDevice d,uint32_t count,const VkWriteDescriptorSet* writes,uint32_t copies,const VkCopyDescriptorSet* copy){
 ::vkUpdateDescriptorSets(d,count,writes,copies,copy);
 objectRecordDescriptors(d,count,writes,copies,copy);
}
void objectRecordDescriptors(VkDevice d,uint32_t count,const VkWriteDescriptorSet* writes,uint32_t copies,const VkCopyDescriptorSet* copy){
 if(copies){fail(8,copies);return;}
 for(uint32_t i=0;writes && i<count;i++){auto& q=writes[i];
 // Actual postprocess writes may include the existing storage counter at binding3.
 bool image=q.descriptorType==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
 bool buffer=q.descriptorType==VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER || q.descriptorType==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
 if(!image && !buffer){fail(9,q.dstBinding);continue;}
 if(q.descriptorCount!=1 || (image?!q.pImageInfo:!q.pBufferInfo) || q.dstArrayElement || q.pNext){fail(10,bits(q.dstSet));continue;}
 auto type=image?5ull:9ull;auto* v=find(image?3:1,image?bits(q.pImageInfo->imageView):bits(q.pBufferInfo->buffer));
 auto* allocation=find(8,bits(q.dstSet));
 uint64_t w[16]{bits(q.dstSet),q.dstBinding,id(v),image?bits(q.pImageInfo->sampler):q.pBufferInfo->offset,
 image?uint64_t(q.pImageInfo->imageLayout):q.pBufferInfo->range,q.descriptorType,1,bits(d),
 image?bits(q.pImageInfo->imageView):bits(q.pBufferInfo->buffer),id(allocation)};
 auto* sampler=image?find(10,bits(q.pImageInfo->sampler)):nullptr;w[10]=id(sampler);
 // Every overwrite has an immutable write identity; previous versions are retired.
 auto* old=find(type,w[0],w[1]);if(old && old->live.load())retireEntry(*old);
 add(type,w,v && v->live.load() && allocation && allocation->live.load() && (!image || (sampler && sampler->live.load())),
  (!v?2:0)|(v && !v->live.load()?4:0)|(!allocation?8:0)|(allocation && !allocation->live.load()?16:0)|
  (image && !sampler?32:0)|(sampler && !sampler->live.load()?64:0),w[8],id(v));
 }
}
void objectDescriptorUse(VkCommandBuffer cmd,uint64_t set){
 if(!enabled())return;flushHistory();
 // Selected bindings0..7 plus9: at most nine pairs, one actual-bind observation.
 // Binding9 is the G-buffer vertex UUID-hash input. Preserve binding7 coverage.
 auto r=command(15,cmd);r.data[2]=set;uint64_t n=0;
 for(uint64_t b=0;b<10;b++){if(b==8)continue;auto* e=find(5,set,b);auto* buffer=find(9,set,b);if(buffer){if(e){fail(19,set);continue;}e=buffer;}if(!e)continue;use(e);r.data[4+n*2]=b;r.data[5+n*2]=id(e);n++;}
 if(!n)return;r.data[3]=n;emit(r);
}
void objectBeginPass(VkCommandBuffer cmd,const VkRenderPassBeginInfo* ci,VkSubpassContents contents){
 ::vkCmdBeginRenderPass(cmd,ci,contents);if(!enabled())return;flushHistory();
 if(!ci || ci->pNext){fail(11,bits(cmd));return;}
 auto* fb=find(4,bits(ci->framebuffer));if(!fb)fail(5,bits(ci->framebuffer),4,3);else use(fb);auto* rp=find(6,bits(ci->renderPass));if(!rp)fail(5,bits(ci->renderPass),6,3);else use(rp);
 if(fb && rp && fb->words[14]!=id(rp))fail(23,bits(ci->framebuffer),4,3,0,bits(ci->renderPass),fb->words[14]);auto r=command(13,cmd);
 r.data[2]=bits(ci->renderPass);r.data[3]=bits(ci->framebuffer);r.data[4]=id(fb);r.data[25]=id(rp);
 memcpy(&r.data[5],&ci->renderArea,16);r.data[7]=contents;r.data[8]=ci->clearValueCount;
 if(ci->clearValueCount>8 || (ci->clearValueCount && !ci->pClearValues)){fail(12,ci->clearValueCount);return;}
 if(ci->clearValueCount)memcpy(&r.data[9],ci->pClearValues,ci->clearValueCount*16);
 auto* state=passState();if(!state)return;
 if(state->epoch!=observationEpoch()){state->epoch=observationEpoch();state->active=false;}
 if(state->active){fail(17,bits(cmd));return;}
 LARGE_INTEGER tick;QueryPerformanceCounter(&tick);r.data[26]=nextId();r.data[28]=tick.QuadPart;r.data[30]=GetCurrentThreadId();
 state->begin=r;state->active=true;
}
void objectEndPass(VkCommandBuffer cmd){
 ::vkCmdEndRenderPass(cmd);if(!enabled())return;
 auto* state=passState();if(!state)return;
 if(!state->active || state->epoch!=observationEpoch() || state->begin.command!=bits(cmd) || state->begin.commandGeneration!=generation(bits(cmd)) ||
    state->begin.job!=context.job || state->begin.slot!=context.slot){fail(18,bits(cmd));state->active=false;return;}
 auto r=state->begin;LARGE_INTEGER tick;QueryPerformanceCounter(&tick);
 r.data[27]=nextId();r.data[29]=tick.QuadPart;r.data[31]=1;
 // One completed physical record carries both actual call identities. Decoder
 // expands them at26/27; a missing End never emits a fabricated complete pair.
 emit(r);state->active=false;
}
void objectBufferCopy(VkCommandBuffer cmd,VkBuffer src,VkBuffer dst,uint32_t count,const VkBufferCopy* copies){
 ::vkCmdCopyBuffer(cmd,src,dst,count,copies);if(!enabled())return;
 for(uint32_t i=0;copies && i<count;i++){auto r=command(18,cmd);r.data[2]=bits(src);r.data[3]=bits(dst);r.data[4]=copies[i].srcOffset;r.data[5]=copies[i].dstOffset;r.data[6]=copies[i].size;emit(r);}
}
void objectCapture(VkCommandBuffer cmd,const JRCapture& m,uint64_t color,uint64_t depth,uint64_t shadow){
 if(!enabled())return;flushHistory();auto r=command(16,cmd);r.data[2]=m.id;r.data[3]=color;r.data[4]=depth;r.data[5]=shadow;
 auto* c=find(2,color);auto* d=find(2,depth);auto* s=find(2,shadow);use(c);use(d);use(s);
 r.data[6]=id(c);r.data[7]=id(d);r.data[8]=id(s);
 r.data[9]=m.imageIndex;r.data[10]=m.imageGeneration;r.data[11]=m.colorFormat;r.data[12]=m.depthFormat;r.data[13]=m.shadowFormat;
 r.data[14]=m.width;r.data[15]=m.height;r.data[16]=m.shadowWidth;r.data[17]=m.shadowHeight;
 r.data[18]=m.colorOffset;r.data[19]=m.colorBytes;r.data[20]=m.depthOffset;r.data[21]=m.depthBytes;r.data[22]=m.shadowOffset;r.data[23]=m.shadowBytes;r.data[24]=m.totalBytes;
 auto owner=emit(r);auto b=command(17,cmd);b.data[2]=m.id;b.data[3]=owner;memcpy(&b.data[4],m.view,192);emit(b);
}
}
