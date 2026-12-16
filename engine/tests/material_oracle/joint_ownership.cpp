#include "joint_ownership.h"
#include "joint_objects.h"
#include <windows.h>
#include <algorithm>
namespace {
struct MaterialState {
 std::atomic<uint64_t> state{0},live{0};
 std::atomic_flag busy=ATOMIC_FLAG_INIT;
 uint64_t material=0,set=0,pool=0,slot=0,creation=0,bornEpoch=0,bornThread=0,bornTick=0;
 uint64_t allocationEmitted=~0ull,writeEmitted=~0ull,call=0,writeEpoch=0,writeThread=0,writeTick=0;
 uint64_t device=0,branch=0,complete=0,pending=0,invalid=0;
 uint64_t buffer[3]{},images[9][4]{};
 // Dead entries cannot supply UBO writes. Reuse that fixed storage for retained retirement provenance.
 union { unsigned char ubo[368]{}; struct { uint64_t epoch,thread,tick,returned,generic,layout,emitted; } retired; };
};
MaterialState materials[32]; // immutable allocation identities; no reuse/recycling
std::atomic<uint64_t> identities{0},registryFull{0},preStartReject{0};
static_assert(sizeof(materials)+sizeof(identities)+sizeof(registryFull)+sizeof(preStartReject)<=32768,"material provenance fixed storage");
uint64_t identity(){return identities.fetch_add(1,std::memory_order_relaxed)+1;}
uint64_t ticks(){LARGE_INTEGER t;QueryPerformanceCounter(&t);return uint64_t(t.QuadPart);}
MaterialState* findSet(uint64_t set){
 for(size_t i=32;i>0;--i)if(materials[i-1].state.load(std::memory_order_acquire)==2 && materials[i-1].set==set)return &materials[i-1];
 return nullptr;
}
struct Lock {
 MaterialState* p;bool ok;
 explicit Lock(MaterialState* v):p(v),ok(v && !v->busy.test_and_set(std::memory_order_acquire)){}
 ~Lock(){if(ok)p->busy.clear(std::memory_order_release);}
};
void problem(uint64_t reason,uint64_t set){
 if(jr::enabled())jr::gap(60,reason,set);
 else preStartReject.fetch_or(uint64_t(1)<<std::min<uint64_t>(reason,63),std::memory_order_relaxed);
}
JRRecord owned(MaterialState& m,uint64_t kind){
 auto r=jr::record(kind);r.valid=JR_V_MATERIAL|JR_V_SLOT;r.iteration=r.externalOrdinal=r.job=r.command=r.commandGeneration=r.pass=r.submit=0;
 r.material=m.material;r.slot=m.slot;r.fenceEpoch=jr::fenceEpoch(m.slot);return r;
}
void allocation(MaterialState& m,bool restored) {
 auto r=owned(m,JR_DESC_ALLOC);r.data[0]=m.set;r.data[1]=m.pool;r.data[3]=VK_SUCCESS;
 r.data[4]=m.creation;r.data[5]=m.bornEpoch;r.data[6]=restored?1:0;r.data[7]=m.bornThread;r.data[8]=m.bornTick;
 // Live generic result and material identity remain distinct namespaces.
 auto generic=m.live.load()?jr::objectResolve(8,m.set):m.retired.generic;uint64_t w[16]{};
 bool joined=generic && jr::objectRead(generic,w,8) && w[0]==m.set && w[1]==m.pool && w[4]>0;
 if(!joined)problem(14,m.set);
 r.data[9]=generic;r.data[10]=joined?w[4]:0;
 jr::emit(r);m.allocationEmitted=jr::observationEpoch();
}
void writeArguments(MaterialState& m,bool restored) {
 if(m.allocationEmitted!=jr::observationEpoch())allocation(m,true);
 auto snap=jr::snapshotUBO(m.material,m.slot,m.ubo,sizeof(m.ubo));
 for(unsigned i=0;i<10;i++){
  auto r=owned(m,JR_DESC_WRITE);
  r.data[1]=m.branch;r.data[2]=m.device;r.data[3]=m.set;r.data[4]=i;
  r.data[6]=i?VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER:VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;r.data[7]=1;
  if(i){r.data[8]=m.images[i-1][0];r.data[9]=m.images[i-1][1];r.data[10]=m.images[i-1][2];r.data[15]=m.images[i-1][3];}
  else{r.data[11]=m.buffer[0];r.data[12]=m.buffer[1];r.data[13]=m.buffer[2];}
  r.data[0]=m.call;r.data[14]=snap;r.data[16]=m.creation;r.data[17]=m.writeEpoch;
  r.data[18]=m.writeThread;r.data[19]=m.writeTick;r.data[31]=restored?1:0;jr::emit(r);
 }
}
void completion(MaterialState& m,bool restored){
 auto r=owned(m,JR_DESC_WRITE);r.data[0]=m.call;r.data[16]=m.creation;
 r.data[17]=m.writeEpoch;r.data[18]=m.writeThread;r.data[19]=m.writeTick;
 r.data[30]=1;r.data[31]=restored?1:0;jr::emit(r);m.writeEmitted=jr::observationEpoch();
}
}
namespace jr {
uint64_t ownershipStorageBytes(){return sizeof(materials)+sizeof(identities)+sizeof(registryFull)+sizeof(preStartReject);}
void retireMaterial(MaterialState&,const RetirementOrigin&,uint64_t);
void ownershipAllocation(uint64_t material,uint64_t set,uint64_t pool,uint64_t slot,int32_t result,bool allocate){
 if(!allocate) {
  const auto origin=retirementOrigin();
  auto* m=findSet(set);Lock lock(m);
  if(!lock.ok){problem(m?2:1,set);return;}
  if(m->material!=material || m->slot!=slot || m->pool!=pool || !m->live.load()){problem(3,set);return;}
  if(enabled() && result!=VK_SUCCESS) {
   if(m->allocationEmitted!=observationEpoch())allocation(*m,true);
   auto r=owned(*m,JR_DESC_FREE);r.data[0]=set;r.data[1]=pool;r.data[3]=uint64_t(int64_t(result));r.data[4]=m->creation;emit(r);
  }
  if(result==VK_SUCCESS)retireMaterial(*m,origin,ticks());
  return;
 }
 if(result!=VK_SUCCESS || !set || !material || slot>=2){problem(4,set);return;}
 if(auto* old=findSet(set);old && old->live.load()){problem(5,set);return;}
 MaterialState* m=nullptr;
 for(auto& entry:materials){uint64_t zero=0;if(entry.state.compare_exchange_strong(zero,1)){m=&entry;break;}}
 if(!m){registryFull.store(1);problem(6,set);return;}
 m->material=material;m->set=set;m->pool=pool;m->slot=slot;m->creation=identity();
 m->bornEpoch=observationEpoch();m->bornThread=GetCurrentThreadId();m->bornTick=ticks();
 m->live.store(1,std::memory_order_relaxed);m->state.store(2,std::memory_order_release);
 Lock lock(m);if(!lock.ok){problem(2,set);return;}if(enabled())allocation(*m,false);
}
VkResult materialAllocateSets(VkDevice device,const VkDescriptorSetAllocateInfo* ai,VkDescriptorSet* out,uint64_t material){
 // objectAllocateSets executes the Vulkan operation once and observes every returned set.
 auto result=objectAllocateSets(device,ai,out);
 if(result==VK_SUCCESS && ai && out)for(uint32_t i=0;i<ai->descriptorSetCount;i++)
  ownershipAllocation(material,bits(out[i]),bits(ai->descriptorPool),i,result,true);
 return result;
}
void emitMaterialRetirement(MaterialState& m){
 auto r=owned(m,JR_DESC_FREE);r.data[0]=m.set;r.data[1]=m.pool;r.data[3]=VK_SUCCESS;r.data[4]=m.creation;
 r.data[5]=m.retired.epoch;r.data[6]=m.retired.thread;r.data[7]=m.retired.tick;r.data[8]=m.retired.returned;
 r.data[9]=1; // explicit operation-entry origin, not the record/export timestamp
 emit(r);m.retired.emitted=observationEpoch();
}
void retireMaterial(MaterialState& m,const RetirementOrigin& origin,uint64_t returned){
 if(enabled() && m.allocationEmitted!=observationEpoch())allocation(m,true);
 auto generic=objectResolve(8,m.set);uint64_t w[16]{};
 if(!generic || !objectRead(generic,w,8) || w[1]!=m.pool)problem(14,m.set);
 m.retired={origin.epoch,origin.thread,origin.tick,returned,generic,w[4],~0ull};
 m.live.store(0,std::memory_order_release);
 if(enabled())emitMaterialRetirement(m);
}
VkResult materialFreeSet(VkDevice device,VkDescriptorPool pool,const VkDescriptorSet* set,uint64_t material,uint64_t slot){
 const auto origin=retirementOrigin();
 auto result=::vkFreeDescriptorSets(device,pool,1,set);
 const auto returned=ticks();
 if(set){
  auto* m=findSet(bits(*set));Lock lock(m);
  if(!lock.ok)problem(m?2:1,bits(*set));
  else if(m->material!=material || m->slot!=slot || m->pool!=bits(pool) || !m->live.load())problem(3,bits(*set));
  else if(result==VK_SUCCESS)retireMaterial(*m,origin,returned);
  else if(enabled()){
   if(m->allocationEmitted!=observationEpoch())allocation(*m,true);
   auto r=owned(*m,JR_DESC_FREE);r.data[0]=bits(*set);r.data[1]=bits(pool);r.data[3]=uint64_t(int64_t(result));r.data[4]=m->creation;
   r.data[5]=origin.epoch;r.data[6]=origin.thread;r.data[7]=origin.tick;r.data[8]=returned;r.data[9]=1;emit(r);
  }
  if(result==VK_SUCCESS)objectRetireSet(bits(*set),bits(pool),&origin);
 }
 return result;
}
void materialPoolRetired(uint64_t pool,const RetirementOrigin& origin,uint64_t returned){
 for(auto& m:materials)if(m.state.load(std::memory_order_acquire)==2 && m.pool==pool && m.live.load()){
  Lock lock(&m);if(!lock.ok){problem(2,m.set);continue;}
  retireMaterial(m,origin,returned);
 }
}
VkResult materialResetPool(VkDevice device,VkDescriptorPool pool,VkDescriptorPoolResetFlags flags){
 const auto origin=retirementOrigin();
 auto result=::vkResetDescriptorPool(device,pool,flags);
 const auto returned=ticks();
 if(result==VK_SUCCESS){materialPoolRetired(bits(pool),origin,returned);objectRetirePool(bits(pool),&origin);}
 return result;
}
void materialDestroyPool(VkDevice device,VkDescriptorPool pool,const VkAllocationCallbacks* allocator){
 const auto origin=retirementOrigin();
 ::vkDestroyDescriptorPool(device,pool,allocator);
 const auto returned=ticks();
 materialPoolRetired(bits(pool),origin,returned);objectRetirePool(bits(pool),&origin);
}
uint64_t ownershipWrites(VkDevice device,uint32_t count,const VkWriteDescriptorSet* writes,
 uint64_t material,uint64_t slot,const void* ubo,uint64_t bytes,const uint64_t* textures,uint64_t branch) {
 if(count!=10 || !writes || !ubo || bytes!=368){problem(7,0);return 0;}
 auto* m=findSet(bits(writes[0].dstSet));Lock lock(m);
 if(!lock.ok){problem(m?2:1,bits(writes[0].dstSet));return 0;}
 if(!m->live.load() || m->material!=material || m->slot!=slot || m->pending){m->invalid=1;problem(8,m->set);return 0;}
 bool ok=true;uint32_t mask=0;uint64_t arguments[10][16]{};
 for(uint32_t i=0;i<count;i++){
  auto& w=writes[i];if(w.dstBinding>=10){ok=false;continue;}
  const auto binding=w.dstBinding;ok=ok && !(mask&(1u<<binding)) && bits(w.dstSet)==m->set &&
   w.descriptorCount==1 && w.dstArrayElement==0 && !w.pNext;mask|=1u<<binding;
  auto* q=arguments[binding];q[1]=branch;q[2]=bits(device);q[3]=m->set;q[4]=binding;
  q[5]=w.dstArrayElement;q[6]=w.descriptorType;q[7]=w.descriptorCount;
  if(binding==0) {
   ok=ok && w.descriptorType==VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER && w.pBufferInfo;
   if(w.pBufferInfo && w.descriptorCount==1){q[11]=bits(w.pBufferInfo->buffer);q[12]=w.pBufferInfo->offset;q[13]=w.pBufferInfo->range;
    ok=ok && q[11] && q[13]==368 && q[12]<=~0ull-368;}
  } else {
   ok=ok && w.descriptorType==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER && w.pImageInfo;
   if(w.pImageInfo && w.descriptorCount==1){q[8]=bits(w.pImageInfo->imageView);q[9]=bits(w.pImageInfo->sampler);q[10]=w.pImageInfo->imageLayout;
    ok=ok && q[8] && q[9];}
  }
  q[15]=textures?textures[binding]:0;
 }
 if(!ok || mask!=1023){m->invalid=1;problem(9,m->set);return 0;}
 m->call=identity();m->writeEpoch=observationEpoch();m->writeThread=GetCurrentThreadId();m->writeTick=ticks();
 m->device=bits(device);m->branch=branch;m->complete=0;m->pending=1;m->invalid=0;
 for(unsigned i=0;i<3;i++)m->buffer[i]=arguments[0][11+i];
 for(unsigned i=1;i<10;i++){m->images[i-1][0]=arguments[i][8];m->images[i-1][1]=arguments[i][9];m->images[i-1][2]=arguments[i][10];m->images[i-1][3]=arguments[i][15];}memcpy(m->ubo,ubo,sizeof(m->ubo));
 if(enabled())writeArguments(*m,false);
 return m->call;
}
void ownershipWriteComplete(uint64_t call,uint64_t material,uint64_t slot){
 if(!call){problem(10,material);return;}
 MaterialState* m=nullptr;
 // call is mutable under busy; lookup uses immutable material/slot first, then lock.
 for(size_t i=32;i>0;--i){auto& e=materials[i-1];
  if(e.state.load(std::memory_order_acquire)==2 && e.material==material && e.slot==slot && e.live.load()){m=&e;break;}}
 Lock lock(m);if(!lock.ok){problem(m?2:1,material);return;}
 if(m->call!=call || !m->pending || m->invalid){problem(11,m->set);return;}
 m->pending=0;m->complete=1;if(enabled())completion(*m,false);
}
void ownershipUse(uint64_t set){
 if(!enabled())return;
 if(preStartReject.load()){gap(60,13,preStartReject.load());return;}
 auto* m=findSet(set);if(!m){if(registryFull.load())problem(6,set);return;} // unrelated set namespace
 Lock lock(m);if(!lock.ok){problem(2,set);return;}
 if(!m->live.load()){
  if(m->allocationEmitted!=observationEpoch())allocation(*m,true);
  if(m->retired.emitted!=observationEpoch())emitMaterialRetirement(*m);
  problem(12,set);return;
 }
 if(m->invalid || !m->complete || m->pending){problem(12,set);return;}
 if(m->allocationEmitted!=observationEpoch())allocation(*m,true);
 if(m->writeEmitted!=observationEpoch()){writeArguments(*m,true);completion(*m,true);}
 objectUse(1,m->buffer[0]);
 for(auto& image:m->images)objectUse(3,image[0]);
}
}
