#pragma once
#include "reflection_probe_api.h"
#include <array>
#include <cstring>
#include <cmath>
namespace rp977 {
constexpr unsigned MaxSources=16;
struct Ticket {
 uint64_t epoch=0, serial=0, publication=0;
 unsigned slot=0;
 uint64_t animationLife=0,animationPhase=0,admittedNs=0;
 RP977Probe source{};
};
struct Entry {
 bool occupied=false, retired=false, committed=false;
 RP977Probe source{};
 uint64_t animationLife=0,animationPhase=0,readyAnimationPhase=0,lastAnimationNs=0;
 bool animationEver=false;
 uint64_t readyGeneration=0, readyScene=0, readyMaterial=0, readyEnvironment=0;
 uint32_t state=RP977_PENDING, status=RP977_NOT_READY, faceMask=0;
};
class State {
 std::array<Entry,MaxSources> entries_{};
 uint64_t epoch_=0, serial_=0, nextReady_=0;
 RP977Publication publication_{};
 bool active_=false;
 Ticket ticket_{};
 static bool sameUUID(const uint8_t* a,const uint8_t* b){return std::memcmp(a,b,16)==0;}
 static bool uuidValid(const uint8_t* a){uint8_t u=0;for(unsigned i=0;i<16;++i)u|=a[i];return u!=0;}
 static bool reservedZero(const RP977Probe& p){
  for(auto x:p.reservedBytes)if(x)return false;
  for(auto x:p.reserved)if(x)return false;
  return true;
 }
 int find(const uint8_t* uuid)const {for(unsigned i=0;i<MaxSources;++i)if(entries_[i].occupied&&sameUUID(uuid,entries_[i].source.uuid))return int(i);return -1;}
 bool keyValid(const RP977Key& k)const {return k.size==sizeof(k)&&k.version==1&&k.sceneEpoch==epoch_&&k.objectGeneration&&uuidValid(k.uuid);}
 void cancel(unsigned i){if(active_&&ticket_.slot==i)active_=false;}
public:
 uint64_t epoch()const{return epoch_;}
 const std::array<Entry,MaxSources>& entries()const{return entries_;}
 int reset(uint64_t e){
  if(!e)return RP977_BAD_INPUT;
  if(e<epoch_)return RP977_STALE;
  if(e==epoch_)return RP977_OK;
  entries_={};epoch_=e;publication_={};active_=false;++serial_;return RP977_OK;
 }
 int upsert(const RP977Probe& p){
  if(p.size!=sizeof(p)||p.version!=1||!p.sceneEpoch||!p.objectGeneration||!p.sourceRevision||
     !p.localID||!uuidValid(p.uuid)||!reservedZero(p)||!std::isfinite(p.radius)||p.radius<=0.1f)return RP977_BAD_INPUT;
  for(float x:p.centerEngine)if(!std::isfinite(x))return RP977_BAD_INPUT;
  if(p.sceneEpoch!=epoch_)return RP977_STALE;
  if(p.shape!=RP977_STATIC_SPHERE)return RP977_UNSUPPORTED;
  for(auto x:p.rawParams)if(x)return RP977_UNSUPPORTED;
  int i=find(p.uuid);
  for(unsigned j=0;j<MaxSources;++j)
   if(entries_[j].occupied&&!entries_[j].retired&&int(j)!=i&&entries_[j].source.localID==p.localID)return RP977_STALE;
  if(i<0){
   for(unsigned j=0;j<MaxSources;++j)if(!entries_[j].occupied){i=int(j);break;}
   if(i<0)return RP977_CAPACITY;
  }else{
   const Entry& e=entries_[i];
   if(p.objectGeneration<e.source.objectGeneration)return RP977_STALE;
   if(p.objectGeneration==e.source.objectGeneration){
    if(e.retired||p.sourceRevision<e.source.sourceRevision)return RP977_STALE;
    if(p.sourceRevision==e.source.sourceRevision)
     return std::memcmp(&p,&e.source,sizeof(p))==0?RP977_OK:RP977_STALE;
   }else if(!e.retired)return RP977_STALE;
  }
  Entry& e=entries_[i];
  bool compatible=e.occupied&&!e.retired&&p.objectGeneration==e.source.objectGeneration&&
    p.localID==e.source.localID&&p.radius==e.source.radius&&
    std::memcmp(p.centerEngine,e.source.centerEngine,sizeof(p.centerEngine))==0;
  cancel(unsigned(i));
  if(!compatible)e={};
  e.occupied=true;e.retired=false;e.committed=false;e.source=p;
  e.state=RP977_PENDING;e.status=RP977_NOT_READY;e.faceMask=0;
  return RP977_OK;
 }
 int remove(const RP977Key& k){
  if(!keyValid(k))return RP977_STALE;
  int i=find(k.uuid);if(i<0)return RP977_NOT_FOUND;
  Entry& e=entries_[i];if(e.source.objectGeneration!=k.objectGeneration)return RP977_STALE;
  if(e.retired)return RP977_OK;
  cancel(unsigned(i));e.retired=true;e.committed=false;e.readyGeneration=0;
  e.state=RP977_RETIRED;e.status=RP977_NOT_READY;return RP977_OK;
 }
 int commit(const RP977Publication& p){
  if(p.size!=sizeof(p)||p.version!=1||!p.publication)return RP977_BAD_INPUT;
  if(p.sceneEpoch!=epoch_)return RP977_STALE;
  if(p.publication<publication_.publication||p.sceneRevision<publication_.sceneRevision||
     p.materialRevision<publication_.materialRevision||p.environmentRevision<publication_.environmentRevision)return RP977_STALE;
  if(p.publication==publication_.publication)return std::memcmp(&p,&publication_,sizeof(p))==0?RP977_OK:RP977_STALE;
  // Validate the whole staged set before making any source eligible.
  for(const auto& e:entries_)if(e.occupied&&!e.retired)
   if(e.source.sceneRevision!=p.sceneRevision||e.source.materialRevision!=p.materialRevision||
      e.source.environmentRevision!=p.environmentRevision)return RP977_NOT_READY;
  publication_=p;
  for(auto& e:entries_)if(e.occupied&&!e.retired)e.committed=true;
  return RP977_OK;
 }
 // Native resource readiness changes do not invent app source revisions.
 // Keep the last compatible completed resource while scheduling a new capture.
 void nativeRefresh(){
  active_=false;++serial_;
  for(auto& e:entries_)if(e.occupied&&!e.retired&&e.committed){
   e.state=RP977_PENDING;e.status=RP977_NOT_READY;e.faceMask=0;
  }
 }

 // Caller-owned observation, under registryMutex. Phase changes coalesce without
 // cancelling an admitted immutable capture. Lifetime changes withdraw old input.
 void observeAnimation(unsigned slot,uint64_t life,uint64_t phase) {
  if(slot>=MaxSources)return;
  auto& e=entries_[slot];if(!e.occupied||e.retired||!e.committed)return;
  if(e.animationLife!=life) {
   cancel(slot);e.readyGeneration=0;e.readyAnimationPhase=0;
   e.state=RP977_PENDING;e.status=RP977_NOT_READY;e.faceMask=0;
  } else if(e.animationPhase!=phase && !(active_&&ticket_.slot==slot)) {
   e.state=RP977_PENDING;e.status=RP977_NOT_READY;e.faceMask=0;
  }
  e.animationLife=life;e.animationPhase=phase;e.animationEver=e.animationEver||life!=0;
 }
 bool begin(unsigned slot,Ticket& t,uint64_t nowNs=0){
  if(active_||slot>=MaxSources)return false;
  auto& e=entries_[slot];
  if(!e.occupied||e.retired||!e.committed||e.state!=RP977_PENDING)return false;

  if(e.animationEver && e.lastAnimationNs &&
     (nowNs<e.lastAnimationNs || nowNs-e.lastAnimationNs<500000000ull))return false;
  ticket_={};ticket_.epoch=epoch_;ticket_.serial=++serial_;
  ticket_.publication=publication_.publication;ticket_.slot=slot;ticket_.source=e.source;
  ticket_.animationLife=e.animationLife;ticket_.animationPhase=e.animationPhase;
  ticket_.admittedNs=nowNs;
  if(e.animationEver)e.lastAnimationNs=nowNs;
  t=ticket_;active_=true;
  e.state=RP977_CAPTURING;e.faceMask=0;e.status=RP977_NOT_READY;return true;
 }
 bool current(const Ticket& t)const {
  return active_&&t.epoch==epoch_&&t.serial==ticket_.serial&&t.slot==ticket_.slot&&
   std::memcmp(&t.source,&entries_[t.slot].source,sizeof(t.source))==0&&
   entries_[t.slot].committed&&!entries_[t.slot].retired;
 }
 bool face(const Ticket& t,unsigned face){
  if(!current(t)||face>=6)return false;
  auto& e=entries_[t.slot];if(e.faceMask&(1u<<face))return false;
  e.faceMask|=1u<<face;if(e.faceMask==63)e.state=RP977_FILTERING;return true;
 }
 bool complete(const Ticket& t,bool filtered,bool successfulFence){
  if(!current(t)||entries_[t.slot].faceMask!=63||!filtered||!successfulFence)return false;
  auto& e=entries_[t.slot];e.readyGeneration=++nextReady_;
  e.readyScene=t.source.sceneRevision;e.readyMaterial=t.source.materialRevision;e.readyEnvironment=t.source.environmentRevision;

  e.readyAnimationPhase=t.animationPhase;
  const bool newer=e.animationPhase!=t.animationPhase;
  e.state=newer?RP977_PENDING:RP977_READY;e.status=newer?RP977_NOT_READY:RP977_OK;
  active_=false;return true;
 }
 void fail(const Ticket& t,uint32_t status){
  if(!current(t))return;
  auto& e=entries_[t.slot];e.state=RP977_UNAVAILABLE;e.status=status;active_=false;
 }
 int query(const RP977Key& k,RP977Observation& o)const{
  if(o.size!=sizeof(o)||o.version!=1)return RP977_BAD_INPUT;
  if(!keyValid(k))return RP977_STALE;
  int i=find(k.uuid);if(i<0)return RP977_NOT_FOUND;
  const auto& e=entries_[i];if(e.source.objectGeneration!=k.objectGeneration)return RP977_STALE;
  o={};o.size=sizeof(o);o.version=1;o.sceneEpoch=epoch_;o.objectGeneration=e.source.objectGeneration;
  o.sourceRevision=e.source.sourceRevision;o.readyGeneration=e.readyGeneration;
  o.capturedSceneRevision=e.readyScene;o.capturedMaterialRevision=e.readyMaterial;o.capturedEnvironmentRevision=e.readyEnvironment;
  o.state=e.state;o.status=e.status;o.faceMask=e.faceMask;o.publication=publication_.publication;return RP977_OK;
 }
};
}
