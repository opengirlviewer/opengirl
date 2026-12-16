#include "reflection_probe_api.h"
#include "reflection_probe_state.h"
#include <mutex>
#include "reflection_demand_store.h"
namespace rp977 {
State registry;
DemandStore demandStore;
std::mutex registryMutex;
}
extern "C" {
int32_t renderer_reflection_reset_v1(uint64_t epoch){
 std::lock_guard<std::mutex> lock(rp977::registryMutex); auto old=rp977::registry.epoch(); auto result=rp977::registry.reset(epoch); if(result==RP977_OK && old!=epoch)rp977::demandStore.clear();return result;
}
int32_t renderer_reflection_upsert_v1(const RP977Probe* p){
 if(!p)return RP977_BAD_INPUT;
 std::lock_guard<std::mutex> lock(rp977::registryMutex);return rp977::registry.upsert(*p);
}
int32_t renderer_reflection_remove_v1(const RP977Key* k){
 if(!k)return RP977_BAD_INPUT;
 std::lock_guard<std::mutex> lock(rp977::registryMutex);return rp977::registry.remove(*k);
}
int32_t renderer_reflection_commit_v1(const RP977Publication* p){
 if(!p)return RP977_BAD_INPUT;
 std::lock_guard<std::mutex> lock(rp977::registryMutex);return rp977::registry.commit(*p);
}
int32_t renderer_reflection_query_v1(const RP977Key* k,RP977Observation* out){
 if(!k||!out)return RP977_BAD_INPUT;
 std::lock_guard<std::mutex> lock(rp977::registryMutex);return rp977::registry.query(*k,*out);
}
}

extern "C" int32_t renderer_reflection_demand_snapshot_v1(uint64_t epoch,uint64_t attempt,RP977DemandHeader* h,RP977Demand* rows,uint32_t capacity){
 std::lock_guard<std::mutex> lock(rp977::registryMutex);
 if(epoch!=rp977::registry.epoch())return RP977_STALE;
 const auto& d=rp977::demandStore.header;
 if(d.attempt){
  bool current=false;
  for(const auto& e:rp977::registry.entries())
   if(e.occupied&&!e.retired&&e.committed&&e.source.objectGeneration==d.objectGeneration
      &&e.source.sourceRevision==d.sourceRevision&&std::memcmp(e.source.uuid,d.probeUUID,16)==0)current=true;
  if(!current)return RP977_STALE;
 }
 return rp977::demandStore.copy(epoch,attempt,h,rows,capacity);
}
