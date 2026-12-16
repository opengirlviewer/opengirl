#pragma once
#include "reflection_demand_api.h"
#include <array>
#include <cstring>
namespace rp977 {
struct DemandStore {
 RP977DemandHeader header{};
 std::array<RP977Demand,RP977_DEMAND_MAX_ROWS> rows{};
 uint64_t sequence=0;
 void clear(){header={};}
 void publish(RP977DemandHeader h,const RP977Demand* input) {
  h.size=sizeof(h);h.version=1;h.attempt=++sequence;
  if(h.rowCount>rows.size()){h.rowCount=uint32_t(rows.size());h.flags|=RP977_DEMAND_OVERFLOW;}
  if(h.flags&RP977_DEMAND_OVERFLOW)h.flags&=~RP977_DEMAND_COMPLETE;
  for(uint32_t i=0;i<h.rowCount;++i)rows[i]=input[i];
  header=h;
 }
 int copy(uint64_t epoch,uint64_t attempt,RP977DemandHeader* out,RP977Demand* dst,uint32_t capacity)const {
  if(!out||out->size!=sizeof(*out)||out->version!=1||!epoch||capacity>rows.size()||(capacity&&!dst))return RP977_BAD_INPUT;
  if(!header.attempt)return RP977_NOT_FOUND;
  if(epoch!=header.sceneEpoch||(attempt&&attempt!=header.attempt))return RP977_STALE;
  *out=header;
  if(capacity<header.rowCount)return RP977_CAPACITY;
  for(uint32_t i=0;i<header.rowCount;++i)dst[i]=rows[i];
  return RP977_OK;
 }
};
extern DemandStore demandStore; // existing registryMutex owns publication/copy
}
