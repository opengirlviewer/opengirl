#include "joint_transform.h"
#include <algorithm>
namespace {
struct Transform { uint64_t index=0,owner=0,write=0,source=0,destination=0; bool live=false; };
struct Slot { std::atomic_flag busy=ATOMIC_FLAG_INIT; uint64_t epoch=0;Transform values[16]{}; };
Slot slots[2];
static_assert(sizeof(slots)<=2048,"fixed selected transform metadata");
struct Lock {Slot* p=nullptr;bool ok=false;explicit Lock(uint64_t slot) {
 if(slot>=2){jr::gap(61,1,slot);return;}p=&slots[slot];
 ok=!p->busy.test_and_set(std::memory_order_acquire);if(!ok){jr::gap(61,2,slot);return;}
 if(p->epoch!=jr::observationEpoch()){p->epoch=jr::observationEpoch();for(auto& v:p->values)v={};}
 }~Lock(){if(ok)p->busy.clear(std::memory_order_release);}
};
JRRecord event(uint64_t type){auto r=jr::record(jr::OWNERSHIP);r.data[0]=2;r.data[1]=type;return r;}
}
namespace jr {
uint64_t transformStorageBytes(){return sizeof(slots);}
void transformOwner(JRRecord r,uint64_t source,uint64_t destination,uint64_t bytes,bool staged){
 r.data[2]=2;r.data[28]=source;r.data[29]=destination;r.data[30]=bytes;r.data[31]=staged;
 auto owner=emit(r);
 if(!(r.valid&JR_V_SLOT)||r.slot>=2){gap(61,1,r.slot);return;}
 Lock lock(r.slot);if(!lock.ok)return;
 auto index=r.data[1];Transform* old=nullptr;
 for(auto& v:lock.p->values)if(v.live && v.index==index){old=&v;break;}
 bool selected=(r.valid&JR_V_OWNER) && ((r.data[3]>=300001 && r.data[3]<=300003) || r.data[3]==310001 || r.data[3]==310002);
 if(!selected){if(old)old->live=false;return;}
 if(!source || !destination || index>=bytes/64){gap(61,3,index);return;}
 if(!old)for(auto& v:lock.p->values)if(!v.live){old=&v;break;}
 if(!old){gap(61,4,index);return;}
 // The existing actual matrix-write record has sufficient unused payload.
 // Its own ordinal is the write identity; no second physical record is necessary.
 *old={index,owner,owner,source,destination,true};
}
void transformWrite(uint64_t slot,uint64_t source,uint64_t destination,uint64_t index,const void* bytes,uint64_t reason){
 if(!enabled())return;Lock lock(slot);if(!lock.ok)return;
 for(auto& v:lock.p->values)if(v.live && v.index==index){
  if(reason==3){v.live=false;gap(61,12,index);return;}
  auto r=event(1);r.slot=slot;r.valid|=JR_V_SLOT;r.data[2]=v.owner;r.data[3]=source;r.data[4]=destination;
  r.data[5]=index*64;r.data[6]=64;r.data[7]=2;r.data[8]=reason;
  if(!bytes || v.source!=source || v.destination!=destination){gap(61,5,index);v.live=false;return;}
  memcpy(&r.data[9],bytes,64);v.write=emit(r);return;
 }
}
void transformCopy(uint64_t slot,uint64_t from,uint64_t source,uint64_t destination,uint64_t deviceDestination,uint64_t bytes,const void* data){
 if(!enabled())return;if(slot==from){gap(61,6,slot);return;}
 Lock a(slot);if(!a.ok)return;Lock b(from);if(!b.ok)return;
 if(!source||!destination||!deviceDestination||!data||bytes%64){gap(61,7,bytes);return;}
 // Overwrite means old destination membership cannot survive without source membership.
 for(auto& v:a.p->values)if(v.live && v.index<bytes/64)v.live=false;
 for(auto& v:b.p->values)if(v.live && v.index<bytes/64){
  if(v.source!=source){gap(61,8,source);continue;}
  Transform* dst=nullptr;for(auto& w:a.p->values)if(!w.live){dst=&w;break;}
  if(!dst){gap(61,4,v.index);return;}
  auto r=event(2);r.slot=slot;r.valid|=JR_V_SLOT;r.data[2]=v.owner;r.data[3]=v.write;
  r.data[4]=from;r.data[5]=source;r.data[6]=destination;r.data[7]=v.index*64;r.data[8]=bytes;
  memcpy(&r.data[9],static_cast<const char*>(data)+v.index*64,64);
  r.data[17]=deviceDestination;auto ord=emit(r);*dst={v.index,v.owner,ord,destination,deviceDestination,true};
 }
}
void transformUpload(VkCommandBuffer cmd,uint64_t slot,uint64_t source,uint64_t destination,uint64_t bytes,const void* data,bool staged){
 if(!enabled())return;Lock lock(slot);if(!lock.ok)return;
 if(!source||!destination||!data||bytes%64){gap(61,9,bytes);return;}
 for(auto& v:lock.p->values)if(v.live && v.index<bytes/64){
  if(v.source!=source || (v.destination && v.destination!=destination)){gap(61,10,v.index);continue;}
  auto r=event(3);r.slot=slot;r.valid|=JR_V_SLOT;r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(!r.commandGeneration){gap(61,11,r.command);continue;}r.valid|=JR_V_COMMAND;
  r.data[2]=v.owner;r.data[3]=v.write;r.data[4]=source;r.data[5]=destination;r.data[6]=0;r.data[7]=0;
  r.data[8]=bytes;r.data[9]=v.index*64;r.data[10]=staged;memcpy(&r.data[11],static_cast<const char*>(data)+v.index*64,64);
  emit(r);v.destination=destination;
 }
}
void transformHashUpload(VkCommandBuffer cmd,uint64_t slot,uint64_t source,uint64_t destination,uint64_t bytes,const void* data,bool staged){
 if(!enabled())return;Lock lock(slot);if(!lock.ok)return;
 if(!source||!destination||!data||bytes%4 || (!staged && source!=destination)){gap(61,13,bytes);return;}
 for(const auto& v:lock.p->values)if(v.live){
  if(v.index>=bytes/4){gap(61,14,v.index);continue;}
  auto r=event(27);r.slot=slot;r.valid|=JR_V_SLOT;r.command=bits(cmd);r.commandGeneration=generation(r.command);
  if(!r.commandGeneration){gap(61,11,r.command);continue;}r.valid|=JR_V_COMMAND;
  r.data[2]=v.owner;r.data[3]=v.write;r.data[4]=source;r.data[5]=destination;
  r.data[6]=bytes;r.data[7]=v.index;r.data[8]=v.index*4;r.data[9]=staged;
  uint32_t value=0;memcpy(&value,static_cast<const char*>(data)+v.index*4,4);
  r.data[10]=value;r.data[11]=9;r.data[12]=4;emit(r);
 }
}
void transformBarrier(VkCommandBuffer cmd,VkPipelineStageFlags src,VkPipelineStageFlags dst,const VkMemoryBarrier& mb){
 if(!enabled())return;auto r=event(4);r.command=bits(cmd);r.commandGeneration=generation(r.command);
 if(!r.commandGeneration){gap(61,11,r.command);return;}r.valid|=JR_V_COMMAND;
 r.data[2]=src;r.data[3]=dst;r.data[4]=mb.srcAccessMask;r.data[5]=mb.dstAccessMask;emit(r);
}
}
