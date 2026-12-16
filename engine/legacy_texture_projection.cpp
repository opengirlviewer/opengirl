#include "legacy_texture_projection.h"
#if defined(_WIN32)
#define RP_EXPORT extern "C" __declspec(dllexport)
#else
#define RP_EXPORT extern "C" __attribute__((visibility("default")))
#endif
using rich_projection::State;
using rich_projection::Row;
using rich_projection::UUID;
using rich_projection::Update;
using rich_projection::RawDemand;
using rich_projection::Status;
struct ProjectionHandle { State state;std::atomic<uint32_t> owners{1};ProjectionHandle(uint32_t r,uint32_t v,uint32_t p):state(r,v,p){} };
static State* state(void*p){return &static_cast<ProjectionHandle*>(p)->state;}
static void drop(void*p){auto*h=static_cast<ProjectionHandle*>(p);if(h->owners.fetch_sub(1,std::memory_order_acq_rel)==1)delete h;}
// The handle owns POD only. All state-changing calls except reader lease
// bookkeeping are PIN_RENDER; inputs are borrowed for this call and not saved.
RP_EXPORT void* rich_projection_create(uint32_t rows,uint32_t versions,uint32_t pending) noexcept {
 try{return new ProjectionHandle(rows,versions,pending);}catch(...){return nullptr;}
}
RP_EXPORT void rich_projection_destroy(void*p) noexcept {if(p)drop(p);}
RP_EXPORT uint32_t rich_projection_stage(void*p,uint64_t epoch,uint64_t gen,const void*data,uint32_t count) noexcept {
 if(!p||(count&&!data)||reinterpret_cast<uintptr_t>(data)%alignof(Update))return rich_projection::INVALID;
 return state(p)->stage(epoch,gen,static_cast<const Update*>(data),count);
}
RP_EXPORT uint32_t rich_projection_raw(void*p,uint64_t epoch,uint64_t gen,const void*data,uint32_t count) noexcept {
 if(!p||(count&&!data)||reinterpret_cast<uintptr_t>(data)%alignof(RawDemand))return rich_projection::INVALID;
 return state(p)->stageRaw(epoch,gen,static_cast<const RawDemand*>(data),count);
}
RP_EXPORT uint32_t rich_projection_prepare(void*p,uint32_t*slot,uint64_t*token) noexcept {
 if(!p||!slot||!token)return rich_projection::INVALID;
 auto rc=state(p)->prepare(*slot,*token);if(rc==rich_projection::OK)static_cast<ProjectionHandle*>(p)->owners.fetch_add(1,std::memory_order_relaxed);return rc;
}
RP_EXPORT uint32_t rich_projection_finish(void*p,uint32_t slot,uint64_t token,uint32_t accepted) noexcept {
 if(!p||accepted>1)return rich_projection::INVALID;
 return state(p)->finish(slot,token,accepted!=0);
}
RP_EXPORT uint32_t rich_projection_acquire(void*p,uint32_t slot,uint64_t token) noexcept {
 if(!p||!state(p)->retain(slot,token))return 0;static_cast<ProjectionHandle*>(p)->owners.fetch_add(1,std::memory_order_relaxed);return 1;
}
RP_EXPORT uint32_t rich_projection_release(void*p,uint32_t slot,uint64_t token) noexcept {
 if(!p||!state(p)->release(slot,token))return 0;drop(p);return 1;
}
RP_EXPORT uint32_t rich_projection_reconcile(void*p,uint32_t slot,uint64_t token,uint32_t first,uint32_t last) noexcept {
 if(!p)return rich_projection::INVALID;
 return state(p)->reconcile(slot,token,first,last);
}
RP_EXPORT uint32_t rich_projection_lookup(void*p,uint32_t slot,uint64_t token,const uint8_t*uuid,float*values,uint32_t*flags,uint64_t*identity) noexcept {
 if(!p||!uuid||!values||!flags||!identity)return 0;
 UUID key{};std::memcpy(key.b,uuid,16);Row row{};
 if(!state(p)->find(slot,token,key,row))return 0;
 values[0]=row.d;values[1]=row.r;values[2]=row.ld;values[3]=row.lr;
 *flags=row.flags;*identity=row.lifetime;return 1;
}
RP_EXPORT uint32_t rich_projection_queue_at(void*p,uint32_t slot,uint64_t token,uint32_t rank,uint8_t*uuid) noexcept {
 if(!p||!uuid)return 0;Row row{};
 if(!state(p)->nth(slot,token,rank,row))return 0;
 std::memcpy(uuid,row.id.b,16);return 1;
}
RP_EXPORT uint32_t rich_projection_queue_size(void*p,uint32_t slot,uint64_t token) noexcept {
 return p?state(p)->queueSize(slot,token):0;
}
RP_EXPORT uint32_t rich_projection_legacy_size(void*p,uint32_t slot,uint64_t token) noexcept {
 return p?state(p)->legacySize(slot,token):0;
}
RP_EXPORT uint32_t rich_projection_counters(void*p,uint64_t*values,uint32_t count) noexcept {
 if(!p||!values||count!=11)return 0;auto s=state(p)->counters();
 values[0]=s.steps;values[1]=s.publications;values[2]=s.holds;values[3]=s.episodes;values[4]=s.leaseWaitNs;
 // Native no-allocation is independently checked by the CPU allocation hook.
 // This is not a claim to intercept arbitrary application's allocators.
 values[5]=s.rowsChanged;values[6]=s.pagesCopied;values[7]=s.pending;values[8]=s.epoch;values[9]=s.generation;values[10]=0;
 return 1;
}
RP_EXPORT uint32_t rich_projection_migrate(void*old,void*next,uint64_t epoch,uint64_t generation) noexcept {
 return old&&next&&old!=next&&state(old)->migrateTo(*state(next),epoch,generation);
}

RP_EXPORT uint32_t rich_projection_member_at(void*p,uint32_t slot,uint64_t token,uint32_t ordinal,uint8_t*uuid) noexcept {
 if(!p||!uuid)return 0;UUID id{};if(!state(p)->memberAt(slot,token,ordinal,id))return 0;std::memcpy(uuid,id.b,16);return 1;
}
RP_EXPORT uint32_t rich_projection_metadata(void*p,uint32_t slot,uint64_t token,uint64_t*values,uint32_t count) noexcept {
 return p&&count==6&&state(p)->metadata(slot,token,values);
}
RP_EXPORT uint32_t rich_projection_distances(void*p,uint32_t slot,uint64_t token,const uint8_t**ids,const float**values,uint32_t*count) noexcept {
 if(!p||!ids||!values||!count)return 0;const UUID*uuids=nullptr;
 if(!state(p)->distances(slot,token,uuids,*values,*count))return 0;
 *ids=reinterpret_cast<const uint8_t*>(uuids);return 1;
}
