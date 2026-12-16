#include "legacy_material_runtime.h"
#include "legacy_material.h"
#include "legacy_reference_index.h"
#include <array>
#include <chrono>
#include <condition_variable>
#include <deque>
#include <map>
#include <mutex>
#include <vector>
#include <cstring>
#include <cstdio>

// Transport workers own copied POD only. The mutex protects the inbox and
// immutable request copy; scene/renderer access occurs ONLY in pump (PIN_RENDER).
extern "C" void scene_set_legacy_material(const uint8_t*,const LegacyMaterialC*);
extern "C" void scene_remove_legacy_material(const uint8_t*);
namespace {
using Id=std::array<uint8_t,16>;
constexpr uint32_t PumpEventBudget=512;
constexpr size_t InboxCapacity=32768;
struct Event { Id id{};LegacyMaterialC value{};uint32_t flags=0; };
struct Runtime {
    std::mutex mutex;
    std::condition_variable changed;
    std::deque<Event> inbox;
    std::vector<Event> drain;
    std::vector<uint8_t> requests;
    uint64_t epoch=0,requestSerial=1;
    bool stopped=false,failed=false,failureResetAttempted=false;
    // PIN_RENDER state, inaccessible to transport consumers.
    uint64_t renderEpoch=UINT64_MAX;
    std::map<Id,LegacyMaterialC> definitions;
    Runtime(){drain.reserve(PumpEventBudget);requests.reserve(1600);}
};
// Called with the epoch mutex held. A failure permanently stops publication.
// Previously published definitions retire through the SAME bounded render path;
// no renderer work, join, pointer destruction or full-table drain occurs here.
uint32_t refuseLocked(Runtime& r,const char* why) {
    if(!r.failed) {
        r.failed=true;r.stopped=true;r.requests.clear();++r.requestSerial;
        std::fprintf(stderr,"[LEGACY-RUNTIME-DISABLED] %s; publication latched off, bounded retirement\n",why);
    }
    r.changed.notify_all();
    return 0;
}
void retireDefinitions(Runtime& r,uint32_t& budget) {
    while(budget&&!r.definitions.empty()) {
        const auto it=r.definitions.begin();
        scene_remove_legacy_material(it->first.data());
        r.definitions.erase(it);--budget;
    }
}
}
SCENE_API void* rich_material_create(void) {
    try{return new Runtime;}catch(...){return nullptr;}
}
SCENE_API void rich_material_stop(void* p) {
    if(!p)return;auto& r=*static_cast<Runtime*>(p);
    {std::lock_guard<std::mutex> lock(r.mutex);r.stopped=true;}
    r.changed.notify_all();
}
SCENE_API void rich_material_destroy(void* p) {delete static_cast<Runtime*>(p);}
SCENE_API void rich_material_epoch(void* p,uint64_t epoch) {
    if(!p)return;auto& r=*static_cast<Runtime*>(p);
    {std::lock_guard<std::mutex> lock(r.mutex);
     if(r.stopped||r.epoch==epoch)return;
     r.epoch=epoch;r.inbox.clear();r.requests.clear();++r.requestSerial;}
    r.changed.notify_all();
}
SCENE_API uint32_t rich_material_submit(void* p,uint64_t epoch,const uint8_t* id,const void* value,uint32_t flags) {
    if(!p||!id || ((flags&1)&&!value))return 0;
    auto& r=*static_cast<Runtime*>(p);
    Event e;std::memcpy(e.id.data(),id,16);e.flags=flags;
    if(flags&1){std::memcpy(&e.value,value,sizeof(e.value));if(!legacyMaterialValid(e.value))return 0;}
    std::unique_lock<std::mutex> lock(r.mutex);
    r.changed.wait(lock,[&]{return r.stopped||r.epoch!=epoch||r.inbox.size()<InboxCapacity;});
    if(r.stopped||r.epoch!=epoch)return 0;
    r.inbox.push_back(e);return 1;
}
SCENE_API uint32_t rich_material_requests(void* p,uint64_t epoch,uint64_t* serial,uint8_t* ids,uint32_t capacity) {
    if(!p||!serial||!ids||capacity<100)return UINT32_MAX;
    auto& r=*static_cast<Runtime*>(p);std::unique_lock<std::mutex> lock(r.mutex);
    r.changed.wait_for(lock,std::chrono::milliseconds(25),[&]{
        return r.stopped||r.epoch!=epoch||r.requestSerial!=*serial;});
    if(r.stopped||r.epoch!=epoch)return UINT32_MAX;
    *serial=r.requestSerial;
    if(!r.requests.empty())std::memcpy(ids,r.requests.data(),r.requests.size());
    return uint32_t(r.requests.size()/16);
}
SCENE_API uint32_t rich_material_pump(void* p,float x,float y,float z,uint32_t depth,uint64_t* stats) {
    if(stats)std::memset(stats,0,10*sizeof(uint64_t));
    if(!p)return 1;
    auto& r=*static_cast<Runtime*>(p);
    try {
        // Serialize epoch changes through publication, including retirement.
        // No old-epoch publication can occur after epoch() returns.
        std::unique_lock<std::mutex> epochLock(r.mutex);
        uint32_t budget=PumpEventBudget;
        r.drain.clear();
        if(r.failed) {
            retireDefinitions(r,budget);
            while(budget&&!r.inbox.empty()){r.inbox.pop_front();--budget;}
            if(r.definitions.empty()&&!r.failureResetAttempted) {
                r.failureResetAttempted=true;
                if(!scene_legacy_reference_cache(nullptr,0,1)) {
                    std::fprintf(stderr,"[LEGACY-RUNTIME-DISABLED] final reference reset refused; no retry\n");
                    return 0;
                }
            }
            return 1;
        }
        if(r.stopped)return 1;
        const uint64_t epoch=r.epoch;
        // Epoch removals share the publication budget. New definitions wait
        // until old ones have retired; an epoch switch never mixes publishers.
        if(epoch!=r.renderEpoch) {
            retireDefinitions(r,budget);
            if(!r.definitions.empty())return 1;
            if(!scene_legacy_reference_cache(nullptr,0,1))
                return refuseLocked(r,"reference reset refused");
            r.renderEpoch=epoch;
            if(!budget)return 1;
        }
        // Bounded FIFO extraction; no O(backlog) vector erase on every frame.
        while(budget&&!r.inbox.empty()) {
            r.drain.push_back(r.inbox.front());r.inbox.pop_front();--budget;
        }
        r.changed.notify_all();
        // PIN_SEQ: after scene publication, before material ready-fan/draw prep.
        for(const auto& e:r.drain) {
            LegacyRefs::CacheUpdate u{};u.id=e.id;u.flags=e.flags;
            if(e.flags&1) {
                r.definitions[e.id]=e.value;
                scene_set_legacy_material(e.id.data(),&e.value);
                std::memcpy(u.normal.data(),e.value.normal,16);
                std::memcpy(u.specular.data(),e.value.specular,16);
            }
            if(e.flags&2){r.definitions.erase(e.id);scene_remove_legacy_material(e.id.data());}
            if((e.flags&63) && !scene_legacy_reference_cache(&u,1,0))
                return refuseLocked(r,"reference update refused");
        }
        r.drain.clear();
        const void* delta=nullptr;uint64_t work[10]{};
        if(scene_legacy_reference_native(x,y,z,depth,&delta,work)==UINT32_MAX)
            return refuseLocked(r,"reference advance refused");
        if(stats)std::memcpy(stats,work,sizeof(work));
        uint8_t candidates[1600]{};
        const uint32_t n=scene_legacy_reference_candidates(candidates,100);
        if(n>100)return refuseLocked(r,"candidate bound refused");
        if(r.requests.size()!=n*16 || (n&&std::memcmp(r.requests.data(),candidates,n*16))) {
            r.requests.assign(candidates,candidates+n*16);++r.requestSerial;
            r.changed.notify_all();
        }
        return 1;
    } catch(const std::exception& e) {
        std::lock_guard<std::mutex> lock(r.mutex);
        return refuseLocked(r,e.what());
    } catch(...) {
        std::lock_guard<std::mutex> lock(r.mutex);
        return refuseLocked(r,"unknown native exception");
    }
}
