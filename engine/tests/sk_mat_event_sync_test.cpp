#include "draw_builder.h"
#include <windows.h>
#include <array>
#include <atomic>
#include <thread>
#include <vector>
#include <stdexcept>
#include <cstdio>
#include <cstring>

static void require(bool ok,const char* why) { if(!ok)throw std::runtime_error(why); }
template<class T> static T proc(HMODULE dll,const char* name) {
    auto p=GetProcAddress(dll,name); require(p!=nullptr,name); return reinterpret_cast<T>(p);
}
static bool conserved(const SkMatEventStats_C& s) {
    return s.rawPublished==s.distinctInserted+s.coalescedDuplicates+s.suppressedZero+s.suppressedAfterOverflow
        && s.inboxPending+s.drainedDistinct+s.overflowDiscarded==s.distinctInserted;
}
int main(int argc,char** argv) {
    try {
        require(argc>=3,"usage: selftest absolute-DLL dependency-directory [--negctl|--serial]");
        const bool neg=argc>3 && std::strcmp(argv[3],"--negctl")==0;
        const bool serial=argc>3 && std::strcmp(argv[3],"--serial")==0;
        SetDllDirectoryA(argv[2]);
        auto dll=LoadLibraryA(argv[1]); require(dll!=nullptr,"LoadLibrary failed");
        const auto insert=proc<decltype(&scene_insert)>(dll,"scene_insert");
        const auto publish=proc<decltype(&engine_sk_material_asset_event)>(dll,"engine_sk_material_asset_event");
        const auto prepare=proc<decltype(&engine_sk_prepare_material_events)>(dll,"engine_sk_prepare_material_events");
        const auto stats=proc<decltype(&engine_sk_material_event_stats)>(dll,"engine_sk_material_event_stats");
        constexpr uint32_t count=64;
        std::array<std::array<uint8_t,16>,count> keys{};
        for(uint32_t i=0;i<count;++i) {
            // The production conservative owner index uses the first 64 UUID
            // bits. Distinct fixture keys must differ inside that prefix.
            auto& key=keys[i];key[0]=0xa5;key[7]=key[15]=uint8_t(i+1);
            CSceneObject o{};o.localId=1000+i;o.pcode=9;o.hasMeshID=1;
            o.rotW=1;o.scaleX=o.scaleY=o.scaleZ=1;
            std::memcpy(o.fullId,key.data(),16);std::memcpy(o.meshID,key.data(),16);
            insert(&o);
        }
        for(uint32_t i=0;i<count;++i) {
            // Perturb the actual published key, so the production scene fan
            // loses one required owner. The expected fixture stays unchanged.
            const auto& key=keys[neg && i==count-1 ? 0 : i];
            publish(SKMA_MESH_FALLBACK,key.data(),SKMR_FALLBACK_UPSERT);
            publish(SKMA_MESH_FALLBACK,key.data(),SKMR_FALLBACK_REMOVE);
        }
        const auto owners=prepare();
        SkMatEventStats_C s{};stats(&s);
        const bool fixture=owners==count && s.rawPublished==count*2
            && s.distinctInserted==count && s.coalescedDuplicates==count
            && s.drainedDistinct==count && s.inboxPending==0 && conserved(s);
        if(neg) {
            require(!fixture && owners==count-1,"published-key NEGCTL escaped the owner oracle");
            std::puts("SK-MAT-EVENT NEGCTL PASS: actual published key changed, production owner fan 63/64 detected");
            return 0;
        }
        require(fixture,"production coalescing/owner fixture differs");
        constexpr uint32_t producers=4, each=20000;
        std::atomic<uint32_t> done{0};std::vector<std::thread> threads;
        bool coherent=true;uint64_t drains=0;
        auto produce=[&](uint32_t p) {
            for(uint32_t i=0;i<each;++i)
                publish(SKMA_MESH_FALLBACK,keys[(i*17+p)%count].data(),SKMR_FALLBACK_UPSERT);
            done.fetch_add(1,std::memory_order_release);
        };
        if(serial) {
            for(uint32_t p=0;p<producers;++p){produce(p);prepare();++drains;}
        } else {
            for(uint32_t p=0;p<producers;++p)threads.emplace_back(produce,p);
            while(done.load(std::memory_order_acquire)!=producers) {
                prepare();++drains;stats(&s);coherent &= conserved(s);
                std::this_thread::yield();
            }
            for(auto& t:threads)t.join();
        }
        require(prepare()==count,"staged owner union lost a producer");stats(&s);
        require(coherent && conserved(s) && s.inboxPending==0 && s.overflowCount==0
            && s.rawPublished==count*2+producers*each,"publish/drain conservation failed");
        std::printf("SK-MAT-EVENT PASS: production DLL, %u owners, %llu publications, %llu drains, mode=%s, exact fixture/coalescing and coherent conservation\n",
            count,(unsigned long long)s.rawPublished,(unsigned long long)drains,serial?"serial-optout":"4 concurrent publishers");
        // Process exit owns DLL lifetime; no worker or callback survives it.
        return 0;
    } catch(const std::exception& e) {std::fprintf(stderr,"SK-MAT-EVENT FAIL: %s\n",e.what());return 1;}
}
