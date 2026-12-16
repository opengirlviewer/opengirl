#include "../shadow_demand_queue.h"
#include <cassert>
#include <cstdio>
#include <cstdint>
#include <future>
#include <chrono>
struct Key { uint64_t value=0; bool operator==(const Key& b) const {return value==b.value;} };
struct Hash { size_t operator()(const Key& k) const {return size_t(k.value);} };
int main() {
    ShadowDemandQueue<Key,Hash,2> q;
    uint32_t stats[3]{};
    assert(q.offer({101}) && !q.offer({101}) && q.offer({202}));
    assert(!q.offer({303}));
    q.stats(stats); assert(stats[0]==2 && stats[1]==2 && stats[2]==1);
    std::pair<Key,uint64_t> item;
    assert(q.tryPop(item) && item.first.value==101 && item.second==1);
    assert(q.tryPop(item) && item.first.value==202 && item.second==1);
    assert(!q.tryPop(item));
    q.stats(stats); assert(stats[0]==0 && stats[1]==2 && stats[2]==1);
    assert(q.rearmIfCurrent({101},1));
    assert(q.tryPop(item) && item.first.value==101);
    q.forget({101}); assert(!q.active({101},1)); assert(q.offer({101}));
    q.forget({101}); assert(!q.tryPop(item));
    q.clear(); assert(q.epoch()==2);
    assert(!q.rearmIfCurrent({101},1));
    assert(q.offer({303}));
    assert(q.tryPop(item) && item.first.value==303);
    assert(q.rearmIfCurrent({303},2,1000));
    assert(!q.tryPop(item));
    q.stats(stats); assert(stats[0]==1 && stats[1]==1 && stats[2]==0);
    // A blocked safe-FFI call must retire before renderer/DLL teardown.
    q.clear();
    auto blocked = std::async(std::launch::async,[&] {
        std::pair<Key,uint64_t> out;
        return q.waitPop(out);
    });
    assert(blocked.wait_for(std::chrono::milliseconds(10))==std::future_status::timeout);
    q.stop();
    assert(blocked.wait_for(std::chrono::seconds(1))==std::future_status::ready);
    assert(!blocked.get());
    assert(!q.offer({404}));
    q.start();
    assert(q.offer({505}));
    auto restarted = std::async(std::launch::async,[&] {
        std::pair<Key,uint64_t> out;
        const bool ok=q.waitPop(out);
        return ok && out.first.value==505 && out.second==q.epoch();
    });
    assert(restarted.wait_for(std::chrono::seconds(1))==std::future_status::ready);
    assert(restarted.get());
    std::puts("shadow_demand_queue_control PASS cap=2 dedup/rearm/epoch");
}
