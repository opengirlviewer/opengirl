#include "skin_combined_plan.h"
#include <map>
#include <tuple>
#include <stdexcept>
#include <cstdio>
#include <cstring>

static void require(bool b, const char* reason) { if (!b) throw std::runtime_error(reason); }
struct SkinCombinedPlanTestAccess {
    static void wrap(SkinCombinedPlan& p) { p._epoch = UINT32_MAX; p._previousValid = false; }
    static uint32_t bucket(const SkinCombinedPlan::Draw& d) { return SkinCombinedPlan::hash(d) & (SkinCombinedPlan::TableCap-1); }
};
struct Reference {
    std::vector<uint32_t> offsets = std::vector<uint32_t>(SkinCombinedPlan::DrawCap, UINT32_MAX);
    std::vector<SkinCombinedPlan::Pair> pairs;
    uint32_t matrices=0, fallback=0;
    uint64_t requested=0;
    size_t distinct=0;
    Reference(const std::vector<SkinCombinedPlan::Draw>& draws, uint32_t capacity) {
        std::map<std::tuple<uint32_t,uint32_t,uint32_t>,uint32_t> seen;
        for (const auto& d:draws) {
            if (d.instance>=SkinCombinedPlan::DrawCap || d.inverseBind==UINT32_MAX || !d.count) continue;
            auto [it,inserted]=seen.emplace(std::make_tuple(d.joint,d.inverseBind,d.count),UINT32_MAX);
            if (inserted) {
                requested+=d.count;
                if (uint64_t(matrices)+d.count<=capacity && pairs.size()<SkinCombinedPlan::PairCap) {
                    it->second=matrices;
                    pairs.push_back({d.joint,d.inverseBind,matrices,d.count}); matrices+=d.count;
                }
            }
            offsets[d.instance]=it->second;
            if (it->second==UINT32_MAX) ++fallback;
        }
        distinct=seen.size();
    }
};
static bool same(const SkinCombinedPlan& p,const Reference& r) {
    return p.offsets==r.offsets && p.pairs.size()==r.pairs.size() &&
        (p.pairs.empty() || std::memcmp(p.pairs.data(),r.pairs.data(),p.pairs.size()*sizeof(p.pairs[0]))==0) &&
        p.matrices==r.matrices && p.fallback==r.fallback && p.distinct==r.distinct && p.requested==r.requested;
}
static void check(SkinCombinedPlan& p,const std::vector<SkinCombinedPlan::Draw>& ds,uint32_t cap) {
    p.begin();for(const auto& d:ds)p.gather(d.instance,d.joint,d.inverseBind,d.count);p.finish();
    Reference r(ds,cap);require(same(p,r),"independent ordered-map reference differs");
}
int main() {
    try {
        using P=SkinCombinedPlan;using D=P::Draw;
        std::vector<D> ds{{0,1,2,3},{1,1,2,3},{2,1,2,4},{3,1,3,3},{4,2,2,3},
                          {5,1,UINT32_MAX,2},{6,1,2,0},{P::DrawCap,1,2,2},
                          {0,9,8,5},{7,1,2,3},{8,44,55,UINT32_MAX},{9,44,55,UINT32_MAX}};
        P small(12);check(small,ds,12);
        check(small,ds,12);require(small.lastReused && small.reuseHits==1,"unchanged plan not reused");
        SkinCombinedPlanTestAccess::wrap(small);check(small,ds,12);
        require(!small.lastReused,"epoch-wrap rebuild not exercised");
        P none(0);check(none,ds,0);
        check(none,ds,0);require(none.lastReused,"zero-capacity fallback reuse unexercised");
        P uncached(12,false);check(uncached,ds,12);check(uncached,ds,12);
        require(!uncached.lastReused && uncached.reuseHits==0 && uncached.rebuilds==2,"opt-out did not rebuild");
        // Full ordered pair keys own validity; destinations are always scattered.
        std::vector<D> changing{{2,10,20,3},{4,10,20,3},{6,40,50,4}};
        P reuse(12);
        auto changed=[&] {
            check(reuse,changing,12);require(!reuse.lastReused,"changed plan reused");
            check(reuse,changing,12);require(reuse.lastReused,"identical plan rebuilt");
        };
        changed();changing[0].instance=3;check(reuse,changing,12);
        require(reuse.lastReused && reuse.remapHits==1 && reuse.offsets[2]==UINT32_MAX,
                "destination remap failed or old destination survived");
        changing[2].instance=3;check(reuse,changing,12);
        require(reuse.lastReused && reuse.offsets[3]==3 && reuse.offsets[6]==UINT32_MAX,
                "duplicate destination did not retain last input value");
        changing[2].instance=6;check(reuse,changing,12);
        require(reuse.lastReused && reuse.offsets[3]==0 && reuse.offsets[6]==3,
                "duplicate destination separation lost per-input offsets");
        changing[0].joint=11;changed();
        changing[0].inverseBind=21;changed();changing[0].count=4;changed();
        std::swap(changing[0],changing[2]);changed();changing.pop_back();changed();
        changing.push_back({8,100,200,12});changed();changing.clear();changed();
        P large;uint32_t seed=20260910;
        auto random=[&]{seed^=seed<<13;seed^=seed>>17;seed^=seed<<5;return seed;};
        for (uint32_t frame=0;frame<40;++frame) {
            ds.clear();
            for(uint32_t i=0;i<20000;++i) {
                const uint32_t key=random()%12000;
                ds.push_back({i,key*127,key*199,(key%175)+1});
            }
            check(large,ds,P::MatrixCap);
        }
        // Pair cap, matrix cap, repeated overflow keys and maximum draw index.
        ds.clear();for(uint32_t i=0;i<P::DrawCap;++i)ds.push_back({i,i*3,i*7,1});
        check(large,ds,P::MatrixCap);require(large.pairs.size()==P::PairCap,"pair cap unexercised");
        ds={{0,1,1,P::MatrixCap},{1,2,2,1},{2,2,2,1},{P::DrawCap-1,1,1,P::MatrixCap}};
        check(large,ds,P::MatrixCap);require(large.fallback==2,"matrix fallback unexercised");
        // Force collisions using the real hash, then verify exact full-key equality.
        ds.clear();const D first{0,123,456,7};const auto target=SkinCombinedPlanTestAccess::bucket(first);
        ds.push_back(first);
        for(uint32_t i=0;ds.size()<5;++i) {
            D d{uint32_t(ds.size()),i,i+99,3};
            if(SkinCombinedPlanTestAccess::bucket(d)==target)ds.push_back(d);
        }
        check(large,ds,P::MatrixCap);
        // Roll back only a suffix of first insertions. The retained colliding
        // prefix must stay findable across deletion, reinsertion and shortening.
        const auto collision=ds;
        P rollback(12);
        check(rollback,ds,12);
        std::reverse(ds.begin()+2,ds.end());check(rollback,ds,12);
        require(rollback.partialHits>0 && rollback.lastPrefix==2,"colliding suffix rollback not exercised");
        ds.resize(2);check(rollback,ds,12);
        ds.push_back(collision[4]);ds.push_back(collision[0]);
        ds.back().instance=7;check(rollback,ds,12);
        require(rollback.offsets[7]==rollback.offsets[0],"retained collision key not found from suffix");
        ds=collision;check(rollback,ds,12);
        std::rotate(ds.begin()+1,ds.begin()+2,ds.end());check(rollback,ds,12);
        // A rejected unique key may precede later accepted keys. Undo counters
        // and pairs separately, and retain duplicate keys crossing the boundary.
        P rejected(8);
        ds={{0,1,1,4},{1,2,2,9},{2,3,3,2},{3,4,4,2},{4,2,2,9},{5,1,1,4}};
        check(rejected,ds,8);ds.resize(2);check(rejected,ds,8);
        ds.push_back({2,5,5,3});ds.push_back({3,1,1,4});check(rejected,ds,8);
        ds.push_back({4,6,6,1});check(rejected,ds,8);
        require(rejected.matrices==8 && rejected.fallback==1,"rollback capacity accounting differs");
        SkinCombinedPlanTestAccess::wrap(rejected);check(rejected,ds,8);
        // Many changing prefix lengths, removed destinations, duplicate keys and
        // destination collisions; every output is checked against ordered-map
        // reconstruction. Random full-frame tests above remain separate.
        P suffix(16000);
        ds.clear();for(uint32_t i=0;i<2000;++i)ds.push_back({i,i%631,(i%631)*3,31});
        check(suffix,ds,16000);
        for(uint32_t frame=0;frame<200;++frame) {
            const size_t keep=1+random()%(ds.size()-1);
            ds.resize(keep);
            const size_t added=1+random()%90;
            for(size_t i=0;i<added;++i) {
                const uint32_t key=random()%900;
                ds.push_back({random()%3000,key,key*3,1+random()%67});
            }
            // Cached prefix offsets must follow current, possibly duplicate,
            // destinations even when this frame also rebuilds a suffix.
            for(size_t i=0;i<keep;++i)ds[i].instance=(uint32_t(i)+frame)%3000;
            check(suffix,ds,16000);
        }
        require(suffix.partialHits>=100 && suffix.remapHits>0,"random partial reuse/remap coverage missing");
        ds=collision;check(large,ds,P::MatrixCap);
        Reference ref(ds,P::MatrixCap);large.offsets[ds.back().instance]^=1;
        require(!same(large,ref),"consumed offset mutation NEGCTL failed");
        check(large,{},P::MatrixCap);require(large.pairs.empty(),"removed plan persisted");
        std::puts("SKIN-COMBINED PLAN PASS: 40 randomized full frames + 200 suffix edits, independent reference, exact prefix reuse, insertion-suffix rollback/collisions/rejection/capacity, current-destination scatter/clear/duplicates, every-key-field/order/length invalidation, reuse opt-out, limits, epoch wrap, empty/removal, zero-capacity fallback; consumed-offset NEGCTL fires");
        return 0;
    } catch(const std::exception& e) { std::fprintf(stderr,"SKIN-COMBINED PLAN FAIL: %s\n",e.what());return 1; }
}
