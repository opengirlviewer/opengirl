#ifdef NDEBUG
#undef NDEBUG
#endif
#define main inheritedReferenceMain
#include "rich1_reference_index_selftest.cpp"
#undef main
#include "../texture_role_plan.h"
#include "../../cbits/legacy_priority_order.c"
#include <iomanip>
void scalarKernelTest(){
 for(uint32_t n=0;n<=32;++n)for(int seed=0;seed<97;++seed){
  int64_t keys[32];uint8_t out[33];std::vector<uint8_t> expected;
  for(uint32_t i=0;i<n;++i){keys[i]=(i+seed)%11==0?INT64_MAX:int64_t((i*37+seed)%19)-9;
   if(keys[i]!=INT64_MAX)expected.push_back(uint8_t(i));}
  std::sort(expected.begin(),expected.end(),[&](uint8_t a,uint8_t b){return keys[a]<keys[b]||(keys[a]==keys[b]&&a<b);});
  assert(rich_priority_order(keys,n,out)==1&&out[0]==expected.size());
  for(size_t i=0;i<expected.size();++i)assert(out[i+1]==expected[i]);
 }
 uint8_t out[33]{};int64_t keys[32]{};
 assert(!rich_priority_order(keys,33,out));
 assert(!rich_priority_order(nullptr,1,out));
 assert(!rich_priority_order(keys,1,nullptr));
 std::cout<<"scalar POD kernel PASS 3201 vectors plus invalid input controls\n";
}
void rolesTest(){
    using namespace TextureRolePlan;
    const auto one=roles(65536,65536,0,0,false);
    const auto pair=roles(65536,65536,65536,65536,true);
    assert(one.bytes==65536&&pair.bytes==131072&&pair.dataOffset==65536);
    auto alignedPair=roles(70000,4096,100000,65536,true);
    assert(alignedPair.bytes==231072&&alignedPair.dataOffset==131072&&alignedPair.alignment==65536);
    Plan small;small.blocks={{{{0,65536}},65536,65536}};
    auto control=small;assert(control.admit(one)==1);assert(small.admit(pair)==0);
    Plan exact;exact.blocks={{{{0,131072}},131072,131072}};
    assert(exact.admit(pair)==1);assert(exact.admit(one)==0);
    Plan simultaneous;simultaneous.blockBytes=262144;simultaneous.remaining=262144;
    assert(simultaneous.admit(pair)==2);assert(simultaneous.admit(pair)==1);
    assert(simultaneous.admit(one)==0&&simultaneous.minted==262144);
    // Pending/retiring bytes stay occupied until an actual free region appears.
    Plan retiring;retiring.blocks={{{},131072,131072}};
    assert(retiring.admit(one)==0);retiring.blocks[0].holes.push_back({0,131072});
    assert(retiring.admit(pair)==1);
    Plan upgrade;upgrade.blocks={{{},65536,131072}};
    assert(upgrade.admit(pair)==0); // old colour still alive; do not net it off
    upgrade.blocks[0].capacity=196608;assert(upgrade.admit(pair)==1);
    Plan raw;raw.remaining=64ull<<20;
    auto rawPair=roles(8388608,65536,8388608,65536,true);
    assert(raw.admit(rawPair)==2&&raw.admit(rawPair)==1&&raw.admit(rawPair)==1&&raw.admit(rawPair)==1);
    assert(raw.admit(one)==0);
    Plan avoid;avoid.remaining=UINT64_MAX;avoid.allowNew=false;assert(avoid.admit(one)==0);
    Plan malformed;malformed.remaining=UINT64_MAX;assert(!malformed.admit({0,65536,0}));
    assert(!malformed.admit({65536,3,0}));
    assert(!roles(UINT64_MAX,65536,1,65536,true).bytes);
    std::cout<<"role-plan PASS colour-only-negative pair-exact cumulative-newblock upgrade-retirement raw-BC7 alignment-overflow no-new-block\n";
}
void cacheTest(){
    Fixture f;
    for(uint32_t i=1;i<=180;++i){f.faces[i]={id(i),id(i)};
        auto o=object(i);o.x=float(i%9);o.sx=float(i%13+1);f.scene[i]=o;}
    std::vector<Object> seed;for(auto& [k,o]:f.scene)seed.push_back(o);
    std::vector<CacheUpdate> updates;
    for(uint32_t i=1;i<=180;++i)updates.push_back({id(i),id(501+i%7),id(501+i%5),1});
    f.index.cache(updates.data(),updates.size());f.step(seed);
    assert(f.index.demand().size()==7&&f.index.candidates().size()==100);
    std::map<UUID,Priority> published;
    for(auto d:f.index.textureChanges)published[d.id]={d.distance,d.radius};
    for(uint32_t i=0;i<300;++i){
        auto u=id(i%180+1);CacheUpdate update{u,id(501+i%7),id(501+i%5),(i%4==0?2u:1u)|4u|(i%3==0?8u:0u)};
        f.index.cache(&update,1);
        f.camera={float(i%23),float(i%17),float(i%11)};f.step();
        for(auto d:f.index.textureChanges){if(d.present)published[d.id]={d.distance,d.radius};else published.erase(d.id);}
        assert(published==f.index.demand());
    }
    updates.clear();for(uint32_t i=1;i<=180;++i)updates.push_back({id(i),{},{},4});
    f.index.cache(updates.data(),updates.size());f.step();assert(f.index.candidates().empty());
    CacheUpdate retry{id(1),{},{},12};f.index.cache(&retry,1);f.step();assert(f.index.candidates()==std::vector<UUID>{id(1)});
    f.index=Index{};published.clear();f.step(seed,{}, {},true);assert(f.index.candidates().size()==100&&f.index.demand().empty());
    std::cout<<"dense cache-demand/order PASS 302 oracle frames aliases duplicate-faces role-clear ready/reserve/retry epoch-reset\n";
}

void churnTest(){
    Fixture f;
    for(uint32_t cycle=0;cycle<1200;++cycle){
        const uint32_t base=cycle*100;
        std::vector<Object> seed;
        std::vector<CacheUpdate> updates;
        for(uint32_t k=1;k<=48;++k){
            auto mid=id(base+k);
            f.faces[k]={mid,mid};
            seed.push_back(object(k));
            updates.push_back({mid,id(base+k+300000),id(base+k+600000),1u|4u|16u|32u});
        }
        f.index.cache(updates.data(),updates.size());f.step(seed);
        auto live=f.index.lifetime();assert(live[0]==48&&live[3]==96);
        // Retire cached definitions before geometry; the live face slots retain
        // IDs. Intermediate repeated definitions exercise touched-list reuse.
        updates.clear();
        for(uint32_t k=1;k<=48;++k)updates.push_back({id(base+k),{},{},2u|4u|8u|16u});
        f.index.cache(updates.data(),updates.size());f.step();
        auto uncached=f.index.lifetime();assert(uncached[0]==48&&uncached[3]==0);
        std::vector<uint32_t> dead;for(uint32_t k=1;k<=48;++k)dead.push_back(k);
        f.step({},dead);
        auto gone=f.index.lifetime();
        assert(gone[0]==0&&gone[3]==0&&gone[1]<=48&&gone[4]<=96);
        // Late redundant retirement cannot recreate a UUID or double-free slot.
        f.index.cache(updates.data(),updates.size());f.step();
        assert(f.index.lifetime()==gone);
    }
    // Retry-exhausted cache metadata outlives a face: retain until the cache's
    // explicit reset/retirement, so a returning face cannot block the frontier.
    auto mid=id(900001);f.faces[1]={mid};f.step({object(1)});
    CacheUpdate exhausted{mid,{},{},4u|16u|32u};
    f.index.cache(&exhausted,1);f.step({}, {1});
    assert(f.index.lifetime()[0]==1);
    f.step({object(1)});assert(f.index.candidates().empty());
    CacheUpdate reset{mid,{},{},4u|8u|16u};
    f.index.cache(&reset,1);f.step({}, {1});
    assert(f.index.lifetime()[0]==0);
    std::cout<<"native lifetime PASS 1200 unique churn cycles (57600 material /115200 texture IDs), slots<=48/96; metadata lifetime and stale-retire negatives\n";
}
void bench(uint32_t activeN,bool ready){
    Index index;std::vector<Object> rows;std::vector<CacheUpdate> cache;
    for(uint32_t k=1;k<=22000;++k)rows.push_back(object(k));
    for(uint32_t k=1;k<=1465;++k)cache.push_back({id(k),id(10000+k%173),id(20000+k%117),uint32_t(1|4|(ready?0:8))});
    index.cache(cache.data(),cache.size());
    auto faces=[&](uint32_t k){return k<=activeN?std::vector<UUID>{id(k%1465+1),id(k%1465+1)}:std::vector<UUID>{};};
    index.advance(rows.data(),rows.size(),nullptr,0,{},true,{0,0,0},8,faces,nullptr,0,false);
    std::vector<double> us;uint64_t checksum=0,maxChanges=0;
    for(uint32_t i=0;i<500;++i){
        auto start=std::chrono::steady_clock::now();
        Object changed[4]={rows[0],rows[1],rows[2],rows[3]};
        for(auto& o:changed)o.y=float(i%9);
        index.advance(changed,4,nullptr,0,{},false,{float(i)/7,2,3},8,faces,nullptr,0,false);
        auto candidates=index.candidates();checksum+=candidates.size()+index.textureChanges.size();
        maxChanges=std::max(maxChanges,index.work.materialChanges);
        auto end=std::chrono::steady_clock::now();
        us.push_back(std::chrono::duration<double,std::micro>(end-start).count());
        assert(index.work.priorities==activeN);
    }
    std::sort(us.begin(),us.end());
    std::cout<<std::setprecision(8)<<"SYNTHETIC active="<<activeN<<" scene=22000 materialMax="<<maxChanges
      <<" allReady="<<ready<<" wholeNativeP50us="<<us[250]<<" wholeNativeP99us="<<us[494]
      <<" p99usPerAffected="<<us[494]/activeN<<" checksum="<<checksum<<"\n";
    assert(us[494]/activeN<=1.0);
    index.advance(nullptr,0,nullptr,0,{},false,{499.f/7,2,3},8,faces,nullptr,0,false);
    assert(index.work.priorities==0&&index.work.materialChanges==0);
}

#include <array>
#include <cstring>
#include <stdexcept>
#include <algorithm>
static void richBatchControls(){
 for(unsigned pages: {1u,3u,8u})for(unsigned trial=0;trial<100;++trial){
  std::vector<int64_t> keys(pages*32);
  std::vector<uint8_t> uuids(pages*512),out(pages*33,0xa5);
  for(unsigned j=0;j<pages*32;++j){
   keys[j]=(trial%3==0)?7:(int64_t)((j*37+trial*17)%13)-4;
   if((j+trial)%19==0)keys[j]=INT64_MAX;
   unsigned id=pages*32-j;uuids[j*16+14]=uint8_t(id>>8);uuids[j*16+15]=uint8_t(id);
  }
  if(rich_priority_order_batch(keys.data(),keys.size(),uuids.data(),uuids.size(),pages,out.data(),out.size())!=1)
   throw std::runtime_error("batch valid refused");
  for(unsigned p=0;p<pages;++p){
   std::vector<unsigned> expected;
   for(unsigned i=0;i<32;++i)if(keys[p*32+i]!=INT64_MAX)expected.push_back(i);
   std::sort(expected.begin(),expected.end(),[&](unsigned a,unsigned b){
    auto ka=keys[p*32+a],kb=keys[p*32+b];
    return ka<kb||(ka==kb&&std::memcmp(uuids.data()+p*512+a*16,uuids.data()+p*512+b*16,16)<0);
   });
   if(out[p*33]!=expected.size())throw std::runtime_error("batch count");
   for(unsigned i=0;i<expected.size();++i)if(out[p*33+1+i]!=expected[i])throw std::runtime_error("batch UUID ordering");
  }
  std::fill(out.begin(),out.end(),0xa5);
  auto unchanged=[&](){return std::all_of(out.begin(),out.end(),[](uint8_t b){return b==0xa5;});};
  if(rich_priority_order_batch(keys.data(),keys.size()-1,uuids.data(),uuids.size(),pages,out.data(),out.size())||
     !unchanged()||rich_priority_order_batch(keys.data(),keys.size(),uuids.data(),uuids.size()-1,pages,out.data(),out.size())||
     !unchanged()||rich_priority_order_batch(keys.data(),keys.size(),uuids.data(),uuids.size(),pages,out.data(),out.size()-1)||
     !unchanged()||rich_priority_order_batch(nullptr,keys.size(),uuids.data(),uuids.size(),pages,out.data(),out.size())||
     !unchanged())throw std::runtime_error("batch invalid wrote output");
  if(rich_priority_order_batch(keys.data(),keys.size(),uuids.data(),uuids.size(),pages,
       reinterpret_cast<uint8_t*>(keys.data()),out.size()))throw std::runtime_error("batch alias admitted");
 }
 if(rich_priority_order_batch(nullptr,0,nullptr,0,0,nullptr,0)!=1||
    rich_priority_order_batch(nullptr,0,nullptr,0,UINT32_MAX,nullptr,0)!=0)
   throw std::runtime_error("batch zero/overflow");
 std::cout<<"batched POD PASS 300 multi-page vectors UUID-tie/length/null/alias/overflow controls\n";
}

int main(){
  richBatchControls();scalarKernelTest();inheritedReferenceMain();cacheTest();churnTest();rolesTest();bench(152,false);bench(152,true);bench(7850,false);bench(7850,true);}
