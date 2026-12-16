#ifdef NDEBUG
#undef NDEBUG
#endif
#include "../legacy_reference_index.h"
#include <cassert>
#include <iostream>
#include <random>
#include <limits>
using namespace LegacyRefs;
UUID id(uint32_t n) {UUID u{};for(int i=0;i<4;++i)u[15-i]=uint8_t(n>>(i*8));return u;}
using Scene=std::map<uint32_t,Object>;
using Faces=std::map<uint32_t,std::vector<UUID>>;

// Independent literal old/full fold. Never uses Index's topology, contribution,
// dirty-set or priority routines. Parents are followed from the snapshot map.
std::vector<OldRow> fullRows(const Scene& scene,std::array<float,3> c,uint32_t depth) {
    std::vector<OldRow> rows;
    for(const auto& [key,o]:scene) {
        float x=o.x,y=o.y,z=o.z;uint32_t p=o.parent;
        for(uint32_t n=0;n<depth && p;++n) {
            auto parent=scene.find(p);if(parent==scene.end())break;
            x=parent->second.x+x;y=parent->second.y+y;z=parent->second.z+z;p=parent->second.parent;
        }
        float dx=x-c[0],dy=y-c[1],dz=z-c[2];
        float r=std::sqrt(o.sx*o.sx+o.sy*o.sy+o.sz*o.sz)/2.f;
        float d=std::max(0.f,std::sqrt(dx*dx+dy*dy+dz*dz)-r);
        rows.push_back({key,o.lid,d*d,r});
    }
    return rows;
}
std::map<UUID,Priority> fullReference(const std::vector<OldRow>& rows,const Faces& fs) {
    std::map<UUID,Priority> result;
    for(auto row:rows) {
        if(row.lid>=0xf0000000u)continue;
        auto it=fs.find(row.lid);if(it==fs.end())continue;
        for(auto mid:it->second) {
            if(mid==UUID{})continue;
            auto old=result.find(mid);
            if(old==result.end())result[mid]={row.distance,row.radius};
            else {old->second.distance=std::min(old->second.distance,row.distance);
                  old->second.radius=std::max(old->second.radius,row.radius);}
        }
    }
    return result;
}
struct Fixture {
    Index index;
    Scene scene;
    Faces faces;
    std::map<UUID,Priority> published;
    std::array<float,3> camera{0,0,0};
    uint32_t depth=8;
    uint32_t calls=0;
    void step(std::vector<Object> changed={},std::vector<uint32_t> removed={},
              std::vector<uint32_t> journal={},bool resync=false,bool expect=true) {
        for(auto k:removed)scene.erase(k);
        // Independent public rule: malformed rows are removals. Do not call
        // Index's finite predicate in the full-fold oracle.
        for(auto o:changed) {
            if(std::isfinite(o.x)&&std::isfinite(o.y)&&std::isfinite(o.z)&&
               std::isfinite(o.sx)&&std::isfinite(o.sy)&&std::isfinite(o.sz))
                scene[o.key]=o;
            else scene.erase(o.key);
        }
        auto truth=fullRows(scene,camera,depth);
        auto reader=[&](uint32_t lid) {auto it=faces.find(lid);
            return it==faces.end()?std::vector<UUID>{}:it->second;};
        index.advance(changed.data(),changed.size(),removed.data(),removed.size(),journal,resync,
            camera,depth,reader,truth.data(),truth.size(),true);
        for(auto d:index.changes) {if(d.present)published[d.id]={d.distance,d.radius};else published.erase(d.id);}
        auto full=fullReference(truth,faces);
        if(expect) {
            assert(index.work.mismatches==0);assert(index.reference()==full);assert(published==full);
        } else assert(index.work.mismatches>0 || published!=full);
        ++calls;
    }
};
Object object(uint32_t k,uint32_t lid=0) {return {k,lid?lid:k,0,float(k),2,3,1,2,3};}
int main() {
    Fixture f;
    f.faces[1]={id(7),id(7),id(8)};f.faces[2]={id(7)};
    f.step({object(1),object(2)});
    // Shared UUID extrema, duplicate faces, removal, scale-only, key != localID.
    auto o=object(2);o.sx=40;f.step({o});f.step({}, {1});
    f.step({object(5,2)});f.step({}, {2});f.step({}, {5});
    // Parent arrival/removal/motion/reparent and bounded cycles/depth.
    f.faces[10]={id(10)};o=object(10);o.parent=20;f.step({o});
    auto parent=object(20);parent.parent=30;f.step({parent,object(30)});
    parent.x=-12;f.step({parent});f.step({}, {20});
    parent.parent=10;f.step({parent});o.parent=20;f.step({o});
    f.depth=1;f.step();f.depth=8;f.step();
    f.camera={100,12,-20};f.step();
    // TE edits/clears and missing native object are independent of snapshot POD.
    f.faces[10]={id(3),id(3),id(4)};f.step({}, {},{10});
    f.faces.erase(10);f.step({}, {},{10});
    f.faces[10]={id(11)};f.step({}, {},{},true); // epoch/overflow full resync
    f.step({object(0xf0000001u)});f.faces[0xf0000001u]={id(999)};
    f.step({}, {},{0xf0000001u});assert(!f.published.count(id(999)));
    // Negative controls: omit TE journal, omit geometry update, corrupt full
    // priority. Each must falsify a same-state row or aggregate oracle.
    f.faces[10]={id(17)};f.step({}, {},{},false,false);
    f.step({}, {},{10});
    f.scene[10].x+=100;f.step({}, {},{},false,false);
    f.step({f.scene.at(10)});
    auto truth=fullRows(f.scene,f.camera,f.depth);for(auto& r:truth)if(r.key==10)r.radius+=1;
    auto reader=[&](uint32_t lid){return f.faces[lid];};
    f.index.advance(nullptr,0,nullptr,0,{},false,f.camera,f.depth,reader,truth.data(),truth.size(),true);
    assert(f.index.work.mismatches>0);
    f.step();
    // 22k scene, sparse geometry/content edits. Broad unrelated publications
    // give no input and touch zero face/priority/contribution rows.
    Fixture large;std::vector<Object> seed;
    for(uint32_t k=1;k<=22000;++k) {seed.push_back(object(k));large.faces[k]={id(k%211+1),id(k%211+1)};}
    large.step(seed);
    large.step();assert(large.index.work.input==0 && large.index.work.faceReads==0 &&
                       large.index.work.priorities==0 && large.index.work.materialChanges==0);
    auto one=large.scene.at(11000);one.x+=5;large.step({one});
    assert(large.index.work.input==1 && large.index.work.priorities==1 && large.index.work.faceReads==0);
    large.faces[11000]={id(500)};large.step({}, {},{11000});
    assert(large.index.work.faceReads==1 && large.index.work.priorities==1);
    large.step({}, {},{11000}); // content noise, unchanged face IDs
    assert(large.index.work.faceReads==1 && large.index.work.priorities==0);
    // Deterministic mixed updates, memberships, duplicate aliases, parent chains,
    // shared materials, 2000 same-state full-reference comparisons.
    std::mt19937 rng(3501);
    Fixture mixed;
    for(uint32_t t=0;t<2000;++t) {
        uint32_t k=rng()%100+1;
        if(t%11==0)mixed.step({}, {k});
        else if(t%7==0) {mixed.faces[k]={id(rng()%9+1),id(rng()%9+1),UUID{}};
            mixed.step({}, {},{k});}
        else {
            auto n=object(k);n.parent=(t%3)?0:rng()%100+1;n.x=float(int(rng()%200)-100)/3;
            n.sx=float(rng()%30+1)/7;n.lid=(t%13)?k:(k%10+1);
            if(t%31==0)mixed.camera={float(t%91),float(t%11),7};
            if(t%37==0)mixed.depth=mixed.depth==8?1:8;
            mixed.step({n});
        }
    }
    // NaN and either infinity in EACH position/scale field: a fresh bad row
    // contributes nothing; an existing bad row removes its old ownership.
    // A valid sibling in the SAME input and the child's changed world priority
    // must survive. Restoring the parent must reconstruct the exact full fold.
    Fixture malformed;
    malformed.faces[1]={id(101)};malformed.faces[2]={id(102)};
    malformed.faces[3]={id(103)};malformed.faces[4]={id(104)};
    auto child=object(3);child.parent=1;
    float Object::* fields[]={&Object::x,&Object::y,&Object::z,
                              &Object::sx,&Object::sy,&Object::sz};
    const float invalidValues[]={std::numeric_limits<float>::quiet_NaN(),
        std::numeric_limits<float>::infinity(),-std::numeric_limits<float>::infinity()};
    for(auto field:fields)for(float bad:invalidValues) {
        malformed.step({object(1),object(2),child});
        auto invalid=object(1);invalid.*field=bad;
        auto sibling=object(2);sibling.x+=40;
        malformed.step({invalid,sibling});
        assert(!malformed.published.count(id(101)));
        assert(malformed.published.count(id(102))&&malformed.published.count(id(103)));
        malformed.step({object(1)});
        assert(malformed.published.count(id(101)));
        auto neverValid=object(4);neverValid.*field=bad;
        malformed.step({neverValid});
        assert(!malformed.published.count(id(104)));
    }
    // A bad camera is still a refusal, distinct from a bad object row. The
    // runtime boundary, tested in the store fixture, contains that refusal.
    bool rejected=false;
    try {mixed.index.advance(nullptr,0,nullptr,0,{},false,
             {std::numeric_limits<float>::quiet_NaN(),0,0},8,
             [](uint32_t){return std::vector<UUID>{};},nullptr,0,false);}
    catch(const std::logic_error&){rejected=true;}
    assert(rejected);
    std::cout<<"RICH1 incremental reference controls PASS comparisons="<<f.calls+large.calls+mixed.calls+malformed.calls
             <<" scene=22000 quietTouched=0 singleMovePriorities=1 singleTEReads=1 negatives=4 nonfiniteFields=6 invalidVariants=3\n";
    return 0;
}
