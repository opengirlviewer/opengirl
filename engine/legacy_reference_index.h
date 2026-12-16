#pragma once
// PIN_RENDER. Dense retained POD and immutable copy-out; never shared with workers.
#include <array>
#include <vector>
#include <map>
#include <set>
#include <unordered_map>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <stdexcept>
#include <chrono>
#include <queue>
#include <limits>
namespace LegacyRefs {
using UUID=std::array<uint8_t,16>;
struct UUIDHash { size_t operator()(const UUID& u) const {
    uint64_t a,b;std::memcpy(&a,u.data(),8);std::memcpy(&b,u.data()+8,8);
    return size_t(a^(b+0x9e3779b97f4a7c15ULL+(a<<6)+(a>>2)));
}};
struct Object {uint32_t key,lid,parent;float x,y,z,sx,sy,sz;};
struct OldRow {uint32_t key,lid;float distance,radius;};
struct Priority {
    float distance=0,radius=0;
    bool operator==(const Priority& b)const{return distance==b.distance&&radius==b.radius;}
    bool operator!=(const Priority& b)const{return !(*this==b);}
};
struct Delta {UUID id;float distance,radius;uint32_t present;};
// flags: 1=set definition, 2=remove definition, 4=set eligibility, 8=eligible,
// 16=set cache ownership, 32=cache owns an entry/attempt record.
struct CacheUpdate {UUID id,normal,specular;uint32_t flags;};
struct Work {uint64_t input=0,journal=0,faceReads=0,priorities=0,materialChanges=0,
    oracleRows=0,mismatches=0,firstBad=0,resync=0,oracleNs=0;};
static_assert(sizeof(Object)==36&&sizeof(OldRow)==16&&sizeof(Delta)==28&&
              sizeof(CacheUpdate)==52&&sizeof(Work)==80,"legacy POD ABI");
constexpr uint32_t absent=UINT32_MAX;
class Index {
    struct Node {
        Object object{};std::vector<UUID> faces;std::vector<uint32_t> materials;
        Priority priority;float x=0,y=0,z=0,radius=0;
        uint32_t activePos=absent;bool alive=false,worldValid=false;
    };
    struct Material {
        UUID id{};std::vector<uint32_t> owners;Priority priority;
        std::array<uint32_t,2> textures{absent,absent};
        bool present=false,touched=false,eligible=true,cached=false;
        uint32_t heapPos=absent;
    };
    struct Texture {
        UUID id{};std::vector<uint32_t> owners;Priority priority;
        bool present=false,touched=false;
    };
    std::vector<Node> nodes;
    std::vector<uint32_t> freeNodes,active;
    std::unordered_map<uint32_t,uint32_t> keys;
    // Only topology/content mutations touch these maps; camera motion never does.
    std::map<uint32_t,std::set<uint32_t>> children,byLid;
    std::vector<Material> materials;
    std::vector<Texture> textures;
    std::unordered_map<UUID,uint32_t,UUIDHash> materialIds,textureIds;
    std::vector<uint32_t> touchedMaterials,touchedTextures,heap,freeMaterials,freeTextures;
    bool cameraKnown=false;
    std::array<float,3> camera{};
    uint32_t depth=0;
    static bool nonnull(const UUID& u){return u!=UUID{};}
    static bool finiteObject(const Object& o){
        return std::isfinite(o.x)&&std::isfinite(o.y)&&std::isfinite(o.z)&&
               std::isfinite(o.sx)&&std::isfinite(o.sy)&&std::isfinite(o.sz);
    }
    static bool equal(const Object&a,const Object&b){
        return a.key==b.key&&a.lid==b.lid&&a.parent==b.parent&&a.x==b.x&&a.y==b.y&&a.z==b.z
            &&a.sx==b.sx&&a.sy==b.sy&&a.sz==b.sz;
    }
    static void unlink(std::map<uint32_t,std::set<uint32_t>>& m,uint32_t k,uint32_t v){
        auto it=m.find(k);if(it==m.end())return;
        it->second.erase(v);if(it->second.empty())m.erase(it);
    }
    static void eraseOne(std::vector<uint32_t>& xs,uint32_t v){
        auto it=std::find(xs.begin(),xs.end(),v);
        if(it==xs.end())throw std::logic_error("legacy owner missing");
        *it=xs.back();xs.pop_back();
    }
    uint32_t material(const UUID& id){
        auto it=materialIds.find(id);if(it!=materialIds.end())return it->second;
        uint32_t i;
        if(freeMaterials.empty()){i=uint32_t(materials.size());materials.emplace_back();}
        else{i=freeMaterials.back();freeMaterials.pop_back();materials[i]=Material{};}
        materials[i].id=id;materialIds.emplace(id,i);return i;
    }
    uint32_t texture(const UUID& id){
        auto it=textureIds.find(id);if(it!=textureIds.end())return it->second;
        uint32_t i;
        if(freeTextures.empty()){i=uint32_t(textures.size());textures.emplace_back();}
        else{i=freeTextures.back();freeTextures.pop_back();textures[i]=Texture{};}
        textures[i].id=id;textureIds.emplace(id,i);return i;
    }
    void touchMaterial(uint32_t i){
        if(!materials[i].touched){materials[i].touched=true;touchedMaterials.push_back(i);}
    }
    void touchTexture(uint32_t i){
        if(!textures[i].touched){textures[i].touched=true;touchedTextures.push_back(i);}
    }
    std::set<uint32_t> descendants(std::set<uint32_t> all,uint32_t levels)const{
        auto frontier=all;
        for(uint32_t d=0;d<levels&&!frontier.empty();++d){
            std::set<uint32_t> next;
            for(auto k:frontier){auto it=children.find(k);if(it!=children.end())
                for(auto child:it->second)if(all.insert(child).second)next.insert(child);}
            frontier=std::move(next);
        }return all;
    }
    void world(Node& n){
#if defined(__clang__)
#pragma clang fp contract(off)
#endif
        auto& o=n.object;n.x=o.x;n.y=o.y;n.z=o.z;uint32_t p=o.parent;
        // Preserve the original left-to-right parent additions exactly, including
        // bounded cycles. Parent-world + child would change float association.
        for(uint32_t d=0;d<depth&&p;++d){
            auto it=keys.find(p);if(it==keys.end())break;
            auto& parent=nodes[it->second].object;
            n.x=parent.x+n.x;n.y=parent.y+n.y;n.z=parent.z+n.z;p=parent.parent;
        }
        n.radius=std::sqrt(o.sx*o.sx+o.sy*o.sy+o.sz*o.sz)/2.f;n.worldValid=true;
    }
    Priority priority(Node& n){
#if defined(__clang__)
#pragma clang fp contract(off)
#endif
        if(!n.worldValid)world(n);
        float dx=n.x-camera[0],dy=n.y-camera[1],dz=n.z-camera[2];
        float d=std::max(0.f,std::sqrt(dx*dx+dy*dy+dz*dz)-n.radius);
        return {d*d,n.radius};
    }
    bool less(uint32_t a,uint32_t b)const{
        const auto& x=materials[a];const auto& y=materials[b];
        return x.priority.distance<y.priority.distance||
            (x.priority.distance==y.priority.distance&&x.id<y.id);
    }
    void swapHeap(uint32_t a,uint32_t b){
        std::swap(heap[a],heap[b]);materials[heap[a]].heapPos=a;materials[heap[b]].heapPos=b;
    }
    uint32_t up(uint32_t p){while(p&&less(heap[p],heap[(p-1)/2])){swapHeap(p,(p-1)/2);p=(p-1)/2;}return p;}
    void down(uint32_t p){
        for(;;){uint32_t a=p*2+1;if(a>=heap.size())break;
            if(a+1<heap.size()&&less(heap[a+1],heap[a]))++a;
            if(!less(heap[a],heap[p]))break;swapHeap(a,p);p=a;}
    }
    void updateHeap(uint32_t i){
        auto& m=materials[i];uint32_t p=m.heapPos;
        if(!m.present||!m.eligible){
            if(p!=absent){
                swapHeap(p,uint32_t(heap.size()-1));heap.pop_back();m.heapPos=absent;
                if(p<heap.size())down(up(p));
            }
        }else if(p==absent){
            m.heapPos=uint32_t(heap.size());heap.push_back(i);up(m.heapPos);
        }else down(up(p));
    }
    void detach(uint32_t i){
        auto& n=nodes[i];
        for(auto m:n.materials){eraseOne(materials[m].owners,i);touchMaterial(m);}
        n.materials.clear();
        if(n.activePos!=absent){
            uint32_t other=active.back();active[n.activePos]=other;nodes[other].activePos=n.activePos;
            active.pop_back();n.activePos=absent;
        }
    }
    void attach(uint32_t i){
        auto& n=nodes[i];
        for(auto id:n.faces){uint32_t m=material(id);n.materials.push_back(m);
            materials[m].owners.push_back(i);touchMaterial(m);}
        if(!n.faces.empty()){n.activePos=uint32_t(active.size());active.push_back(i);}
    }
public:
    std::vector<Delta> changes,textureChanges;
    Work work;
    size_t size()const{return keys.size();}
    std::array<size_t,6> lifetime()const {
        return {materialIds.size(),materials.size(),freeMaterials.size(),
                textureIds.size(),textures.size(),freeTextures.size()};
    }
    void cache(const CacheUpdate* updates,uint32_t count){
        for(uint32_t j=0;j<count;++j){
            const auto& u=updates[j];
            // Ignore an already-retired remove/default-eligible event.
            if(!materialIds.count(u.id) && !(u.flags&1) && !((u.flags&16)&&(u.flags&32)))continue;
            uint32_t i=material(u.id);
            if(u.flags&1)materials[i].cached=true;
            if(u.flags&16)materials[i].cached=(u.flags&32)!=0;
            touchMaterial(i);
            if(u.flags&3){
                std::array<uint32_t,2> next{absent,absent};
                if(u.flags&1){
                    if(nonnull(u.normal))next[0]=texture(u.normal);
                    if(nonnull(u.specular))next[1]=texture(u.specular);
                }
                auto& m=materials[i];
                if(next!=m.textures){
                    for(auto t:m.textures)if(t!=absent){eraseOne(textures[t].owners,i);touchTexture(t);}
                    m.textures=next;
                    for(auto t:next)if(t!=absent){textures[t].owners.push_back(i);touchTexture(t);}
                }
            }
            if(u.flags&4){materials[i].eligible=(u.flags&8)!=0;updateHeap(i);}
        }
    }
    // Bounded best-first walk of the eligible heap. Ready/downloading/exhausted
    // IDs have no heap entry; no full cache scan, sort or all-ready traversal.
    std::vector<UUID> candidates(uint32_t limit=100)const{
        std::vector<UUID> result;
        auto cmp=[&](uint32_t a,uint32_t b){return less(heap[b],heap[a]);};
        std::priority_queue<uint32_t,std::vector<uint32_t>,decltype(cmp)> frontier(cmp);
        if(!heap.empty())frontier.push(0);
        while(!frontier.empty()&&result.size()<limit){
            auto p=frontier.top();frontier.pop();result.push_back(materials[heap[p]].id);
            for(uint32_t c=p*2+1;c<=p*2+2&&c<heap.size();++c)frontier.push(c);
        }return result;
    }
    std::map<UUID,Priority> reference()const{
        std::map<UUID,Priority> out;for(auto& m:materials)if(m.present)out.emplace(m.id,m.priority);return out;
    }
    std::map<UUID,Priority> demand()const{
        std::map<UUID,Priority> out;for(auto& t:textures)if(t.present)out.emplace(t.id,t.priority);return out;
    }
    template<class ReadFaces>
    void advance(const Object* rows,uint32_t count,const uint32_t* removed,uint32_t removedCount,
        const std::vector<uint32_t>& content,bool resync,std::array<float,3> cam,uint32_t parentDepth,
        ReadFaces readFaces,const OldRow* oracle,uint32_t oracleCount,bool doOracle){
        work={};changes.clear();textureChanges.clear();work.input=count+removedCount;
        work.journal=content.size();work.resync=resync;
        for(float c:cam)if(!std::isfinite(c))throw std::logic_error("legacy nonfinite camera");
        std::set<uint32_t> geometry,refresh;
        for(uint32_t j=0;j<count;++j){
            const auto& o=rows[j];
            // A malformed scene row cannot terminate the viewer or retain its
            // last valid material ownership. Descendants are dirtied below.
            if(!finiteObject(o)){geometry.insert(o.key);continue;}
            auto it=keys.find(o.key);
            if(it==keys.end()||!equal(nodes[it->second].object,o))geometry.insert(o.key);
        }
        for(uint32_t j=0;j<removedCount;++j)if(keys.count(removed[j]))geometry.insert(removed[j]);
        auto dirty=descendants(geometry,std::max(depth,parentDepth));
        const auto eraseObject=[&](uint32_t key){
            auto it=keys.find(key);if(it==keys.end())return;
            uint32_t i=it->second;auto& n=nodes[i];detach(i);
            unlink(children,n.object.parent,n.object.key);unlink(byLid,n.object.lid,n.object.key);
            n.faces.clear();n.alive=false;n.worldValid=false;keys.erase(it);freeNodes.push_back(i);
        };
        for(uint32_t j=0;j<removedCount;++j)eraseObject(removed[j]);
        for(uint32_t j=0;j<count;++j){
            const auto& o=rows[j];
            if(!finiteObject(o)){eraseObject(o.key);continue;}
            auto it=keys.find(o.key);
            if(it==keys.end()){
                uint32_t i;
                if(freeNodes.empty()){i=uint32_t(nodes.size());nodes.emplace_back();}
                else{i=freeNodes.back();freeNodes.pop_back();}
                auto& n=nodes[i];n.object=o;n.alive=true;n.worldValid=false;
                keys[o.key]=i;children[o.parent].insert(o.key);byLid[o.lid].insert(o.key);refresh.insert(o.key);
            }else if(geometry.count(o.key)){
                auto& n=nodes[it->second];
                if(n.object.lid!=o.lid){unlink(byLid,n.object.lid,o.key);byLid[o.lid].insert(o.key);refresh.insert(o.key);}
                if(n.object.parent!=o.parent){unlink(children,n.object.parent,o.key);children[o.parent].insert(o.key);}
                n.object=o;
            }
        }
        auto after=descendants(geometry,std::max(depth,parentDepth));dirty.insert(after.begin(),after.end());
        bool depthChanged=depth!=parentDepth;
        bool all=!cameraKnown||camera!=cam||depthChanged;
        cameraKnown=true;camera=cam;depth=parentDepth;
        for(auto k:dirty){auto it=keys.find(k);if(it!=keys.end())nodes[it->second].worldValid=false;}
        if(depthChanged)for(auto& n:nodes)if(n.alive)n.worldValid=false;
        if(resync)for(auto& [k,i]:keys)refresh.insert(k);
        else for(auto lid:content){auto it=byLid.find(lid);if(it!=byLid.end())refresh.insert(it->second.begin(),it->second.end());}
        for(auto k:refresh){
            auto it=keys.find(k);if(it==keys.end())continue;uint32_t i=it->second;auto& n=nodes[i];
            std::vector<UUID> faces;
            if(n.object.lid<0xf0000000u){++work.faceReads;faces=readFaces(n.object.lid);}
            faces.erase(std::remove(faces.begin(),faces.end(),UUID{}),faces.end());
            if(faces!=n.faces){detach(i);n.faces=std::move(faces);attach(i);dirty.insert(k);}
        }
        auto update=[&](uint32_t i){
            auto& n=nodes[i];if(n.faces.empty())return;
            ++work.priorities;auto p=priority(n);
            if(std::isnan(p.distance)||std::isnan(p.radius))throw std::logic_error("legacy nonfinite priority");
            if(p!=n.priority){n.priority=p;for(auto m:n.materials)touchMaterial(m);}
        };
        if(all)for(auto i:active)update(i);
        else for(auto k:dirty){auto it=keys.find(k);if(it!=keys.end())update(it->second);}
        for(auto i:touchedMaterials){
            auto& m=materials[i];bool present=!m.owners.empty();Priority p{};
            if(present){
                p=nodes[m.owners.front()].priority;
                for(auto owner:m.owners){auto v=nodes[owner].priority;p.distance=std::min(p.distance,v.distance);p.radius=std::max(p.radius,v.radius);}
            }
            if(present!=m.present||(present&&p!=m.priority)){
                m.priority=p;m.present=present;changes.push_back({m.id,p.distance,p.radius,present?1u:0u});
                for(auto t:m.textures)if(t!=absent)touchTexture(t);updateHeap(i);
            }m.touched=false;
            if(!m.cached && m.owners.empty()){
                // Reuse only next call, after touched lists have finished.
                for(auto t:m.textures)if(t!=absent){eraseOne(textures[t].owners,i);touchTexture(t);}
                m.textures={absent,absent};updateHeap(i);
                materialIds.erase(m.id);freeMaterials.push_back(i);
            }
        }touchedMaterials.clear();work.materialChanges=changes.size();
        for(auto i:touchedTextures){
            auto& t=textures[i];Priority p{};bool present=false;
            for(auto owner:t.owners){auto& m=materials[owner];if(!m.present)continue;
                if(!present){p=m.priority;present=true;}
                else{p.distance=std::min(p.distance,m.priority.distance);p.radius=std::max(p.radius,m.priority.radius);}}
            if(present!=t.present||(present&&p!=t.priority)){
                t.present=present;t.priority=p;textureChanges.push_back({t.id,p.distance,p.radius,present?1u:0u});
            }t.touched=false;
            if(t.owners.empty()){textureIds.erase(t.id);freeTextures.push_back(i);}
        }touchedTextures.clear();
        if(doOracle){
            auto start=std::chrono::steady_clock::now();std::set<uint32_t> seen;std::map<UUID,Priority> full;
            for(uint32_t j=0;j<oracleCount;++j){
                auto r=oracle[j];seen.insert(r.key);++work.oracleRows;auto it=keys.find(r.key);
                auto faces=r.lid<0xf0000000u?readFaces(r.lid):std::vector<UUID>{};
                faces.erase(std::remove(faces.begin(),faces.end(),UUID{}),faces.end());
                for(auto id:faces){auto old=full.find(id);
                    if(old==full.end())full[id]={r.distance,r.radius};
                    else{old->second.distance=std::min(old->second.distance,r.distance);old->second.radius=std::max(old->second.radius,r.radius);}}
                bool bad=it==keys.end();
                if(!bad){const auto& n=nodes[it->second];bad=n.object.lid!=r.lid||n.faces!=faces||
                    (!faces.empty()&&n.priority!=Priority{r.distance,r.radius});}
                if(bad){if(!work.mismatches)work.firstBad=r.key;++work.mismatches;}
            }
            for(auto& [k,i]:keys)if(!seen.count(k)){if(!work.mismatches)work.firstBad=k;++work.mismatches;}
            if(full!=reference())++work.mismatches;
            std::map<UUID,Priority> fullDemand;
            std::vector<std::pair<std::pair<float,UUID>,UUID>> ready;
            for(auto& [id,p]:full){
                auto it=materialIds.find(id);if(it==materialIds.end()){++work.mismatches;continue;}
                auto& m=materials[it->second];
                if(m.eligible)ready.push_back({{p.distance,id},id});
                for(auto t:m.textures)if(t!=absent){
                    auto key=textures[t].id;auto prior=fullDemand.find(key);
                    if(prior==fullDemand.end())fullDemand[key]=p;
                    else{prior->second.distance=std::min(prior->second.distance,p.distance);
                         prior->second.radius=std::max(prior->second.radius,p.radius);}
                }
            }
            if(fullDemand!=demand())++work.mismatches;
            std::sort(ready.begin(),ready.end());std::vector<UUID> ordered;
            for(size_t i=0;i<std::min(size_t(100),ready.size());++i)ordered.push_back(ready[i].second);
            if(ordered!=candidates())++work.mismatches;

            work.oracleNs=uint64_t(std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now()-start).count());
        }
    }
};
}
