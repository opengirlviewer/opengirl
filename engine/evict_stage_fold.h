#pragma once
#include "evict_stage.h"
#include <algorithm>
#include <cmath>
#include <cstring>

/* FREE: pure POD snapshot -> POD plan. No handles, locks, FFI or global state.
 * Float association/literals mirror MeshCache.lodForDistance and MeshEviction.
 * Compile the including TU with -ffp-contract=off. This is intentionally the THIRD
 * selector: draw selectors lack the reconcile's near floor and coarse cap. */
inline int evict_lod_for_distance(float dist, float radius, const EvictConfig& c) {
    if (dist < c.near_high) return 0;
    const float r = radius < 0.5f ? 0.5f : radius;
    const int raw = dist < r*8.3333333f ? 0 : dist < r*33.333333f ? 1
                  : dist < r*66.666667f ? 2 : 3;
    return std::min(static_cast<int>(c.max_level), raw);
}
inline EvictUuid evict_uuid(const uint8_t* p) {
    EvictUuid u; std::memcpy(u.data(), p, 16); return u;
}
struct EvictFold {
    std::vector<EvictObject> objects;
    std::vector<EvictParent> parents;
    std::vector<uint32_t> self_before, self_live, self, self_next, pending_before, pending;
    std::vector<uint32_t> self_bfs;          /* SELFCLOSURE rung 9: the manager's BFS closure */
    bool self_bfs_valid = false;
    std::vector<MeshLodState> states;
    std::vector<EvictSpine> spine, admitted, pend_rows, nearest;
    std::vector<EvictSurvivor> survivors, candidates;
    std::vector<EvictMemo> memo;
    /* [LOD-CHEAP-MED lane-HP 11-18] meshes every wearer of which is cheap (sorted unique; empty = off) and the
     * rows evict_filter capped to MEDIUM this run. */
    std::vector<EvictUuid> cheap_meshes;
    uint64_t cheap_capped = 0;
    uint32_t self_pass = 0;
    bool recompute = false;
};
template<class T> inline bool evict_member(const std::vector<T>& v, const T& x) {
    return std::binary_search(v.begin(), v.end(), x);
}
/* SELFCLOSURE rung 9 (2026-09-09): mode 0 = fixpoint over f.parents (the OFF arm,
 * OPENGIRL_SELFCLOSURE_BFS=0), 1 = the manager's BFS closure (default ON), 2 = BFS used
 * AND the fixpoint computed for an EPS=0 compare (OPENGIRL_SELFCLOSURE_ORACLE=1).
 * negctl (OPENGIRL_SELFCLOSURE_NEGCTL=1) drops the LAST member of the BFS closure. */
inline uint32_t g_selfBfsMode = 1;
inline uint32_t g_selfBfsNegctl = 0;
inline uint64_t g_selfBfsRecomputes = 0, g_selfBfsUsed = 0, g_selfBfsCmp = 0, g_selfBfsMism = 0;
inline void evict_build_self(EvictFold& f, uint32_t root) {
    f.self.clear();
    if (!root) return; // do not reset the persistent memo/pass for a missing avatar
    if (!f.recompute) { f.self = f.self_before; return; }
    ++g_selfBfsRecomputes;
    /* NEGCTL perturbs the BFS closure BEFORE any compare, so the mode-2 comparator must
     * report it (mism == cmp) -- a control the oracle cannot see is no control. */
    if (f.self_bfs_valid && g_selfBfsNegctl && !f.self_bfs.empty()) f.self_bfs.pop_back();
    if (f.self_bfs_valid && g_selfBfsMode == 1) {
        f.self = f.self_bfs;
        ++g_selfBfsUsed;
        return;
    }
    f.self.push_back(root);
    for (;;) {
        const auto n = f.self.size();
        // A pass uses the previous fixpoint, matching the Haskell Set union.
        auto& next=f.self_next;
        next=f.self;
        for (const auto& p : f.parents)
            if (evict_member(f.self, p.parent)) next.push_back(p.lid);
        std::sort(next.begin(), next.end());
        next.erase(std::unique(next.begin(), next.end()), next.end());
        f.self.swap(next);
        if (f.self.size() == n) break;
    }
    if (f.self_bfs_valid && g_selfBfsMode == 2) {
        ++g_selfBfsCmp;
        if (f.self != f.self_bfs) ++g_selfBfsMism;
        f.self = f.self_bfs;
        ++g_selfBfsUsed;
    }
}
inline void evict_build_spine(EvictFold& f, const EvictConfig& c, const EvictStageIn& in) {
    f.spine.clear();
    for (const auto& o : f.objects) {
        if (!o.has_mesh || !((o.query_has_mesh && o.uuid == o.query_uuid) || o.fp_member)) continue;
        const float dx=o.px-in.cam_x, dy=o.py-in.cam_y, dz=o.pz-in.cam_z;
        const float distance=std::sqrt((dx*dx+dy*dy)+dz*dz);
        const float r=std::sqrt((o.sx*o.sx+o.sy*o.sy)+o.sz*o.sz)/2.0f;
        // Haskell Ord Float max a b = if a <= b then b else a (including NaNs).
        const float radius=c.min_radius <= r ? r : c.min_radius;
        const uint8_t ap=static_cast<uint8_t>((o.state>>4)|(o.state<<4));
        const bool head=ap==2 || (ap>=11 && ap<=17) || ap==39 || (ap>=47 && ap<=52);
        const bool self=o.attached || evict_member(f.self,o.lid);
        f.spine.push_back({o.lid,o.uuid,self || head ? 0.0f : distance,radius});
    }
}
inline void evict_admit(EvictFold& f, const EvictConfig& c) {
    f.admitted.clear(); f.pend_rows.clear(); f.pending=f.pending_before;
    if (!c.repromote_enabled || f.pending_before.empty()) { f.admitted=f.spine; return; }
    for (const auto& r : f.spine) {
        if (r.distance>0 && evict_member(f.pending_before,r.lid)) f.pend_rows.push_back(r);
        else f.admitted.push_back(r);
    }
    std::stable_sort(f.pend_rows.begin(),f.pend_rows.end(),[](const auto& a,const auto& b){return a.distance<b.distance;});
    f.pending.clear();
    for (size_t i=0;i<f.pend_rows.size();++i) {
        if (i<c.repromote_budget) f.admitted.push_back(f.pend_rows[i]);
        else f.pending.push_back(f.pend_rows[i].lid);
    }
    std::sort(f.pending.begin(),f.pending.end());
}
/* [SC-EV C2 v2 lane-HPC 11-25] FREE: true when a run cannot carry output, so spine / admit / drain / state /
 * filter / sort / commit may be skipped. Cap 0 (CREATOR LODS OUT) + no cheap cap -> every band is 0. !ever_acted ->
 * no act was ever dispatched, so no handle left level 0 (a positive level is set only by applying an act) and the
 * staging queue never got an item. Repromote off + pending empty -> admission is the identity. The oracle and
 * reference arms always run the full path. Holds live in a default session; any eviction act in the session
 * (budget set) turns the cut off for the rest of it. */
inline bool evict_cut_ok(const EvictConfig& c, const EvictStageIn& in, bool cheap_empty, bool ever_acted,
                         bool pending_empty) {
    return c.max_level==0 && cheap_empty && !ever_acted && !c.repromote_enabled && !in.oracle && !in.reference
        && pending_empty;
}
inline void evict_nearest(EvictFold& f, EvictStageOut& out, uint32_t sabotage) {
    f.nearest=f.admitted;
    std::stable_sort(f.nearest.begin(),f.nearest.end(),[](const auto& a,const auto& b){return a.uuid<b.uuid;});
    size_t n=0;
    for (size_t i=0;i<f.nearest.size();++i) {
        const auto r=f.nearest[i];
        if (!n || f.nearest[n-1].uuid!=r.uuid) f.nearest[n++]=r;
        else {
            auto& old=f.nearest[n-1];
            out.ties += r.distance==old.distance;
            // Map.fromListWith f invokes f NEW OLD: LATER wins ties. N2 flips <=.
            if (sabotage==2 ? r.distance<old.distance : r.distance<=old.distance) old=r;
        }
    }
    f.nearest.resize(n); out.examined=static_cast<uint32_t>(n);
}
inline void evict_filter(EvictFold& f, const EvictConfig& c, const EvictStageIn& in, EvictStageOut& out) {
    f.survivors.clear(); f.candidates.clear(); f.memo.clear(); f.cheap_capped=0;
    // states is ascending UUID, one resolved live handle per unique input key.
    size_t si=0;
    bool sabotaged=false;
    for (const auto& r:f.nearest) {
        while (si<f.states.size() && evict_uuid(f.states[si].uuid)<r.uuid) ++si;
        if (si==f.states.size() || evict_uuid(f.states[si].uuid)!=r.uuid) continue;
        auto s=f.states[si];
        if (s.level<0) continue;
        ++out.tracked;
        // N4 corrupts the folded copy, NEVER the live handle or oracle input.
        if (in.negctl==4 && !sabotaged) { s.level=(s.level+1)%2; sabotaged=true; }
        int band=evict_lod_for_distance(r.distance,r.radius,c);
        /* [LOD-CHEAP-MED] CREATOR LODS OUT holds every mesh at HIGH (cap 0). A mesh worn ONLY by over-budget avatars
         * gets cap 1 instead: min(1, the distance level), never LOW/LOWEST. The worker's area guard + no-gain skip
         * (mesh_decode.cpp cmGuard) refuse unsafe or useless MEDIUM LODs; a refusal locks the mesh at HIGH. */
        if (c.max_level==0 && !f.cheap_meshes.empty() && evict_member(f.cheap_meshes,r.uuid)) {
            EvictConfig c1=c; c1.max_level=1;
            band=evict_lod_for_distance(r.distance,r.radius,c1);
            f.cheap_capped+=static_cast<uint64_t>(band);
        }
        f.memo.push_back({r.uuid,band}); // every tracked mesh, including all rejects
        if (s.band_memo==band && band==s.level) continue;
        if (s.locked || s.inflight || band==s.level ||
            (s.reserved[0] && in.frame-s.swap_frame<c.cooldown)) continue;
        EvictSurvivor v{r.uuid,r.distance,s.level,band,s.high_count};
        f.survivors.push_back(v);
        if (s.tier==0) f.candidates.push_back(v);
    }
    // Haskell cons over ASC Map.toList reverses the survivor stability input.
    std::reverse(f.survivors.begin(),f.survivors.end());
    std::reverse(f.candidates.begin(),f.candidates.end());
    out.survivors=static_cast<uint32_t>(f.survivors.size());
    out.candidates=static_cast<uint32_t>(f.candidates.size());
}
inline void evict_order(EvictFold& f, const EvictConfig& c, const EvictStageIn& in, EvictStageOut& out) {
    auto less=[](const auto& a,const auto& b){
        const bool ac=a.target>a.current, bc=b.target>b.current;
        return ac!=bc ? ac<bc : a.distance<b.distance;
    };
    // N3 uses the actual unstable algorithm; a fixture must have enough exact ties.
    if (in.negctl==3) std::sort(f.candidates.begin(),f.candidates.end(),less);
    else std::stable_sort(f.candidates.begin(),f.candidates.end(),less);
    for(size_t i=1;i<f.candidates.size();++i)
        out.sort_ties += !less(f.candidates[i-1],f.candidates[i]) && !less(f.candidates[i],f.candidates[i-1]);
    out.dispatched=std::min<uint32_t>(std::min(c.budget,96u),out.candidates);
    for (uint32_t i=0;i<out.dispatched;++i) {
        const auto& v=f.candidates[i];
        auto it=std::lower_bound(f.states.begin(),f.states.end(),v.uuid,
            [](const auto& a,const auto& b){return evict_uuid(a.uuid)<b;});
        out.acts[i]={v.uuid,v.target,v.high_count,it->epoch,(it->reserved2 && v.target==1) ? 1u : 0u,0};
    }
}
