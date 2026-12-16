#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "evict_stage_fold.h"
#include <atomic>
#include <cstdio>
#include <cstdlib>
#include "mesh_cache.h"
#include "draw_builder.h"
#include "renderer_api.h"
#include <windows.h>
#include <stdexcept>
#include <map>

static_assert(sizeof(EvictConfig)==56 && sizeof(EvictStageIn)==40 && sizeof(EvictStageOut)==3976, "stage scalar ABI");
static_assert(sizeof(EvictAct)==40 && sizeof(EvictMemo)==20 && sizeof(EvictObject)==84, "stage row ABI");
static_assert(sizeof(EvictSpine)==28 && sizeof(EvictSurvivor)==32, "oracle row ABI");

namespace {
// PIN_RENDER: reusable frame scratch. No pointer escapes except oracle-only views.
EvictConfig config{12.0f,1.0f,1,96,30,4,96,1,12};
EvictFold fold;
EvictSceneSnapshot scene;
std::vector<uint32_t> query_lids, self_memo, pending;
std::vector<SlimObj> query_objects;
std::vector<EvictUuid> query_meshes, attached;
// [LOD-CHEAP-MED lane-HP 11-18] the meshes EVERY wearer of which is an over-budget (cheap) avatar, sorted unique,
// pushed by the production rigged build (draw_builder.cpp lodCheapMedFeed). EMPTY = budget off / unlimited / opt-out.
// PIN_RENDER: written ONLY by engine_evict_stage_cheap_meshes, which draw_builder.cpp calls from
// engine_skinned_body_splice (render thread, the g_skPending handoff) or the OFF arm's inline build (render
// thread), and read by capture() (render thread). cheap_cross_pubs counts publishes from any OTHER thread than
// the one that last ran engine_evict_stage_run: it must stay 0 (leg bar).
std::vector<EvictUuid> cheap_meshes_in;
std::atomic<uint64_t> cheap_capped_cum{0}, cheap_pubs{0}, cheap_cross_pubs{0};
std::atomic<uint32_t> cheap_run_tid{0};
// E-2 FRUSTSETS (lane-HP 2026-10-30): the three fields capture() reads from a query row, for the
// FOUND in-frustum lids in ascending lid order. Filled from the SlimObj batch (opt-out arm,
// engine_evict_stage_query) or from the one per-drain fold (evict_stage_query_rows): same values.
struct QueryRow { uint32_t lid; uint8_t has; EvictUuid mesh; };
std::vector<QueryRow> query_rows;
std::vector<LodStagedItem> ready;
// Optional content cache (NOT reconcile policy state). Its Haskell producer is
// currently unreachable; the put hook preserves that path if it is called again.
struct CachedLod {
    std::vector<uint8_t> vertices;
    std::vector<uint16_t> indices;
    std::vector<MeshBuffersRange_C> ranges;
    uint64_t used=0;
    uint64_t bytes() const { return vertices.size()+indices.size()*2; }
};
std::map<EvictUuid,CachedLod> synth_cache;
uint32_t self_pass=0;
// [SC-EV C2 v2 lane-HPC 11-25] PIN_RENDER: set at the DISPATCH site (commit, n > 0, both entries); never reset.
// A plain bool, not an atomic: safe ONLY because its one writer (commit, via engine_evict_stage_run or the
// reference arm's engine_evict_stage_commit) and its one reader (the cut decision at the top of
// engine_evict_stage_run) both run on the render thread. A caller on any other thread needs an atomic first.
bool ever_acted=false;
const std::vector<uint32_t> no_lids;   // the cut's capture: the per-lid copy under the shared_lock runs 0 times
std::vector<EvictMemo> memo_dirty;     // [SC-EV C1] the memo rows commit still writes
uint64_t ticks() { LARGE_INTEGER t; QueryPerformanceCounter(&t); return static_cast<uint64_t>(t.QuadPart); }
void sort_unique(std::vector<uint32_t>& v) {
    std::sort(v.begin(),v.end()); v.erase(std::unique(v.begin(),v.end()),v.end());
}
void read_state(MeshBuffersC_S* h, MeshLodState& s) {
    s={}; std::memcpy(s.uuid,h->uuid,16);
    s.level=h->lod_level; s.high_count=h->lod_high_count; s.band_memo=h->lod_band_memo;
    /* [DEDUP C2 arm (a)] a band-carrying handle reads LOCKED when bands own distance. */
    s.locked=(h->lod_locked || dedup_handle_locked_by_bands(h)) ? 1 : 0;
    s.inflight=h->lod_inflight; s.reserved[0]=h->lod_swap_valid;
    s.swap_frame=h->lod_swap_frame; s.epoch=h->promote_epoch.load(std::memory_order_relaxed);
    s.tier=h->tier_state.load(std::memory_order_relaxed);
    s.reserved2=config.synth_enabled && synth_cache.find(evict_uuid(h->uuid))!=synth_cache.end();
}
/* SELFCLOSURE rung 9: env read once. Default ON (opt-out =0), oracle/negctl opt-in. */
static bool g_selfBfsInited=false;
static void selfBfsInit() {
    if(g_selfBfsInited) return;
    g_selfBfsInited=true;
    const char* off=og_getenv("OPENGIRL_SELFCLOSURE_BFS");
    const char* orc=og_getenv("OPENGIRL_SELFCLOSURE_ORACLE");
    const char* neg=og_getenv("OPENGIRL_SELFCLOSURE_NEGCTL");
    if(off && off[0]=='0') g_selfBfsMode=0;
    else if(orc && orc[0]=='1') g_selfBfsMode=2;
    else g_selfBfsMode=1;
    g_selfBfsNegctl=(neg && neg[0]=='1')?1u:0u;
    std::printf("[SELFCLOSURE] mode=%u (0=fixpoint over all parents, 1=manager BFS, 2=BFS+oracle) negctl=%u\n",
                g_selfBfsMode,g_selfBfsNegctl);
    std::fflush(stdout);
}
void capture(const EvictStageIn& in,bool cut) {
    fold.self_before=self_memo; fold.pending_before=pending;
    fold.self_pass=self_pass;
    const bool due=in.avatar && (in.size_jump || (self_pass+1)%config.self_every==0);
    selfBfsInit();
    const bool bfsArm=g_selfBfsMode!=0;
    // [SC-EV C2 v2] a cut run copies no objects: self_live / recompute / BFS / parents are unchanged.
    scene_evict_snapshot(cut ? no_lids : query_lids,self_memo,in.avatar,due,bfsArm,!bfsArm||g_selfBfsMode==2,scene);
    // THE RAIL: scene shared_lock is already RELEASED. All following work is unlocked.
    fold.parents=scene.parents; fold.self_live=scene.self_live; fold.recompute=scene.recompute;
    fold.self_bfs=scene.self_bfs; fold.self_bfs_valid=scene.self_bfs_valid;
    fold.cheap_meshes=cheap_meshes_in;   // [LOD-CHEAP-MED] POD copy; empty at the default budget
    fold.objects.clear(); fold.objects.reserve(scene.objects.size());
    size_t q=0;
    for(const auto& o:scene.objects) {
        while(q<query_rows.size() && query_rows[q].lid<o.localId) ++q;
        EvictObject r{};
        r.lid=o.localId; r.parent=o.parentId; r.uuid=evict_uuid(o.meshID);
        r.px=o.posX; r.py=o.posY; r.pz=o.posZ; r.sx=o.scaleX; r.sy=o.scaleY; r.sz=o.scaleZ;
        r.state=o.state; r.has_mesh=o.hasMeshID;
        if(q<query_rows.size() && query_rows[q].lid==o.localId) {
            r.query_uuid=query_rows[q].mesh; r.query_has_mesh=query_rows[q].has;
        }
        r.attached=evict_member(attached,r.uuid); r.fp_member=evict_member(query_meshes,r.uuid);
        fold.objects.push_back(r);
    }
}
void commit(EvictAct* acts,uint32_t n,const EvictMemo* memo,uint32_t m,uint64_t frame) {
    if(n) ever_acted=true;   // [SC-EV C2 v2] before any dispatch, so a throw below still disarms the cut
    for(uint32_t i=0;i<m;++i)
        if(auto* h=mesh_lookup_by_uuid_impl(memo[i].uuid.data())) h->lod_band_memo=memo[i].band;
    for(uint32_t i=0;i<n;++i) {
        // Resolve at dispatch, never send borrowed handles to the worker pool.
        auto* h=mesh_lookup_by_uuid_impl(acts[i].uuid.data());
        if(!h) throw std::runtime_error("evict handle vanished within render pass");
        // Read at DISPATCH, after earlier inline uploads, like the original go-loop.
        acts[i].epoch=h->promote_epoch.load(std::memory_order_relaxed);
        if(acts[i].inline_swap) {
            auto it=synth_cache.find(acts[i].uuid);
            if(it==synth_cache.end()) throw std::runtime_error("evict synth entry vanished");
            auto& entry=it->second; entry.used=frame;
            // VQUANT: a rigged entry holds decoded 84 B records; they reach the GPU only through
            // the skinned upload (skin_vertex_gpu.h), never as raw vertex bytes.
            const bool rigged=h->is_rigged!=0;   // a ragged rigged entry (size % 84 != 0) uploads nothing -> rc=1
            const auto vb=rigged
                ? (entry.vertices.size()%sizeof(SkinnedPBRVertex) ? INVALID_BUFFER : Renderer_CreateSkinnedBuffer(static_cast<uint32_t>(entry.vertices.size()/sizeof(SkinnedPBRVertex)),
                      reinterpret_cast<const SkinnedPBRVertex*>(entry.vertices.data())))
                : Renderer_CreateBuffer(BufferType::Vertex,static_cast<uint32_t>(entry.vertices.size()),entry.vertices.data());
            const auto ib=Renderer_CreateBuffer(BufferType::Index,static_cast<uint32_t>(entry.indices.size()*2),entry.indices.data());
            int rc=1;
            if(vb && ib) rc=mesh_buffers_swap_active_lod_impl(h,vb,ib,static_cast<uint32_t>(entry.indices.size()),
                entry.ranges.data(),static_cast<uint32_t>(entry.ranges.size()),acts[i].level)==0 ? 0 : 1;
            if(rc) { if(vb) Renderer_DestroyBuffer(vb); if(ib) Renderer_DestroyBuffer(ib); }
            mesh_lod_outcome_impl(acts[i].uuid.data(),frame,rc);
        } else h->lod_inflight=1;
    }
}
/* [LOD-CHEAP-MED] capRowsCum = band-1 rows, cumulative; folded from the production run AND finish_plan (the fixture
 * path), so the bar does not depend on which path ran. Call after evict_filter. */
void cheap_fold_capped() {
    if(fold.cheap_meshes.empty()) return;
    cheap_capped_cum.fetch_add(fold.cheap_capped,std::memory_order_relaxed);
}
void finish_plan(const EvictStageIn& in,EvictStageOut& out) {
    evict_nearest(fold,out,in.negctl);
    evict_filter(fold,config,in,out);
    evict_order(fold,config,in,out);
    cheap_fold_capped();   // [LOD-CHEAP-MED] capRowsCum, fixture path
    out.spine_n=static_cast<uint32_t>(fold.spine.size());
    out.self_n=static_cast<uint32_t>(fold.self.size());
    out.pending_n=static_cast<uint32_t>(fold.pending.size());
    out.deferred_n=config.repromote_enabled && !fold.pending_before.empty() ? out.pending_n : 0;
}
/* [SC-EV C2 v2 lane-HPC 11-25] The cut's ALWAYS-RUN gate: five POD cases through the SAME production fold, on
 * LOCAL state only (no handle, no global, no counter), once per process at the first run. Each case isolates one
 * guard term and states both the guard and whether skipping equals the full path. b-e must be UNEQUAL, so a
 * vacuous case FAILs; a needs 8 tracked rows. a = all HIGH at cap 0 -> cut, equal; b = cap level 1 -> no cut;
 * c = an act earlier in the session (a handle at level 1) -> no cut; d = REPROMOTE_BUDGET=1 -> no cut (decided
 * with pending still empty, so the repromote term alone carries it); e = a cheap mesh -> no cut. FAIL = cut OFF. */
bool cut_case(uint32_t k) {
    const EvictConfig c{12.0f,1.0f,k==1 ? 1u : 0u,96,30,4,1,k==3 ? 1u : 0u,12};
    const EvictStageIn in{100,0,0,0,900,0,0,0,0};
    EvictFold f; f.self_before={900}; f.self_live={900}; f.recompute=false;   // no recompute: no counter moves
    for(uint32_t i=1;i<=8;++i) {
        EvictUuid u{}; u[0]=static_cast<uint8_t>(i); u[15]=static_cast<uint8_t>(255-i);
        EvictObject o{}; o.lid=i; o.uuid=u; o.query_uuid=u; o.has_mesh=o.query_has_mesh=1;
        o.px=20.0f+static_cast<float>(i); o.sx=o.sy=o.sz=1;   // 21-28 m: band 1 under cap 1, band 0 under cap 0
        f.objects.push_back(o);
        MeshLodState s{}; std::memcpy(s.uuid,u.data(),16); s.level=(k==2 && i==1) ? 1 : 0; s.high_count=3;
        s.band_memo=-1; s.epoch=1000+i; f.states.push_back(s);
    }
    if(k==3) f.pending_before={1,2};
    if(k==4) f.cheap_meshes={f.objects[0].uuid};
    evict_build_self(f,in.avatar); evict_build_spine(f,c,in); evict_admit(f,c);
    EvictStageOut o{}; evict_nearest(f,o,0); evict_filter(f,c,in,o); evict_order(f,c,in,o);
    const bool equal=o.dispatched==0 && f.pending==f.pending_before;
    const bool cut=evict_cut_ok(c,in,f.cheap_meshes.empty(),k==2,true);
    return k==0 ? (cut && equal && o.tracked==8) : (!cut && !equal);
}
/* [SC-EV r1 lane-HPC 11-25] opt-out OPENGIRL_EVCUT=0 (default ON; Envy ruling 19:2x, the rung's rescue switch):
 * master's full path verbatim, i.e. no cut (C2) and every memo row written (C1 off). Read once. The gate still
 * runs and prints, so every arm carries the [EVCUT] line; cut_gate() then returns false. */
bool evcut_on() {
    static const bool on=[](){ const char* e=og_getenv("OPENGIRL_EVCUT"); return !(e && e[0]=='0'); }();
    return on;
}
bool cut_gate() {
    static const bool ok=[](){
        char bits[6]={}; bool all=true;
        for(uint32_t k=0;k<5;++k) { const bool p=cut_case(k); bits[k]=p ? '1' : '0'; all=all && p; }
        const bool on=evcut_on();
        std::printf("[EVCUT] gate abcde=%s %s -> cut %s%s (default ON; any eviction act in the session turns it off for the rest of it)\n",
                    bits,all ? "PASS" : "FAIL",all && on ? "ON" : "OFF",on ? "" : " (opt-out OPENGIRL_EVCUT=0)");
        std::fflush(stdout);
        return all && on;
    }();
    return ok;
}
}

/* CREATOR LODS OUT (owner ruling 2026-09-26, leg bands): never coarsen a mesh onto a creator
 * lower LOD. Every level > 0 swap the reconcile dispatches today decodes the creator's own LOD
 * (the synth path has no callers), and creator MEDIUM LODs of body pieces routinely drop whole
 * skin submeshes: a test avatar's legs vanished past 24 m on BoxName, intact with the cap at 0
 * (the 2026-09-26 leg-bands no-repro memo, BoxName). Lower LODs return only from our decimator.
 * Clamping the cap here keeps every mesh at HIGH, the same as OPENGIRL_LOD_MAX_LEVEL=0.
 * Default ON; opt-out OPENGIRL_CREATOR_LODS_OUT=0 restores the Haskell-side cap. */
static bool creatorLodsOut() {
    static const bool on = [](){
        const char* e = og_getenv("OPENGIRL_CREATOR_LODS_OUT");
        return !(e && e[0] == '0');
    }();
    return on;
}
extern "C" RENDERER_API void engine_evict_stage_configure(const EvictConfig* c) {
    if(c) { config=*c; config.budget=std::min(config.budget,96u); config.self_every=std::max(config.self_every,1u); }
    if(c && creatorLodsOut()) {
        std::printf("[LOD-CREATOR-OUT] ON: reconcile max_level %u -> 0 (opt-out OPENGIRL_CREATOR_LODS_OUT=0)\n", config.max_level);
        std::fflush(stdout);
        config.max_level = 0;
    }
}
extern "C" RENDERER_API void engine_evict_stage_query() {
    query_lids.resize(engine_frustum_read_members(nullptr,0));
    engine_frustum_read_members(query_lids.data(),static_cast<uint32_t>(query_lids.size()));
    query_objects.resize(query_lids.size());
    query_objects.resize(scene_get_objects_slim_batch(query_lids.data(),static_cast<uint32_t>(query_lids.size()),
        query_objects.data(),static_cast<uint32_t>(query_objects.size())));
    query_meshes.clear();
    for(const auto& o:query_objects) if(o.hasMeshID) query_meshes.push_back(evict_uuid(o.meshID));
    std::sort(query_meshes.begin(),query_meshes.end());
    query_meshes.erase(std::unique(query_meshes.begin(),query_meshes.end()),query_meshes.end());
    query_rows.clear();
    for(const auto& o:query_objects) query_rows.push_back(QueryRow{o.localId,o.hasMeshID,evict_uuid(o.meshID)});
}
/* E-2 FRUSTSETS (lane-HP 2026-10-30; page memory/lanes/lane-HP_E2_FRUSTSETS_PAGE_2026-10-30.md):
 * the reconcile's query from the ONE per-drain fold (draw_builder.cpp engine_frust_drain_sets)
 * instead of its own SlimObj batch + sort. lids = g_frustumPrev (ascending); found/has/mesh16 are
 * index-aligned (scene_fold_mesh_rows: has = the raw hasMeshID, mesh = the raw meshID bytes, as the
 * slim projection carried them); mids16 = g_fpMids BEFORE the fp NEGCTL pop: sorted-unique meshIDs of
 * the found rows with a mesh, the definition of query_meshes above. PIN_RENDER, render thread. */
extern "C" void evict_stage_query_rows(const uint32_t* lids,uint32_t n,const uint8_t* found,
    const uint8_t* has,const uint8_t* mesh16,const uint8_t* mids16,uint32_t nm) {
    query_lids.assign(lids,lids+n);
    query_rows.clear();
    for(uint32_t i=0;i<n;++i)
        if(found[i]) query_rows.push_back(QueryRow{lids[i],has[i],evict_uuid(mesh16+static_cast<size_t>(16)*i)});
    query_meshes.resize(nm);
    if(nm) std::memcpy(query_meshes.data(),mids16,static_cast<size_t>(nm)*16);
}
/* E-2 oracle: the pre-E-2 query (engine_evict_stage_query's exact steps) into scratch, compared with
 * what evict_stage_query_rows just set. Production state is not touched. negctl: the NEW set loses its
 * smallest member in the compare copy only. Returns bit0 = lid list or rows differ, bit1 = set differs. */
extern "C" uint32_t evict_stage_query_oracle(uint32_t negctl) {
    static std::vector<uint32_t> ref_lids;
    static std::vector<SlimObj> ref_objects;
    static std::vector<EvictUuid> ref_meshes, new_meshes;
    ref_lids.resize(engine_frustum_read_members(nullptr,0));
    engine_frustum_read_members(ref_lids.data(),static_cast<uint32_t>(ref_lids.size()));
    ref_objects.resize(ref_lids.size());
    ref_objects.resize(scene_get_objects_slim_batch(ref_lids.data(),static_cast<uint32_t>(ref_lids.size()),
        ref_objects.data(),static_cast<uint32_t>(ref_objects.size())));
    ref_meshes.clear();
    for(const auto& o:ref_objects) if(o.hasMeshID) ref_meshes.push_back(evict_uuid(o.meshID));
    std::sort(ref_meshes.begin(),ref_meshes.end());
    ref_meshes.erase(std::unique(ref_meshes.begin(),ref_meshes.end()),ref_meshes.end());
    bool rowM = ref_lids!=query_lids || ref_objects.size()!=query_rows.size();
    for(size_t i=0;!rowM && i<ref_objects.size();++i) {
        const auto& a=ref_objects[i]; const auto& b=query_rows[i];
        rowM = a.localId!=b.lid || a.hasMeshID!=b.has || evict_uuid(a.meshID)!=b.mesh;
    }
    new_meshes=query_meshes;
    if(negctl && !new_meshes.empty()) new_meshes.erase(new_meshes.begin());
    const bool setM = new_meshes!=ref_meshes;
    return (rowM ? 1u : 0u) | (setM ? 2u : 0u);
}
extern "C" RENDERER_API void engine_evict_stage_entered(const uint32_t* lids,uint32_t n) {
    if(n) { pending.insert(pending.end(),lids,lids+n); sort_unique(pending); }
}
extern "C" RENDERER_API void engine_evict_stage_attach(const uint8_t* uuids,uint32_t n) {
    attached.clear();
    for(uint32_t i=0;i<n;++i) attached.push_back(evict_uuid(uuids+16*i));
    std::sort(attached.begin(),attached.end());
}
/* [LOD-CHEAP-MED lane-HP 11-18] PIN_RENDER: published on the render thread (see cheap_meshes_in), never from the
 * engine-frame build itself. Sorted unique by the caller; sorted again here (cheap, defensive). n == 0 disarms
 * the cap. The thread check is the PROOF of the PIN claim, printed as crossThreadPubs. */
extern "C" RENDERER_API void engine_evict_stage_cheap_meshes(const uint8_t* uuids,uint32_t n) {
    const uint32_t runTid=cheap_run_tid.load(std::memory_order_relaxed);
    const uint32_t myTid=static_cast<uint32_t>(GetCurrentThreadId());
    cheap_pubs.fetch_add(1,std::memory_order_relaxed);
    if(runTid!=0 && runTid!=myTid) cheap_cross_pubs.fetch_add(1,std::memory_order_relaxed);
    cheap_meshes_in.clear();
    for(uint32_t i=0;i<n;++i) cheap_meshes_in.push_back(evict_uuid(uuids+16*i));
    std::sort(cheap_meshes_in.begin(),cheap_meshes_in.end());
    cheap_meshes_in.erase(std::unique(cheap_meshes_in.begin(),cheap_meshes_in.end()),cheap_meshes_in.end());
}
extern "C" RENDERER_API void engine_evict_stage_cheap_stats(uint64_t* out3) {
    if(!out3) return;
    out3[0]=cheap_capped_cum.load(std::memory_order_relaxed);
    out3[1]=cheap_pubs.load(std::memory_order_relaxed);
    out3[2]=cheap_cross_pubs.load(std::memory_order_relaxed);
}
extern "C" RENDERER_API int32_t engine_evict_stage_commit(EvictAct* a,uint32_t n,
    const EvictMemo* m,uint32_t nm,uint64_t frame) {
    try { if(n>96) return -1; commit(a,n,m,nm,frame); return 0; }
    catch(...) { return -1; }
}
extern "C" RENDERER_API int32_t engine_evict_stage_run(const EvictStageIn* input,EvictStageOut* output) {
    if(!input || !output) return -1;
    cheap_run_tid.store(static_cast<uint32_t>(GetCurrentThreadId()),std::memory_order_relaxed);   // [LOD-CHEAP-MED] proof
    *output={}; auto& out=*output; const auto& in=*input;
    try {
        // [SC-EV C2 v2] decided at run START: every term is known before capture. The gate runs on the first run.
        const bool cut=cut_gate() && evict_cut_ok(config,in,cheap_meshes_in.empty(),ever_acted,pending.empty());
        uint64_t t=ticks(); capture(in,cut); out.span_ticks[0]=ticks()-t;
        out.scene_wait_ns=scene.lock_wait_ns; out.scene_hold_ns=scene.lock_hold_ns;
        t=ticks(); evict_build_self(fold,in.avatar); out.span_ticks[1]=ticks()-t;
        if(fold.recompute && in.avatar && (g_selfBfsRecomputes%50u)==0u) {
            std::printf("[SELFCLOSURE] recomputes=%llu bfsUsed=%llu cmp=%llu mism=%llu self=%zu parentsCopied=%zu mode=%u negctl=%u\n",
                        (unsigned long long)g_selfBfsRecomputes,(unsigned long long)g_selfBfsUsed,
                        (unsigned long long)g_selfBfsCmp,(unsigned long long)g_selfBfsMism,
                        fold.self.size(),fold.parents.size(),g_selfBfsMode,g_selfBfsNegctl);
            std::fflush(stdout);
        }
        if(in.avatar) { ++self_pass; self_memo=fold.self; }
        if(cut) {
            // [SC-EV C2 v2] spans 2-7 + commit skipped. acts / pending / deferred are 0, as master gives under the
            // guard (no act ever dispatched -> master's drain is a no-op). Declared: spine_n / examined / tracked /
            // survivors / candidates / ties read 0, the slim copy rows drop, and the memo stays at its seed.
            fold.spine.clear(); fold.admitted.clear(); fold.pend_rows.clear(); fold.nearest.clear();
            fold.states.clear(); fold.survivors.clear(); fold.candidates.clear(); fold.memo.clear();
            fold.pending=pending; fold.cheap_capped=0;
            out.self_n=static_cast<uint32_t>(fold.self.size()); out.pending_n=static_cast<uint32_t>(pending.size());
            return 0;
        }
        t=ticks(); evict_build_spine(fold,config,in); out.span_ticks[2]=ticks()-t;
        t=ticks(); evict_admit(fold,config); pending=fold.pending; out.span_ticks[3]=ticks()-t;
        // Preserve the old nonempty-input guard on STEP A, without a second stage call.
        // applyReadyLODSwaps' public Haskell shell remains available; this fused entry
        // performs the identical drain/index-order/apply chain internally.
        t=ticks();
        if(!fold.admitted.empty()) {
            ready.resize(config.apply_budget);
            uint32_t n=lod_staging_drain(config.apply_budget,ready.data());
            for(uint32_t i=0;i<n;++i) lod_staging_apply_frame(&ready[i],nullptr,in.frame);
        }
        evict_nearest(fold,out,in.negctl);
        fold.states.clear();
        if(in.oracle || in.reference) {
            // Independent reference census: a buggy C++ spine must not hide the
            // missing candidate's state from the Haskell oracle as well.
            fold.states.resize(mesh_lod_snapshot_impl(nullptr,0));
            mesh_lod_snapshot_impl(fold.states.data(),static_cast<uint32_t>(fold.states.size()));
            for(auto& s:fold.states) s.reserved2=config.synth_enabled && synth_cache.find(evict_uuid(s.uuid))!=synth_cache.end();
            std::sort(fold.states.begin(),fold.states.end(),[](const auto& a,const auto& b){return evict_uuid(a.uuid)<evict_uuid(b.uuid);});
        } else {
            fold.states.reserve(fold.nearest.size());
            for(const auto& r:fold.nearest) if(auto* h=mesh_lookup_by_uuid_impl(r.uuid.data())) {
                MeshLodState s; read_state(h,s); fold.states.push_back(s);
            }
        }
        out.span_ticks[4]=ticks()-t;
        t=ticks(); evict_filter(fold,config,in,out); out.span_ticks[5]=ticks()-t;
        t=ticks(); evict_order(fold,config,in,out); out.span_ticks[6]=ticks()-t;
        cheap_fold_capped();   // [LOD-CHEAP-MED] capRowsCum, production path
        out.spine_n=static_cast<uint32_t>(fold.spine.size()); out.self_n=static_cast<uint32_t>(fold.self.size());
        out.pending_n=static_cast<uint32_t>(pending.size());
        out.deferred_n=config.repromote_enabled && !fold.pending_before.empty() ? out.pending_n : 0;
        t=ticks();
        // [SC-EV C1] write only the memo rows whose band differs from the band_memo evict_filter read for that
        // handle (read on this thread after the drain, no writer in between), so a skipped row would rewrite the
        // same value. memo and states are both ascending UUID: one merge walk, no handle lookup.
        memo_dirty.clear();
        for(size_t i=0,si=0;i<fold.memo.size();++i) {
            const auto& m=fold.memo[i];
            while(si<fold.states.size() && evict_uuid(fold.states[si].uuid)<m.uuid) ++si;
            if(evcut_on() && si<fold.states.size() && evict_uuid(fold.states[si].uuid)==m.uuid
               && fold.states[si].band_memo==m.band) continue;   // OPENGIRL_EVCUT=0: every row, as master
            memo_dirty.push_back(m);
        }
        if(!in.reference) commit(out.acts,out.dispatched,memo_dirty.data(),static_cast<uint32_t>(memo_dirty.size()),in.frame);
        out.span_ticks[7]=ticks()-t;
        return 0;
    } catch(...) { return -1; } // loud error in Haskell, never a silent empty act list
}
extern "C" RENDERER_API const void* engine_evict_stage_debug(uint32_t which,uint32_t* n) {
    if(!n) return nullptr;
#define VIEW(id,v) case id: *n=static_cast<uint32_t>(v.size()); return v.data()
    switch(which) {
        VIEW(0,fold.objects); VIEW(1,fold.parents); VIEW(2,fold.self_before);
        VIEW(3,fold.pending_before); VIEW(4,fold.states); VIEW(5,fold.self);
        VIEW(6,fold.spine); VIEW(7,fold.survivors); VIEW(8,fold.admitted);
        VIEW(9,fold.memo); VIEW(10,fold.self_live);
        case 11: *n=1; return &fold.self_pass;
        VIEW(12,query_meshes);
        VIEW(13,self_memo);
        // D8: POST-dedup rows. VIEW(6) is the PRE-dedup spine, so no existing view
        // can observe WHICH row of a distance tie evict_nearest retained. These rows
        // carry lid, the only field that always differs between the tie candidates.
        VIEW(14,fold.nearest);
        // D11: the POST-admission pending set. VIEW(3) is pending_before; the
        // AFTER state persists across frames and had no view and no column.
        VIEW(15,fold.pending);
        default: *n=0; return nullptr;
    }
#undef VIEW
}
extern "C" RENDERER_API void engine_evict_stage_fixture(uint32_t sabotage,EvictStageOut* output) {
    if(!output) return;
    *output={}; fold=EvictFold{}; query_meshes.clear();
    config={12.0f,1.0f,1,96,30,4,96,1,12};
    EvictStageIn in{100,0,0,0,900,1,1,1,sabotage};
    fold.self_before={900}; fold.self_live={900}; fold.recompute=true;
    fold.parents={{900,0},{901,900},{902,901}};
    // Interleaved distance groups force real sorting, with exact ties in each group.
    // An all-equal input was non-discriminating on this libc++ implementation.
    for(uint32_t i=1;i<=128;++i) {
        EvictUuid u{}; u[0]=static_cast<uint8_t>(i); u[15]=static_cast<uint8_t>(255-i);
        EvictObject o{}; o.lid=i; o.uuid=u; o.query_uuid=u; o.has_mesh=o.query_has_mesh=1;
        o.px=100+static_cast<float>((i*37)%7); o.sx=o.sy=o.sz=1;
        fold.objects.push_back(o);
        MeshLodState s{}; std::memcpy(s.uuid,u.data(),16); s.level=0; s.high_count=3;
        s.band_memo=-1; s.epoch=1000+i; fold.states.push_back(s);
    }
    // N2: same key/distance, later LARGE radius changes the band to HIGH.
    auto tie=fold.objects.front(); tie.lid=200; tie.sx=100; fold.objects.push_back(tie);
    if(sabotage>=100) {
        const uint32_t seed=sabotage-100;
        in.negctl=0;
        for(size_t i=0;i<fold.objects.size();++i) {
            auto& o=fold.objects[i];
            o.px=static_cast<float>((i*17+seed*13)%200);
            o.py=static_cast<float>((i+seed)%7)-3.0f; o.pz=0.125f;
            o.sx=static_cast<float>((i+seed)%9)/8.0f; o.sy=1.125f; o.sz=2.0f;
            if(i==3) o.lid=901; // self descendant: effective distance zero
            if(i==4) o.state=0x20; // skull attachment: effective distance zero
            if((i+seed)%11==0) {
                o.query_has_mesh=0;
                if(i%2) { o.fp_member=1; query_meshes.push_back(o.uuid); }
            }
            if((i+seed)%19==0) o.has_mesh=0;
        }
        std::sort(fold.objects.begin(),fold.objects.end(),[](const auto& a,const auto& b){return a.lid<b.lid;});
        std::sort(query_meshes.begin(),query_meshes.end());
        for(size_t i=0;i<fold.states.size();++i) {
            auto& s=fold.states[i];
            s.level=(i+seed)%13==0 ? -1 : static_cast<int32_t>((i+seed)%2);
            s.band_memo=static_cast<int32_t>((i+seed)%3)-1;
            s.locked=(i+seed)%17==0; s.inflight=(i+seed)%23==0;
            s.tier=(i+seed)%5==0 ? 1u : 0u;
            s.reserved[0]=(i+seed)%3==0;
            const uint64_t stamps[]={0,99,100,101,UINT64_MAX};
            s.swap_frame=stamps[(i+seed)%5];
        }
        // Live-only oracle includes an object whose handle has disappeared.
        fold.states.erase(fold.states.begin()+static_cast<ptrdiff_t>(seed%fold.states.size()));
        fold.pending_before={5,9,12,37,88,103,901};
    }
    evict_build_self(fold,in.avatar); evict_build_spine(fold,config,in); evict_admit(fold,config);
    finish_plan(in,*output);
}
extern "C" RENDERER_API void engine_evict_stage_cache_put(const uint8_t* uuid,const void* vertices,
    uint32_t vertex_bytes,const uint16_t* indices,uint32_t index_count,
    const MeshBuffersRange_C* ranges,uint32_t range_count,uint64_t frame,uint64_t cap) {
    if(!cap || !uuid || !vertices || !indices || !ranges) return;
    const auto key=evict_uuid(uuid);
    auto& e=synth_cache[key];
    const auto* v=static_cast<const uint8_t*>(vertices);
    e.vertices.assign(v,v+vertex_bytes); e.indices.assign(indices,indices+index_count);
    e.ranges.assign(ranges,ranges+range_count); e.used=frame;
    uint64_t bytes=0; for(const auto& kv:synth_cache) bytes+=kv.second.bytes();
    while(bytes>cap && synth_cache.size()>1) {
        auto oldest=synth_cache.end();
        for(auto it=synth_cache.begin();it!=synth_cache.end();++it)
            if(it->first!=key && (oldest==synth_cache.end() || it->second.used<oldest->second.used)) oldest=it;
        if(oldest==synth_cache.end()) break;
        bytes-=oldest->second.bytes(); synth_cache.erase(oldest);
    }
}
extern "C" RENDERER_API void engine_evict_stage_cache_clear() { synth_cache.clear(); }
