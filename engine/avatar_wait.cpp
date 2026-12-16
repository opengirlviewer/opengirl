// PASS 3 persistent asset census. PIN_RENDER, read-only: no scene mutation,
// residency touch, retry, or readiness override. Each snapshot releases its
// lock before the next subsystem is read. Mesh handles are borrowed only on
// the render thread (the sole releaser). Age is the lower bound since this
// observer first saw the same unresolved asset, not a fabricated fetch time.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "texture_manager.h"
#include "scene_object_manager.h"
#include "mesh_cache.h"
#include "scene_graph.h"
#include "draw_builder.h"   /* R93u: engine_visual_r9_snapshot_avatar_diag, same DLL, render thread */
#include "renderer_api.h"   /* LOADGATE v2: Renderer_GetAtlasUsageStats */
#include "ladder_pool.h"    /* [LADDER-LOAD] qpc_ms: the census time on the perf CSV's qpcFrameMs clock */
#include <array>
#include <map>
#include "avatar_wait_w2c.h"   /* [M6k-W2c] the pressure loadgate's texture rule (pure; QC selftest) */
#include "avatar_wait_stall.h" /* [REV3] load-window close term A, the stalled avatar (pure; QC selftest) */
#include <set>
#include <vector>
#include <chrono>
#include <cstring>
#include <cstdio>
#include <cstdlib>
#include <algorithm>
#include <string>
#include <unordered_map>
#include <atomic>
#include <unordered_set>
#include <mutex>   /* [M6k-W2] budget-decision registry */
#include "log_mask.h"

// VQUANT probe load gate: the last census, published for readers on any thread. waiting is
// UINT32_MAX until the first census. Written only here (render thread).
std::atomic<uint64_t> g_avwaitFrame{0};
std::atomic<uint32_t> g_avwaitWaiting{UINT32_MAX}, g_avwaitTotal{0}, g_avwaitNotreq{0}, g_avwaitDrawn{0};
void avatarWaitLastCensus(uint64_t& frame, uint32_t& waiting, uint32_t& total, uint32_t& notreq, uint32_t& drawn) {
    frame = g_avwaitFrame.load(std::memory_order_relaxed); waiting = g_avwaitWaiting.load(std::memory_order_relaxed);
    total = g_avwaitTotal.load(std::memory_order_relaxed); notreq = g_avwaitNotreq.load(std::memory_order_relaxed);
    drawn = g_avwaitDrawn.load(std::memory_order_relaxed);
}

/* MAT S2 "MAPS-AFTER-LOAD" (lane-MAT 2026-10-30; Yeuph's yes to (i): avatars' bump / shine maps may arrive a few seconds
 * after the scene counts as loaded). The frame of the FIRST census that is tight-0 (v2 waiting 0, >= 1 avatar, no
 * snapshot errors) AND holds the PRESSURE LOADGATE in the same call, with the held avatar maps already outside both
 * (g_mapHeld below; never requested, so never pending), so the hold cannot keep its own release census from coming
 * (A2's circularity) and the release cannot delay the load it waited for. 0 = none yet. Sticky for the process:
 * the one consumer, the Haskell map hold (AssetCollect matS2HoldOpen), opens once and never re-arms. Written only by
 * the census (hs-render); read by the request phase on the same thread (engine_avwait_first_v2_zero, below). */
std::atomic<uint64_t> g_avwaitFirstV2Zero{0};

namespace {
using Id = std::array<uint8_t, 16>;
struct IdHash {
    size_t operator()(const Id& id) const {
        uint64_t a,b; std::memcpy(&a,id.data(),8); std::memcpy(&b,id.data()+8,8);
        a ^= b + 0x9e3779b97f4a7c15ull + (a<<6) + (a>>2);
        a ^= a>>30; a *= 0xbf58476d1ce4e5b9ull; a ^= a>>27;
        return static_cast<size_t>(a ^ (a>>31));
    }
};
using IdSet = std::unordered_set<Id,IdHash>;
bool enabled() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_AVWAIT"); return !e || std::atoi(e)!=0; }(); return on; }
/* [REV3 lane M 10-20] load-window close term A (avatar_wait_stall.h): default ON; OPENGIRL_AVWAIT_STALL=0 opts out (the
 * replay's NEGCTL arm: the tracker still runs and prints stalledAv, but no avatar is counted complete). */
bool stallOn() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_AVWAIT_STALL"); return !(e && e[0]=='0' && e[1]=='\0'); }(); return on; }
/* [REV3b lane M 10-20] capture-exclusion inheritance (avwait_w2c::inherits_capture_exclusion): default ON;
 * OPENGIRL_AVWAIT_CAPINHERIT=0 opts out (its own NEG arm: textures of cap-excluded meshes count as waiting, as before). */
bool capInheritOn() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_AVWAIT_CAPINHERIT"); return !(e && e[0]=='0' && e[1]=='\0'); }(); return on; }
/* [REV3c lane M 10-20] the SHED class (avwait_w2c::shed_budget): default ON; OPENGIRL_AVWAIT_TEXSHED=0 opts out (its NEG arm:
 * shed textures stay notreq_other, as in Rev 3b; texshed / texshed_fp still print, as witnesses). */
bool texShedOn() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_AVWAIT_TEXSHED"); return !(e && e[0]=='0' && e[1]=='\0'); }(); return on; }
std::set<Id> displayedClouds;
Id idOf(const uint8_t* p) { Id id{}; std::memcpy(id.data(), p, 16); return id; }
Id parse(const char* s) {
    Id id{}; unsigned i = 0;
    while (*s && i < 16) {
        if (*s == '-') { ++s; continue; }
        char byte[3] = {s[0], s[1], 0};
        id[i++] = static_cast<uint8_t>(std::strtoul(byte, nullptr, 16)); s += 2;
    }
    return id;
}
std::string shortId(const Id& id) {
    char s[9]; std::snprintf(s, sizeof(s), "%02x%02x%02x%02x", id[0], id[1], id[2], id[3]); return s;
}
std::string fullId(const Id& id) {
    char s[37];
    std::snprintf(s, sizeof(s), "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x",
        id[0],id[1],id[2],id[3],id[4],id[5],id[6],id[7],id[8],id[9],id[10],id[11],id[12],id[13],id[14],id[15]);
    return s;
}
// An avatar's key as it goes into the log: av#xxxx (log_mask.h; the same tag the Haskell log prints).
std::string avTag(const Id& id) { return bgMaskAvatarId(fullId(id)); }
double nowMs() { return std::chrono::duration<double, std::milli>(
    std::chrono::steady_clock::now().time_since_epoch()).count(); }
// Protocol bake placeholders, same mapping as our draw/readiness resolver.
const std::map<Id, unsigned> bakeSlots = {
    {parse("5a9f4a74-30f2-821c-b88d-70499d3e7183"),8},
    {parse("ae2de45c-d252-50b8-5c6e-19f39ce79317"),9},
    {parse("24daea5f-0539-cfcf-047f-fbc40b2786ba"),10},
    {parse("52cc6bb6-2ee5-e632-d3ad-50197b1dcb8a"),11},
    {parse("43529ce8-7faa-ad92-165a-bc4078371687"),19},
    {parse("09aac1fb-6bce-0bee-7d44-caac6dbb6c63"),20},
    {parse("ff62763f-d60a-9855-890b-0c96f8f8cd98"),40},
    {parse("8e915e25-31d1-cc95-ae08-d58a47488251"),41},
    {parse("9742065b-19b5-297c-858a-29711d539043"),42},
    {parse("03642e83-2bd1-4eb9-34b4-4c47ed586d2d"),43},
    {parse("edd51b77-fc10-ce7a-4b3d-011dfc349e4f"),44}};
const Id white = parse("5748decc-f629-461c-9a36-a35a221fe21f");
const Id plywood = parse("89556747-24cb-43ed-920b-47caed15465f");
template<class F> IdSet snapshot(F fn) {
    // Some existing APIs report written count, others required count. Grow on
    // equality too, so neither convention can silently truncate this census.
    std::vector<Id> ids(1024);
    for (;;) {
        const auto n = fn(reinterpret_cast<uint8_t*>(ids.data()), static_cast<uint32_t>(ids.size()));
        if (n < ids.size()) { ids.resize(n); IdSet out; out.reserve(n); out.insert(ids.begin(),ids.end()); return out; }
        ids.resize(std::max<size_t>(ids.size()*2, n+1));
    }
}
}

/* [DECIM-PROBE] the last census, for a probe's load gate: the same published census as the VQUANT
 * probe's (g_avwait*, above). waiting is UINT32_MAX until the first census, so a gate that reads it
 * before any census refuses rather than passes. */
void avatarWaitLastCensus(uint64_t& frame, uint32_t& waiting, uint32_t& total) {
    uint32_t notreq = 0, drawn = 0;
    avatarWaitLastCensus(frame, waiting, total, notreq, drawn);
}

/* [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness (prereg M6 22:0x 3a). Envy's ruling: "the witness must record the
 * budget DECISION event itself, not infer 'budget' from 0 in flight". Every site that decides NOT to request, admit,
 * upload or keep an asset because of a budget logs the decision (asset -> reason, frame, global order stamp), and the
 * census below splits each avatar's missing assets into budget-deferred (by reason) and the rest. Producers:
 *   the mesh pump (MeshCache.requestMeshesPumpMode): ONE epoch per call, no per-uuid write -- the engine filter
 *     stashes its NEEDED list (mesh_pump_filter_impl) and the pump commits it with its published count and reason;
 *   off-frustum avatar admission refusals (AvatarResidency), the staging-drain atlas-full park and the warm
 *     cold-drop (MeshCache): per-uuid records here;
 *   the staging push cap (mesh_cache.cpp) and the texture VRAM latch / admission gate (TextureManager): held by
 *     their owners and read by the census.
 * The latest decision wins. Freshness: pump, admission and cold-drop 90 frames (the pump republishes at least every
 * 30, admission runs every 8), atlas-full 240 (its park retries after 120), push refusals 1 s, texture holds only
 * from this frame's processQueue. PIN_RENDER (every producer and the census run on hs-render); the mutex only guards
 * a future off-thread caller. Always on: O(1) per pump call, one scan per 120-frame census. */
namespace {
enum BdReason : uint8_t { kBdNone = 0, kBdPumpQueued = 1, kBdAtlasTaper = 2, kBdAtlasPause = 3, kBdStagingPark = 4,
                          kBdAtlasFull = 5, kBdHostEvict = 6, kBdAdmitRelease = 7, kBdAdmitHold = 8, kBdAdmitNres = 9,
                          kBdTexLatch = 10, kBdTexAdmit = 11, kBdStagingFull = 12, kBdMeshDeferred = 13,
                          kBdTexShed = 14,   /* [REV3c] census-only: a live tombstone + an off-frustum owner, never a registry record */
                          kBdCount = 15 };
const char* const kBdName[kBdCount] = {"none", "pumpQueued", "atlasTaper", "atlasPause", "stagingPark", "atlasFull",
    "hostEvict", "admitRelease", "admitHold", "admitNres", "texLatch", "texAdmit", "stagingFull", "meshDeferred", "texShed"};
bool bdIsBudget(uint8_t r) { return r >= kBdAtlasTaper && r < kBdCount; }   /* kBdPumpQueued = published: pending */
uint64_t bdWindow(uint8_t r) { return r == kBdAtlasFull ? 240u : 90u; }
struct BdRec { uint8_t reason; uint64_t frame; uint64_t seq; };
struct BdEpoch { std::vector<uint8_t> ids; uint32_t nNeeded = 0, published = 0; uint8_t reason = kBdNone; uint64_t frame = 0, seq = 0; };
std::mutex g_bdMutex;
std::atomic<uint64_t> g_bdFrame{0};                /* last engine frame seen here: the stamp of Haskell-side records */
uint64_t g_bdSeq = 0;                              /* global decision order */
std::unordered_map<Id, BdRec, IdHash> g_bdMesh;    /* request side: admission refusals, cold-drops */
std::unordered_map<Id, BdRec, IdHash> g_bdStaged;  /* upload side: atlas-full parks */
std::vector<BdEpoch> g_bdPump;                     /* [0] = the last full republish, then the deltas since it (<= 32) */
std::vector<uint8_t> g_bdRecycleN, g_bdRecycleP;   /* used buffers handed back to the filter stash (keep capacity) */
uint64_t g_plFirstHold = 0;
/* [M6k-W2c] request latency of textures on LOADED meshes that nobody requested: first census frame seen in that state. */
std::map<Id, uint64_t> g_texNotreqSince;                        /* first census frame the loadgate held; 0 = not yet */

void bdReset() {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    g_bdMesh.clear(); g_bdStaged.clear(); g_bdPump.clear(); g_plFirstHold = 0;
}

/* Census side, one pass per container: the latest fresh decision for each missing avatar mesh in `best` (pump epochs
 * in order, then the registry), and which staged meshes sit in an atlas-full park. Prunes records past any window. */
void bdCollect(uint64_t frame, std::unordered_map<Id, BdRec, IdHash>& best, const IdSet& staged, IdSet& stagedParked) {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    const auto fresh = [frame](uint8_t r, uint64_t f) { return f + bdWindow(r) >= frame; };
    for (const BdEpoch& e : g_bdPump) {
        if (!fresh(kBdAtlasTaper, e.frame)) continue;               /* every pump reason shares one window */
        const size_t n = e.ids.size() / 16;
        for (size_t i = 0; i < n; ++i) {
            const auto it = best.find(idOf(e.ids.data() + 16 * i));
            if (it == best.end() || it->second.seq > e.seq) continue;   /* a re-stamp shares one seq: later epoch wins */
            uint8_t r = kBdStagingPark;
            if (i < e.published) r = kBdPumpQueued;
            else if (i < e.nNeeded) r = e.reason;
            it->second = BdRec{r, e.frame, e.seq};
        }
    }
    for (auto& kv : best) {
        const auto it = g_bdMesh.find(kv.first);
        if (it != g_bdMesh.end() && it->second.seq > kv.second.seq && fresh(it->second.reason, it->second.frame))
            kv.second = it->second;
    }
    for (const Id& id : staged) {
        const auto it = g_bdStaged.find(id);
        if (it != g_bdStaged.end() && fresh(it->second.reason, it->second.frame)) stagedParked.insert(id);
    }
    const auto prune = [frame](std::unordered_map<Id, BdRec, IdHash>& m) {
        for (auto it = m.begin(); it != m.end(); ) { if (it->second.frame + 600 < frame) it = m.erase(it); else ++it; }
    };
    prune(g_bdMesh); prune(g_bdStaged);
}

std::string bdReasonList(const std::array<unsigned, kBdCount>& c) {
    std::string s;
    for (unsigned r = 0; r < kBdCount; ++r) {
        if (!c[r] || !bdIsBudget(static_cast<uint8_t>(r))) continue;
        if (!s.empty()) s += ',';
        s += kBdName[r]; s += ':'; s += std::to_string(c[r]);
    }
    return s.empty() ? std::string("-") : s;
}
/* [M6k-W2b lane M 10-02] CAPTURE-LIMITED assets (Envy 22:5x): asset -> kind (1 mesh, 2 tex/sculpt, 3 bake, 4 other) for
 * every asset the replay logged [REPLAY-MISS] (absent from the capture). Written by the fetch paths (any thread, under
 * g_bdMutex), read once per census. Never pruned: a capture miss is permanent for the session. */
std::unordered_map<Id, uint8_t, IdHash> g_capMiss;
/* MAT S2: the AVATAR map-only textures the request phase withholds (engine_avwait_map_hold_set); empty once the hold
 * opens. g_mapReleased = the set at the release, pruned as its members turn resident / failed / dropped: the census's
 * relLeft witness (no starvation). Under g_bdMutex; both writers and the census run on hs-render (PIN_RENDER). */
IdSet g_mapHeld, g_mapReleased;
}

/* MAT S2 Haskell -> engine: the held set, replaced whole (open = 0), or the hold opened (open = 1: the held set becomes
 * the released set and the census stops excluding anything). */
extern "C" RENDERER_API void engine_avwait_map_hold_set(const uint8_t* uuids16, uint32_t n, uint8_t open) {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    if (open) { g_mapReleased.insert(g_mapHeld.begin(), g_mapHeld.end()); g_mapHeld.clear(); return; }
    g_mapHeld.clear();
    for (uint32_t i = 0; uuids16 && i < n; ++i) g_mapHeld.insert(idOf(uuids16 + 16 * static_cast<size_t>(i)));
}
/* MAT S2 engine -> Haskell: the release census frame (g_avwaitFirstV2Zero); 0 = none yet. OPENGIRL_AVWAIT=0 runs no
 * census, so nothing could release or exclude: it reads 1 and the hold opens at once (its open line shows censusF=1). */
extern "C" RENDERER_API uint64_t engine_avwait_first_v2_zero() {
    if (!enabled()) return 1;
    return g_avwaitFirstV2Zero.load(std::memory_order_relaxed);
}

/* [M6k-W2b] Haskell -> engine: one asset the replay could not serve (absent from the capture). */
extern "C" RENDERER_API void engine_capture_miss_note(const uint8_t* uuid16, uint8_t kind) {
    if (!uuid16) return;
    std::lock_guard<std::mutex> lk(g_bdMutex);
    g_capMiss.emplace(idOf(uuid16), kind);
}

/* Haskell -> engine: one budget decision for n meshes (16 B each). kBdAtlasFull is an upload-side (staged) record. */
extern "C" RENDERER_API void engine_budget_note_mesh(uint8_t reason, const uint8_t* uuids, uint32_t n) {
    if (!uuids || n == 0 || !bdIsBudget(reason)) return;
    std::lock_guard<std::mutex> lk(g_bdMutex);
    auto& m = (reason == kBdAtlasFull) ? g_bdStaged : g_bdMesh;
    const BdRec rec{reason, g_bdFrame.load(std::memory_order_relaxed), ++g_bdSeq};
    for (uint32_t i = 0; i < n; ++i) m[idOf(uuids + 16 * static_cast<size_t>(i))] = rec;
}

/* Haskell -> engine: the mesh pump's decision for this call. mode 0 = full republish (replaces the epochs), 1 = an
 * arrival delta (prepended to the queue; appended here, so it wins over the full list), 2 = paused (nothing published:
 * every listed entry is re-stamped deferred by `reason`). fromEngine = the engine filter ran this call and its stash
 * is the list; otherwise `needed` is (the Haskell arm). The first `published` entries went to the workers, the rest
 * of the needed list was deferred by `reason`, and the stash's parked tail is kBdStagingPark. */
extern "C" RENDERER_API void engine_budget_mesh_pump(uint8_t mode, uint32_t published, uint8_t reason,
                                                     uint8_t fromEngine, const uint8_t* needed, uint32_t nNeeded) {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    const uint64_t f = g_bdFrame.load(std::memory_order_relaxed), s = ++g_bdSeq;
    if (mode == 2) {
        for (BdEpoch& e : g_bdPump) { e.published = 0; e.reason = reason; e.frame = f; e.seq = s; }
        return;
    }
    BdEpoch e; e.reason = reason; e.frame = f; e.seq = s;
    if (fromEngine) {
        std::vector<uint8_t> parked;
        e.ids.swap(g_bdRecycleN); e.ids.clear();
        parked.swap(g_bdRecycleP); parked.clear();
        mesh_pump_stash_swap_impl(e.ids, parked);         /* e.ids = NEEDED in wanted order; parked = park-only */
        e.nNeeded = static_cast<uint32_t>(e.ids.size() / 16);
        e.ids.insert(e.ids.end(), parked.begin(), parked.end());
        g_bdRecycleP.swap(parked);
    } else if (needed && nNeeded) {
        e.ids.assign(needed, needed + 16 * static_cast<size_t>(nNeeded));
        e.nNeeded = nNeeded;
    }
    e.published = std::min<uint32_t>(published, e.nNeeded);
    if (mode == 0) {
        if (!g_bdPump.empty()) g_bdRecycleN.swap(g_bdPump.front().ids);
        g_bdPump.clear();
    } else if (g_bdPump.size() >= 33) {
        g_bdPump.erase(g_bdPump.begin() + 1);             /* keep the full list, drop the oldest delta */
    }
    g_bdPump.push_back(std::move(e));
}

void engine_avatar_wait_clouds(const uint8_t* uuids, uint32_t count) {
    if (!enabled()) return;
    displayedClouds.clear();
    for (uint32_t i=0;i<count;++i) displayedClouds.insert(idOf(uuids+16*i));
}

void engine_avatar_wait(uint64_t frame, TextureManager& tm, const SceneGraph* scene) {
    g_bdFrame.store(frame, std::memory_order_relaxed);   /* [M6k-W2] the frame stamp of Haskell-side budget decisions */
    if (!enabled() || frame == 0 || frame % 120 != 0) return;
    static uint64_t lastEmitted = ~0ull;
    if (frame == lastEmitted) return;
    lastEmitted = frame;
    const double started = nowMs();
    const auto resident = snapshot([&](uint8_t* p,uint32_t n){return tm.snapshotResolved(p,n);});
    const auto inflight = snapshot([&](uint8_t* p,uint32_t n){return tm.snapshotInFlight(p,n);});
    const auto failed = snapshot([&](uint8_t* p,uint32_t n){return tm.snapshotFailed(p,n);});
    const auto dropped = snapshot([&](uint8_t* p,uint32_t n){return tm.snapshotPermanentlyDropped(p,n);});
    const auto meshFlight = snapshot(mesh_snapshot_inflight_impl);
    const auto meshStaged = snapshot(mesh_snapshot_staged_impl);
    const auto meshDrop = snapshot(mesh_snapshot_dropped_impl);
    /* LOADGATE v2 census, ported by lane-LB 2026-10-10 from lane A dba4dc48 (v2, Envy ruling 09-30) + 1a8ca394 (atlas
     * counts, Envy 10-02). The reason a missing asset was never requested: "full scene load" = the owner's protected set
     * (on-frustum AND within draw distance). A never-requested asset counts when it is on-frustum and nothing gates its
     * request (reason none) or only atlas pressure does (reason atlas: the pump's nearest-first budget at pressure >= 0.80).
     * Off-frustum (the demand-driven frustum gate) is reported, not counted. fp = the engine's in-frustum mesh set from
     * the last query build; an empty set = cold start = the fetch gate is open, so nothing is attributed to it. A
     * never-requested TEXTURE takes its OWNER PART's mesh reason. Port delta vs lane A: capture-limited assets (capMiss,
     * [M6k-W2b], empty on live circuits) leave the v2 accounting, as the LOADGATE v2 definition excludes capture-missing
     * assets; their count is printed as v2capx. */
    const auto fpSet = snapshot(engine_fp_members);
    uint32_t atVU = 0, atVC = 0, atIU = 0, atIC = 0, atVF = 0, atIF = 0, atVS = 0, atIS = 0;
    Renderer_GetAtlasUsageStats(&atVU, &atVC, &atIU, &atIC, &atVF, &atIF, &atVS, &atIS);
    const double atlasP = std::max(atVC ? (double)atVU / atVC : 0.0, atIC ? (double)atIU / atIC : 0.0);
    const bool atlasGate = atlasP >= 0.80;
    unsigned sumNrNone = 0, sumNrOff = 0, sumNrAtlas = 0, sumTrNone = 0, sumTrOff = 0, sumTrAtlas = 0, sumTrMesh = 0,
             waitingV2 = 0, sumV2Capx = 0;
    std::unordered_map<Id, bool, IdHash> pending;
    for (const auto& p : tm.snapshotWaitUploads()) pending.emplace(idOf(p.id.data), p.inFrustum);
    // Existing bulk API: one leaf lock, borrowed pointers remain valid on the
    // sole mesh-releasing render thread. Avoid one lock/probe per scene part.
    static std::vector<Id> meshIds(8192);
    static std::vector<MeshBuffersC_S*> meshPtrs(8192);
    uint32_t meshCount=0;
    for (;;) {
        meshCount=mesh_snapshot_resolved_pairs_impl(reinterpret_cast<uint8_t*>(meshIds.data()),meshPtrs.data(),static_cast<uint32_t>(meshIds.size()));
        if (meshCount<=meshIds.size()) break;
        meshIds.resize(meshCount+1);meshPtrs.resize(meshCount+1);
    }
    std::unordered_map<Id,MeshBuffersC_S*,IdHash> meshes;
    meshes.reserve(meshCount);
    for (uint32_t i=0;i<meshCount;++i) meshes.emplace(meshIds[i],meshPtrs[i]);
    static std::vector<CSceneObject> avatars(64);
    static std::vector<CAvatarWaitPart> parts(16384);
    uint32_t avatarCount=0, partCount=0, snapshotErrors=0;
    for (;;) {
        snapshotErrors = scene_avatar_wait_snapshot(avatars.data(),static_cast<uint32_t>(avatars.size()),
            parts.data(),static_cast<uint32_t>(parts.size()),&avatarCount,&partCount);
        if (avatarCount<=avatars.size() && partCount<=parts.size()) break;
        avatars.resize(std::max<size_t>(avatars.size(),avatarCount+1));
        parts.resize(std::max<size_t>(parts.size(),partCount+1));
    }
    std::sort(avatars.begin(), avatars.begin()+avatarCount, [](const auto& a,const auto& b){return std::memcmp(a.fullId,b.fullId,16)<0;});
    std::map<uint32_t, std::vector<const CAvatarWaitPart*>> grouped;
    for (uint32_t i=0; i<partCount; ++i) grouped[parts[i].avatarLid].push_back(&parts[i]);
    const double snapped=nowMs();
    // Key by full avatar+asset UUID and class, never by the printed prefix/LID.
    using Key = std::pair<Id, std::pair<char, Id>>;
    static std::map<Key, double> since;
    std::map<Key, double> next;
    /* [REV3] the stall tracker per WAITING avatar; an avatar that completes or leaves the scene drops its track */
    using StallKey = std::pair<char, Id>;
    static std::unordered_map<Id, avwait_stall::Track<StallKey>, IdHash> stallTrack;
    std::unordered_map<Id, avwait_stall::Track<StallKey>, IdHash> stallNext;
    /* [REV3 witness, Envy 10-20 reading (3)] unstallRecv: avatars once marked stalled that LATER received an asset missing
     * when they stalled (a false stall), cumulative for the session; one [AVWAIT-UNSTALL] line each. */
    static uint64_t unstallRecv = 0;
    const auto noteUnstall = [&](const Id& avId, const char* how) {
        ++unstallRecv;
        std::printf("[AVWAIT-UNSTALL] f=%llu uuid=%s how=%s unstallRecv=%llu\n", static_cast<unsigned long long>(frame),
                    avTag(avId).c_str(), how, static_cast<unsigned long long>(unstallRecv));
    };
    /* [REV3b] FT-AVATAR: the census-wide one-way count of first-time leaves from notreq (avatar_wait_stall.h FirstLeaves) */
    static avwait_stall::FirstLeaves<StallKey> ftLeaves;
    std::set<StallKey> ftNow, ftMiss;   /* this census: the notreq assets of every waiting avatar's missing set; that union */
    /* [REV3c] SPINBACK, descriptive and ungated (Envy 03:5x side lead; the owner's 10-13 zero-pop-in rule): an avatar seen
     * COMPLETE at an earlier census that later shows display_cloud=1. One [AVWAIT-SPINBACK] line when that starts (with its
     * warm count) and one when display_cloud returns to 0; cloudFrames is census-granular (a multiple of 120). */
    struct SpinRec { uint64_t completeF = 0, cloudF = 0; bool inCloud = false; };
    static std::unordered_map<Id, SpinRec, IdHash> spinback;
    static uint64_t spinStarts = 0, spinEnds = 0;
    static uint64_t previousFrame = 0;
    if (frame < previousFrame) { since.clear(); bdReset(); stallTrack.clear(); unstallRecv = 0; ftLeaves = {};   /* [M6k-W2] frames restarted: old stamps would read fresh */
                                 spinback.clear(); spinStarts = spinEnds = 0; }                                 /* [REV3c] */
    previousFrame = frame;
    unsigned waiting = 0, cloudDrawn = 0, cloudNoDraw = 0, drawnAvatars = 0, notreqSum = 0, animeshExcluded = 0;
    /* [M6p lane M 10-03] LOADGATE notreqProtected (dispatcher 05:3x, Envy ruling): an avatar is PROTECTED when any part's
     * mesh is in the governor's on-frustum-within-DD set (engine_fp_contains, the same call the ladder trim rule makes).
     * Witness only: notreq / sumWaiting / realWaiting and every gate input are unchanged. fpGen=0 = fp never built (VOID). */
    const bool fpLive = engine_fp_gen() != 0;
    unsigned protAvatars = 0, protWaiting = 0;
    unsigned notreqProtMesh = 0, notreqProtMeshPause = 0;   /* [C5] */
    std::vector<unsigned> avNotreqV; std::vector<bool> avProtV;
    /* [M6k-W2 lane M 10-02] PRESSURE LOADGATE inputs: the latest logged budget decision for every missing avatar mesh,
     * the staged meshes in an atlas-full park, the claimed meshes whose staging push the byte / depth cap refused in
     * the last second, and the pending uploads this frame's processQueue held for the VRAM budget. */
    std::unordered_map<Id, BdRec, IdHash> bdBest;
    for (uint32_t i=0; i<partCount; ++i) {
        const Id mid=idOf(parts[i].meshId);
        if (!meshes.count(mid)) bdBest.emplace(mid, BdRec{kBdNone, 0, 0});
    }
    IdSet stagedParked;
    bdCollect(frame, bdBest, meshStaged, stagedParked);
    std::unordered_map<Id, uint8_t, IdHash> capMiss;   /* [M6k-W2b] snapshot of the capture-limited assets */
    IdSet mapHeld, heldSeen; size_t mapRelLeft = 0;   /* MAT S2: the held avatar maps; those met on a part; released, not yet in */
    {
        std::lock_guard<std::mutex> lk(g_bdMutex);
        capMiss = g_capMiss;
        mapHeld = g_mapHeld;
        for (auto it = g_mapReleased.begin(); it != g_mapReleased.end(); )
            if (resident.count(*it) || failed.count(*it) || dropped.count(*it)) it = g_mapReleased.erase(it); else ++it;
        mapRelLeft = g_mapReleased.size();
    }
    const auto pushRefused = snapshot([](uint8_t* p, uint32_t n){ return mesh_staging_refused_snapshot_impl(p, n, 1000u); });
    std::unordered_map<Id, uint8_t, IdHash> texHeld;
    {
        uint64_t heldFrame = 0;
        std::vector<TexUUID> heldLatch, heldAdmit;
        tm.snapshotBudgetHeld(heldFrame, heldLatch, heldAdmit);
        if (heldFrame == frame) {
            for (const auto& u : heldLatch) texHeld[idOf(u.data)] = kBdTexLatch;
            for (const auto& u : heldAdmit) texHeld[idOf(u.data)] = kBdTexAdmit;
        }
    }
    unsigned plPending = 0, plBudgetAv = 0, plNrBudget = 0, plNrOther = 0, plPumpQ = 0;
    unsigned plCapExcluded = 0, plCapComplete = 0;   /* [M6k-W2b] */
    unsigned plStalled = 0, plStalledQueued = 0; std::string stuck;   /* [REV3] term A: stalled avatars (complete when stallOn) */
    unsigned plTexMeshDeferred = 0, plTexReqOver60 = 0; uint64_t plTexReqLatMax = 0; std::set<Id> texNotreqNow;   /* [M6k-W2c] */
    unsigned plCapInherit = 0;   /* [REV3b] textures excluded by inheritance */
    unsigned plTexShed = 0, plTexShedFp = 0, plShedAv = 0;   /* [REV3c] shed-off (budget) / shed-on-frustum (report) / budget avatars a shed counted in */
    std::array<unsigned, kBdCount> plReasons{};
    /* [REV3b] FT-AVATAR census start: did an asset notreq at the last census leave notreq for the first time? The predicate
     * restates the loop's per-asset state: a mesh is missing when not in `meshes`, a texture when not resident or failed
     * (the part loop skips those before missingTex), and a missing asset is notreq when its chain below reaches the notreq
     * branch (mesh: not staged, in flight or dropped; texture: not pending, in flight or dropped), where ftNow is filled.
     * Every set read here is built before this point. One value for every avatar's step(). */
    const bool ftAdv = avwait_stall::ft_advance(ftLeaves, [&](const StallKey& k) {
        const Id& id = k.second;
        if (k.first == 'm') return !meshes.count(id) && !meshStaged.count(id) && !meshFlight.count(id) && !meshDrop.count(id);
        return !resident.count(id) && !failed.count(id) && !pending.count(id) && !inflight.count(id) && !dropped.count(id);
    });
    for (uint32_t ai=0; ai<avatarCount; ++ai) {
        const auto& av=avatars[ai];
        const Id avId = idOf(av.fullId);
        std::set<Id> missingMesh, missingTex, bakeMissing, warmMeshes;
        std::set<Id> texOnLoaded, budgetMesh;                 /* [M6k-W2c] */
        std::map<Id, std::vector<Id>> texMeshes;              /* [M6k-W2c] texture -> its parts' MISSING meshes */
        /* LOADGATE v2: who owns each missing texture. 0 = a resident part in fp (or fp cold), 1 = a resident part off fp,
         * 2 = a part whose mesh is missing (inherits that mesh's reason below), 3 = a bake-resolved slot. */
        std::vector<std::pair<Id, std::pair<Id, uint8_t>>> texOwners;
        unsigned body=0, warm=0, excludedParts=0;
        bool avProt=false;                                    /* [M6p] */
        for (const auto* pp : grouped[av.localId]) {
            const auto& part=*pp;
            /* ANIMESH (lane D re-gate 2026-10-04): a part under an attachment root the animesh fix hid is the pet's,
             * not the wearer's: never drawn, so never requested. Excluded from the waiting set, counted below. */
            if (part.animeshHidden) { ++excludedParts; continue; }
            const Id mid=idOf(part.meshId);
            if (fpLive && !avProt && engine_fp_contains(part.meshId)) avProt=true;   /* [M6p] */
            const auto found=meshes.find(mid);
            const auto* mesh=found==meshes.end()?nullptr:found->second;
            if (!mesh) missingMesh.insert(mid);
            else {
                if (!mesh->is_rigged) continue;
                ++body;
                if (!mesh->vertex_buffer || mesh->tier_state.load(std::memory_order_relaxed)!=MESH_TIER_HOT) {
                    ++warm; warmMeshes.insert(mid);
                }
            }
            const uint8_t partState = !mesh ? 2u : (fpSet.empty() || fpSet.count(mid)) ? 0u : 1u;   /* LOADGATE v2 */
            // Missing meshes carry conditional texture requirements until their
            // rigged metadata arrives. These are exposed, never used to gate draws.
            for (unsigned j=0; j<std::min<unsigned>(part.texIdCount,SCENE_MAX_TEX_IDS); ++j) {
                Id tid=idOf(part.textureIDs[j]);
                uint8_t st = partState;
                const auto bake=bakeSlots.find(tid);
                if (bake!=bakeSlots.end()) {
                    if (bake->second < av.texIdCount && idOf(av.textureIDs[bake->second])!=Id{}) { tid=idOf(av.textureIDs[bake->second]); st = 3u; }
                    else { bakeMissing.insert(tid); continue; }
                }
                if (tid==Id{} || tid==white || tid==plywood || resident.count(tid) || failed.count(tid)) continue;
                /* MAT S2: a held avatar map counts under its own reason `held`, outside every waiting term below (missingTex
                 * feeds the completion test, v2wait, notreq / notreqProtected, plPending and the stall tracker) */
                if (mapHeld.count(tid)) { heldSeen.insert(tid); continue; }
                missingTex.insert(tid);
                texOwners.push_back({tid, {mid, st}});                                     /* LOADGATE v2 */
                if (mesh) texOnLoaded.insert(tid); else texMeshes[tid].push_back(mid);   /* [M6k-W2c] */
            }
        }
        if (avProt) ++protAvatars;                            /* [M6p] */
        if (excludedParts) {
            animeshExcluded += excludedParts;
            std::printf("[AVWAIT-ANIMESH] f=%llu uuid=%s lid=%u excludedParts=%u\n",
                static_cast<unsigned long long>(frame), avTag(avId).c_str(), av.localId, excludedParts);
        }
        const bool displayCloud=displayedClouds.count(avId)!=0;
        const unsigned drawnParts = scene ? scene->committedSkinnedDrawParts(av.localId) : 0;
        if (drawnParts) ++drawnAvatars;
        if (displayCloud) { if (drawnParts) ++cloudDrawn; else ++cloudNoDraw; }
        {   /* [REV3c] SPINBACK (above): before the completion test below, so an end and a new completeF can share a census */
            auto& sb = spinback[avId];
            if (displayCloud && sb.completeF && !sb.inCloud) {
                sb.inCloud = true; sb.cloudF = frame; ++spinStarts;
                std::printf("[AVWAIT-SPINBACK] f=%llu uuid=%s phase=start completeF=%llu warm=%u body=%u drawn_parts=%u starts=%llu\n",
                    static_cast<unsigned long long>(frame), avTag(avId).c_str(), static_cast<unsigned long long>(sb.completeF),
                    warm, body, drawnParts, static_cast<unsigned long long>(spinStarts));
            } else if (!displayCloud && sb.inCloud) {
                sb.inCloud = false; ++spinEnds;
                std::printf("[AVWAIT-SPINBACK] f=%llu uuid=%s phase=end cloudFromF=%llu cloudFrames=%llu warm=%u ends=%llu\n",
                    static_cast<unsigned long long>(frame), avTag(avId).c_str(), static_cast<unsigned long long>(sb.cloudF),
                    static_cast<unsigned long long>(frame - sb.cloudF), warm, static_cast<unsigned long long>(spinEnds));
            }
        }
        if (frame >= 3000 && displayCloud) {
            // Structural overlap is a candidate for the visual bug, never a claim
            // that every delivered attachment is visible or that pixels survived.
            /* R93u-APPLIED-v1 PER-AVATAR ENGINE VIEW. The aggregate [SKINOWN-DIAG] counters are
             * process-wide, so they cannot say whether THIS avatar ever produced a unit; the Haskell
             * verdict says ready=T body=1 while the engine says drawn_parts=0, and nothing observes the
             * boundary between them. engine_visual_r9_snapshot_avatar_diag already answers it per avatar
             * and lives in this same DLL, so no FFI is needed. Semantics, fixed before the result is
             * seen: inputs==0 => no g_skinInputs record ever existed (fault upstream of the engine);
             * inputs>0 && buildMask==0 => units exist but none reached skBuildHead; buildMask!=0 => the
             * bit names the rejecting clause (2 no-avatar, 4 mesh-not-ready, 8 stale-registry,
             * 16 no-invbind, 32 slot-not-resident, 64 slot-invalid); paletteId==0 with inputs>0 =>
             * a palette gap after all. r9n==0 means the query itself returned nothing and the rest of
             * the line is not evidence. */
            uint32_t r9[7] = {0u,0u,0u,0u,0u,0u,0u};
            const uint32_t r9n = engine_visual_r9_snapshot_avatar_diag(&av.localId, 1u, r9, 7u);
            const uint32_t r9Mask = (r9n >= 1u) ? r9[1] : 0u;
            const uint32_t r9In   = (r9n >= 1u) ? r9[2] : 0u;
            const uint32_t r9Ret  = (r9n >= 1u) ? r9[3] : 0u;
            const uint32_t r9St   = (r9n >= 1u) ? r9[4] : 0u;
            const uint32_t r9Pal  = (r9n >= 1u) ? r9[5] : 0u;
            const uint32_t r9Seq  = (r9n >= 1u) ? r9[6] : 0u;
            std::printf("[CLOUD-STUCK] f=%llu uuid=%s lid=%u parent=%u drawn_parts=%u resident_rigged_parts=%u warm=%u waiting=mesh:%zu tex:%zu bake:%zu overlap=%u draw_basis=committed_body_commands r9n=%u buildMask=0x%X inputs=%u retained=%u stFlags=0x%X paletteId=%u buildSeq=%u\n",
                static_cast<unsigned long long>(frame),avTag(avId).c_str(),av.localId,av.parentId,
                drawnParts,body,warm,missingMesh.size(),missingTex.size(),bakeMissing.size(),drawnParts?1u:0u,
                r9n,r9Mask,r9In,r9Ret,r9St,r9Pal,r9Seq);
        }
        if (missingMesh.empty() && missingTex.empty() && bakeMissing.empty() && body && !displayCloud) {
            const auto st = stallTrack.find(avId);   /* [REV3] a stalled avatar that completed: the false-stall witness */
            if (st != stallTrack.end() && avwait_stall::complete(st->second)) noteUnstall(avId, "complete");
            spinback[avId].completeF = frame;   /* [REV3c] SPINBACK: seen complete */
            continue;
        }
        ++waiting;
        unsigned notreq=0, queued=0, enqueueOut=0, texFlight=0, texDrop=0, meshReq=0, meshDropped=0, meshStage=0;
        unsigned nrBudget=0, nrOther=0, pumpQ=0, queuedBudget=0, stagedBudget=0, flightBudget=0;   /* [M6k-W2] */
        unsigned shedOff=0, shedBudget=0, shedFp=0;          /* [REV3c] shed-off witness (both arms) / its budget count (ON arm) /
                                                              * shed-on-frustum (report) */
        std::vector<std::pair<Id, char>> texState;           /* [REV3c] AVWAIT-TEXSTATE: the first 8 missing textures + a letter */
        std::array<unsigned, kBdCount> avReasons{};
        /* [M6k-W2b] capture-limited exclusion, ASSET level: excluded assets leave this avatar's loadgate accounting only */
        unsigned exM = 0, exT = 0, exB = 0, exPend = 0, exInh = 0;
        std::array<unsigned, 5> exKind{};
        /* [REV3b] capture-exclusion inheritance: a missing texture whose every owner part has a cap-excluded missing mesh is
         * itself excluded (texInh), and below it is treated as capture-limited wherever a texture's capMiss is consulted. */
        std::set<Id> texInh;
        if (capInheritOn())
            for (const auto& id:missingTex) {
                if (capMiss.count(id)) continue;
                std::vector<bool> capx;
                const auto tmm = texMeshes.find(id);
                if (tmm != texMeshes.end()) for (const Id& m : tmm->second) capx.push_back(capMiss.count(m) != 0);
                if (avwait_w2c::inherits_capture_exclusion(texOnLoaded.count(id) != 0, capx)) texInh.insert(id);
            }
        const auto texCx = [&](const Id& id) { return capMiss.count(id) != 0 || texInh.count(id) != 0; };
        for (const auto& id:missingMesh) { const auto c=capMiss.find(id); if (c==capMiss.end()) continue;
            ++exM; ++exKind[std::min<uint8_t>(c->second, 4)]; if (meshFlight.count(id) && !pushRefused.count(id)) ++exPend; }
        for (const auto& id:missingTex) { const auto c=capMiss.find(id); if (c==capMiss.end() && !texInh.count(id)) continue;
            ++exT; if (c==capMiss.end()) ++exInh; else ++exKind[std::min<uint8_t>(c->second, 4)];
            if ((pending.count(id) && !texHeld.count(id)) || inflight.count(id)) ++exPend; }
        for (const auto& id:bakeMissing) { const auto c=capMiss.find(id); if (c==capMiss.end()) continue;
            ++exB; ++exKind[std::min<uint8_t>(c->second, 4)]; }
        double oldest=0;
        auto age=[&](char kind,const Id& id){ Key k{avId,{kind,id}}; auto it=since.find(k);
            double t=it==since.end()?started:it->second; next.emplace(k,t); oldest=std::max(oldest,started-t); };
        /* LOADGATE v2 per-avatar reasons; meshWhy: 'q' requested (staged / in flight) or dropped, 'x' capture-limited,
         * else the never-requested reason n / a / o. */
        unsigned nrNone=0, nrOff=0, nrAtlas=0, trNone=0, trOff=0, trAtlas=0, trMesh=0, v2Req=0, v2Capx=0;
        std::unordered_map<Id, char, IdHash> meshWhy;
        for (const auto& id:missingMesh) {
            age('m',id);
            const bool cx = capMiss.count(id) != 0;   /* [M6k-W2b] an excluded asset never enters the W2 budget counts */
            if (cx) { ++v2Capx; meshWhy[id]='x'; }                                   /* LOADGATE v2 */
            else if (meshStaged.count(id) || meshFlight.count(id)) { ++v2Req; meshWhy[id]='q'; }
            else if (meshDrop.count(id)) meshWhy[id]='q';
            else if (!fpSet.empty() && !fpSet.count(id)) { ++nrOff; meshWhy[id]='o'; }
            else if (atlasGate) { ++nrAtlas; meshWhy[id]='a'; }
            else { ++nrNone; meshWhy[id]='n'; }
            if (meshStaged.count(id)) { ++meshStage; if (!cx && stagedParked.count(id)) { ++stagedBudget; ++avReasons[kBdAtlasFull]; budgetMesh.insert(id); } }
            else if (meshFlight.count(id)) { ++meshReq; if (!cx && pushRefused.count(id)) { ++flightBudget; ++avReasons[kBdStagingFull]; budgetMesh.insert(id); } }
            else if(meshDrop.count(id)) ++meshDropped;
            else {   /* [M6k-W2] notreq: deferred by a logged budget decision, published but unclaimed, or other */
                ++notreq; ftNow.emplace('m', id);   /* [REV3b] */
                const auto b=bdBest.find(id);
                const uint8_t r=b==bdBest.end()?static_cast<uint8_t>(kBdNone):b->second.reason;
                /* [C5 lane M 10-06] MESH-level witness (report only): this unrequested mesh is itself in fp (on-frustum
                 * within DD = the owner's protected set), not merely a part of a protected avatar; capture-limited excluded */
                if (fpLive && !cx && engine_fp_contains(id.data())) { ++notreqProtMesh; if (r==kBdAtlasPause) ++notreqProtMeshPause; }
                if (cx) {} else if (bdIsBudget(r)) { ++nrBudget; ++avReasons[r]; budgetMesh.insert(id); } else if (r==kBdPumpQueued) ++pumpQ; else ++nrOther;
            }
        }
        /* LOADGATE v2: a never-requested texture takes the MOST URGENT reason among its owner parts: none (resident part in
         * fp, a missing-mesh part whose mesh has reason none, or a bake slot) < mesh (its part's mesh is requested / dropped
         * / capture-limited: the texture waits on it) < atlas < off. */
        std::unordered_map<Id, uint8_t, IdHash> texRank;   /* 0 none, 1 mesh, 2 atlas, 3 off */
        for (const auto& o : texOwners) {
            uint8_t r = 3;
            switch (o.second.second) {
                case 0: case 3: r = 0; break;
                case 1:         r = 3; break;
                default: {
                    const auto w = meshWhy.find(o.second.first);
                    const char c = (w == meshWhy.end()) ? 'n' : w->second;
                    r = (c == 'n') ? 0 : (c == 'q' || c == 'x') ? 1 : (c == 'a') ? 2 : 3;
                }
            }
            auto it = texRank.find(o.first);
            if (it == texRank.end() || r < it->second) texRank[o.first] = r;
        }
        for (const auto& id:missingTex) {
            age('t',id); const auto p=pending.find(id);
            if (texCx(id)) ++v2Capx;                                                  /* LOADGATE v2 ([REV3b] + inherited) */
            else if (p!=pending.end() || inflight.count(id)) ++v2Req;
            else if (!dropped.count(id)) {
                const auto rk = texRank.find(id);
                const uint8_t r = (rk == texRank.end()) ? 0 : rk->second;
                if (r == 0) ++trNone; else if (r == 1) ++trMesh; else if (r == 2) ++trAtlas; else ++trOff;
            }
            char st = 'n';   /* [REV3c] AVWAIT-TEXSTATE letter: q queued, f flight, d dropped, x cap-excluded, m mesh-deferred,
                              * s shed (budget), S shed with an on-frustum owner (report), n notreq other */
            if (p!=pending.end()) {
                st = 'q';
                ++queued; if(!p->second) ++enqueueOut;
                const auto h=texHeld.find(id); if (h!=texHeld.end() && !texCx(id)) { ++queuedBudget; ++avReasons[h->second]; }   /* [M6k-W2] */
            }
            else if(inflight.count(id)) { st = 'f'; ++texFlight; } else if(dropped.count(id)) { st = 'd'; ++texDrop; }
            else {
                ++notreq; ftNow.emplace('t', id);   /* [REV3b] */
                /* [REV3c] read here: below, `tm` names the texMeshes iterator, not the TextureManager */
                const bool tomb = tm.hasDestroyTombstone(id.data());
                if (texCx(id)) st = 'x';
                if (!texCx(id)) {   /* [M6k-W2c] a texture held back BY its mesh's budget decision, or not explained */
                    std::vector<bool> deferred;
                    const auto tm = texMeshes.find(id);
                    if (tm != texMeshes.end()) for (const Id& m : tm->second) deferred.push_back(budgetMesh.count(m) != 0);
                    const bool onLoaded = texOnLoaded.count(id) != 0;
                    const auto rk = texRank.find(id);
                    const uint8_t rank = (rk == texRank.end()) ? 0 : rk->second;   /* the LOADGATE v2 owner reason above */
                    if (avwait_w2c::inherits_mesh_deferral(onLoaded, deferred)) { st = 'm'; ++nrBudget; ++avReasons[kBdMeshDeferred]; ++plTexMeshDeferred; }
                    /* [REV3c] SHED: a live tombstone + an off-frustum owner = budget-deferred (avwait_w2c::shed_budget) */
                    else if (texShedOn() && avwait_w2c::shed_budget(tomb, rank)) { st = 's'; ++shedOff; ++shedBudget; ++avReasons[kBdTexShed]; }
                    else {
                        if (avwait_w2c::shed_budget(tomb, rank)) { st = 's'; ++shedOff; }   /* NEG arm (TEXSHED=0): witnessed, not budget */
                        else if (avwait_w2c::shed_fp(tomb, rank)) { st = 'S'; ++shedFp; }
                        ++nrOther;
                        if (onLoaded) {   /* latency witness: a loaded mesh's texture nobody requested */
                            const auto s = g_texNotreqSince.emplace(id, frame).first;
                            texNotreqNow.insert(id);
                            const uint64_t lat = frame - s->second;
                            if (lat > plTexReqLatMax) plTexReqLatMax = lat;
                            if (lat > 60) ++plTexReqOver60;
                        }
                    }
                }
            }
            if (texState.size() < 8) texState.emplace_back(id, st);   /* [REV3c] missingTex is ordered: the first 8 by uuid */
        }
        notreqSum += notreq;
        avNotreqV.push_back(notreq); avProtV.push_back(avProt);   /* [M6p] */
        if (avProt) ++protWaiting;
        /* [M6k-W2] budget-deferred: every missing asset is held by a logged budget decision, and no bake is missing */
        /* [M6k-W2b] on the assets the capture CAN supply: complete-by-exclusion when every one of them is resident */
        const size_t effM = missingMesh.size() - exM, effT = missingTex.size() - exT, effB = bakeMissing.size() - exB;
        /* LOADGATE v2 (1a8ca394): an avatar still loading its protected set = requested-but-unfinished + never-requested
         * with reason none or atlas + a missing bake. Off-frustum never-requested assets and terminal drops do not keep
         * it waiting (both reported); capture-limited assets are excluded (v2capx). */
        const unsigned v2wait = v2Req + nrNone + nrAtlas + trNone + trAtlas + (effB ? 1u : 0u);
        sumNrNone += nrNone; sumNrOff += nrOff; sumNrAtlas += nrAtlas; sumTrNone += trNone; sumTrOff += trOff;
        sumTrAtlas += trAtlas; sumTrMesh += trMesh; sumV2Capx += v2Capx + exB;
        const bool avCapComplete = avwait_w2c::cap_complete(missingMesh.size(), missingTex.size(), bakeMissing.size(), exM, exT, exB);
        /* [REV3c] the same ALL rule, now in avwait_w2c (QC selftest), + shedBudget (0 when OPENGIRL_AVWAIT_TEXSHED=0) */
        const bool avBudget = avwait_w2c::all_budget(avCapComplete, effM, effT, effB,
            nrBudget + stagedBudget + flightBudget + queuedBudget + shedBudget);
        /* [REV3 lane M 10-20] load-window close term A (design E6E2C743): a waiting avatar with nothing in flight (texture
         * fetch, mesh fetch, mesh staged for decode) and nothing received at two consecutive censuses is STALLED. It counts
         * complete for the window: out of v2, out of otherAv, and its queued / pump-published assets leave plPending (they
         * never progress). Only one-way signals reset it (avatar_wait_stall.h). Budget-deferred and complete-by-exclusion
         * avatars stay as today. Its own draw is untouched: this changes the window's and the gate's inputs only. */
        bool avStalled = false; unsigned avQuiet = 0;
        {
            std::set<StallKey> miss;
            for (const auto& id : missingMesh) miss.emplace('m', id);
            for (const auto& id : missingTex) miss.emplace('t', id);
            for (const auto& id : bakeMissing) miss.emplace('b', id);
            ftMiss.insert(miss.begin(), miss.end());   /* [REV3b] FT-AVATAR's prune set ('b' keys never enter left) */
            bool active = meshReq + meshStage > 0;
            for (const auto& id : missingTex) if (inflight.count(id)) { active = true; break; }
            const auto ins = stallNext.try_emplace(avId);
            auto& tr = ins.first->second;
            if (ins.second) { const auto old = stallTrack.find(avId); if (old != stallTrack.end()) tr = std::move(old->second); }
            bool unstall = false;
            avStalled = avwait_stall::step(tr, miss, body, active, !avBudget && !avCapComplete, &unstall, ftAdv);
            avQuiet = tr.quiet;
            if (unstall) noteUnstall(avId, "recv");
        }
        const bool avDone = avStalled && stallOn();
        if (v2wait && !avDone) ++waitingV2;
        if (avBudget) ++plBudgetAv;
        if (avCapComplete) ++plCapComplete;
        if (avStalled) plStalledQueued += queued - queuedBudget;   /* [REV3 witness] downloaded, waiting for GPU upload */
        if (avStalled && ++plStalled <= 8) {   /* the stuck ids + outstanding counts for the [PRESSURE-LOADGATE] line */
            char b[64];
            std::snprintf(b, sizeof(b), "%s%s:m%zu/t%zu/b%zu", stuck.empty() ? "" : ",", avTag(avId).c_str(),
                          missingMesh.size(), missingTex.size(), bakeMissing.size());
            stuck += b;
        }
        plCapExcluded += exM + exT + exB; plCapInherit += exInh;
        if (!avDone) {
            const unsigned avPend = (queued - queuedBudget) + texFlight + (meshReq - flightBudget) + pumpQ;
            plPending += avPend - std::min(exPend, avPend);
        }
        plNrBudget += nrBudget; plNrOther += nrOther; plPumpQ += pumpQ;
        plTexShed += shedOff; plTexShedFp += shedFp; if (avBudget && shedBudget) ++plShedAv;   /* [REV3c] */
        for (unsigned r=0; r<kBdCount; ++r) plReasons[r] += avReasons[r];
        for (const auto& id:bakeMissing) age('b',id);
        for (const auto& id:warmMeshes) age('w',id);
        if (!body && missingMesh.empty()) age('a',avId);
        const std::string m0=missingMesh.empty()?"-":shortId(*missingMesh.begin());
        const std::string t0=missingTex.empty()?"-":shortId(*missingTex.begin());
        const std::string w0=warmMeshes.empty()?"-":shortId(*warmMeshes.begin());
        if (waiting<=60) std::printf("[AVWAIT] uuid=%s state=%s waiting=mesh:%zu tex:%zu bake:%u notreq:%u oldest_ms=%.0f f=%llu queued=%u enqueue_out=%u texflight=%u texdrop=%u meshflight=%u meshdrop=%u body=%u warm=%u m0=%s t0=%s closure=%u display_cloud=%u meshstaged=%u warm_unique=%zu w0=%s notreq_budget=%u notreq_other=%u pumpq=%u queued_budget=%u staged_budget=%u flight_budget=%u budget_deferred=%u budget_reasons=%s cap_excluded=mesh:%u,tex:%u,bake:%u,other:%u cap_complete=%u prot=%u nr=none:%u,off:%u,atlas:%u tnr=none:%u,off:%u,atlas:%u,mesh:%u v2wait=%u stalled=%u quiet=%u cap_inherit=%u texshed=%u texshed_fp=%u\n",
            avTag(avId).c_str(),body?"partial":"cloud",missingMesh.size(),missingTex.size(),bakeMissing.empty()?0u:1u,notreq,oldest,
            static_cast<unsigned long long>(frame),queued,enqueueOut,texFlight,texDrop,meshReq,meshDropped,body,warm,m0.c_str(),t0.c_str(),snapshotErrors,displayCloud?1u:0u,meshStage,warmMeshes.size(),w0.c_str(),
            nrBudget,nrOther,pumpQ,queuedBudget,stagedBudget,flightBudget,avBudget?1u:0u,bdReasonList(avReasons).c_str(),
            exKind[1],exKind[2],exKind[3],exKind[4]+exKind[0],avCapComplete?1u:0u,avProt?1u:0u,
            nrNone,nrOff,nrAtlas,trNone,trOff,trAtlas,trMesh,v2wait,avStalled?1u:0u,avQuiet,exInh,shedOff,shedFp);
        /* [REV3c] AVWAIT-TEXSTATE (Envy 03:5x): the per-uuid link the 20/frame [WHITEDIAG-EVICT] cap cannot give, for every
         * printed avatar that is stalled or holds a shed texture. Letters: see `st` in the texture loop. */
        if (waiting<=60 && (avStalled || shedOff || shedFp)) {
            std::string ss;
            for (const auto& e : texState) { if (!ss.empty()) ss += ','; ss += shortId(e.first); ss += ':'; ss += e.second; }
            std::printf("[AVWAIT-TEXSTATE] f=%llu uuid=%s tex=%zu shown=%zu texshed=%u texshed_fp=%u budget_deferred=%u stalled=%u states=%s\n",
                static_cast<unsigned long long>(frame), avTag(avId).c_str(), missingTex.size(), texState.size(), shedOff, shedFp,
                avBudget?1u:0u, avStalled?1u:0u, ss.empty() ? "-" : ss.c_str());
        }
    }
    since.swap(next);
    stallTrack.swap(stallNext);
    avwait_stall::ft_close(ftLeaves, std::move(ftNow), ftMiss);   /* [REV3b] */
    if (plStalled > 8) stuck += "+" + std::to_string(plStalled - 8);
    if (frame >= 3000) std::printf("[CLOUD-STUCK-SUM] f=%llu cloud_drawn=%u cloud_no_draw=%u displayed_clouds=%zu total=%u snapshot_errors=%u drawn_avatars=%u display_basis=live_emitters draw_basis=committed_body_commands\n",
        static_cast<unsigned long long>(frame),cloudDrawn,cloudNoDraw,displayedClouds.size(),avatarCount,snapshotErrors,drawnAvatars);
    g_avwaitWaiting.store(waiting, std::memory_order_relaxed); g_avwaitTotal.store(avatarCount, std::memory_order_relaxed);
    g_avwaitNotreq.store(notreqSum, std::memory_order_relaxed); g_avwaitDrawn.store(drawnAvatars, std::memory_order_relaxed);
    g_avwaitFrame.store(frame, std::memory_order_relaxed);
    // Explicit zero witness is essential: absence of lines cannot prove success.
    const unsigned notreqProt = avwait_w2c::notreq_protected(avNotreqV, avProtV);   /* [M6p] <= notreqSum by construction */
    std::printf("[AVWAIT-SUM] f=%llu waiting=%u total=%zu overflow=%u snapshot_errors=%u pending=%zu age_basis=observed_ms census_ms=%.3f snapshot_ms=%.3f"
        " notreqAll=%u notreqProtected=%u protAvatars=%u protWaiting=%u fpGen=%llu fpSize=%u animesh_excluded=%u"
        " notreqProtMesh=%u notreqProtMeshPause=%u"
        " | v2 waiting=%u notreq_none=%u notreq_off=%u notreq_atlas=%u tex_none=%u tex_off=%u tex_atlas=%u tex_mesh=%u"
        " atlasP=%.3f fp=%zu v2capx=%u qpcMs=%.1f stalledAv=%u"
        " held=%zu heldSeen=%zu relLeft=%zu\n",   /* LOADGATE v2 suffix: lgv2.py's format (9b1f567d), + v2capx + qpcMs + [REV3] stalledAv
                                                   * + MAT S2: held avatar maps / met on a part (excluded) / released, not yet in */
        static_cast<unsigned long long>(frame),waiting,static_cast<size_t>(avatarCount),waiting>60?waiting-60:0,snapshotErrors,pending.size(),nowMs()-started,snapped-started,
        notreqSum,notreqProt,protAvatars,protWaiting,static_cast<unsigned long long>(engine_fp_gen()),engine_fp_size(),animeshExcluded,
        notreqProtMesh,notreqProtMeshPause,
        waitingV2,sumNrNone,sumNrOff,sumNrAtlas,sumTrNone,sumTrOff,sumTrAtlas,sumTrMesh,atlasP,fpSet.size(),sumV2Capx,
        ladder_pool::qpc_ms(), plStalled,
        mapHeld.size(), heldSeen.size(), mapRelLeft);
    /* [AFTERLOAD lane-OP 10-14] the ladder load window closes on two consecutive tight-0 censuses (+ the static term). A
     * census with snapshot errors, or with no avatar yet (a startup lull before the scene streams in: v2 = 0 trivially),
     * cannot say "settled", so it counts as waiting; an empty region then closes the window at its 120 s cap. */
    ladder_pool::note_avatar_census(frame, (snapshotErrors || avatarCount == 0) ? UINT32_MAX : (uint32_t)waitingV2);
    {   /* [M6k-W2 lane M 10-02] PRESSURE LOADGATE (prereg M6 22:0x 3a). holds = no avatar asset pending (queued and not
         * budget-held + texflight + meshflight not push-refused + published-unclaimed), both decode queues empty (mesh
         * staging less atlas-full parks; the async J2C pool queue), and every waiting avatar budget-deferred (or complete
         * by exclusion, or [REV3] stalled). first_hold is sticky for the session: a window starts there, and a later
         * holds=0 is the analysis's to judge. */
        uint32_t texDecodeQ = 0;
        renderer_j2c_stats(nullptr, &texDecodeQ, nullptr, nullptr, nullptr, nullptr);
        const size_t meshDecodeQ = meshStaged.size() - stagedParked.size();
        const unsigned otherAv = waiting - plBudgetAv - plCapComplete   /* [M6k-W2b] complete-by-exclusion is not waiting */
                               - (stallOn() ? plStalled : 0u);          /* [REV3] term A: nor is a stalled avatar */
        for (auto it = g_texNotreqSince.begin(); it != g_texNotreqSince.end(); ) {   /* [M6k-W2c] forget requested / resident */
            if (!texNotreqNow.count(it->first)) it = g_texNotreqSince.erase(it); else ++it;
        }
        const bool holds = avatarCount > 0 && snapshotErrors == 0 && plPending == 0 && meshDecodeQ == 0
                        && texDecodeQ == 0 && otherAv == 0;
        if (holds && g_plFirstHold == 0) {
            g_plFirstHold = frame;
            std::printf("[PRESSURE-LOADGATE-FIRST] f=%llu\n", static_cast<unsigned long long>(frame));
        }
        /* MAT S2: the release census of the avatar-map hold (g_avwaitFirstV2Zero, top of file), sticky = the first call
         * that is tight-0 (v2 waiting 0, >= 1 avatar, no snapshot errors: inside holds) AND holds the pressure gate in the
         * SAME census. Not tight-0 alone: texDecodeQ is global, so maps released on a tight-0 census whose gate still
         * failed would sit in the decode queue at the next census and push the load LATER than today. */
        if (holds && waitingV2 == 0 && g_avwaitFirstV2Zero.load(std::memory_order_relaxed) == 0) {
            g_avwaitFirstV2Zero.store(frame, std::memory_order_relaxed);
            std::printf("[MATS2-CENSUS] release census (tight-0 + pressure hold) f=%llu avatars=%u waiting=%u notreqProtected=%u"
                        " stalledAv=%u held=%zu heldSeen=%zu\n",
                static_cast<unsigned long long>(frame), avatarCount, waiting, notreqProt, plStalled, mapHeld.size(), heldSeen.size());
        }
        ladder_pool::note_load_gate(frame, holds);   /* [AFTERLOAD fix 1 lane-OP 10-15] the ladder window waits for a hold */
        std::printf("[PRESSURE-LOADGATE] f=%llu pending=%u meshDecodeQ=%zu texDecodeQ=%u avatars=%u complete=%u"
                    " budgetDeferred=%u waitingOther=%u holds=%d reasons=%s first_hold=%lld notreq_budget=%u"
                    " notreq_other=%u pumpq=%u mesh_decode_parked=%zu snapshot_errors=%u capExcluded=%u capComplete=%u capMissKnown=%zu"
                    " texMeshDeferred=%u texReqLatMaxF=%llu texReqOver60=%u"
                    " stalledAv=%u stallOn=%d stalledQueued=%u unstallRecv=%llu closedBy=%s stuck=%s"   /* [REV3] closedBy=stall: the hold needed term A */
                    " capInherit=%u capInheritOn=%d ftLeft=%zu ftAdv=%d"   /* [REV3b] inherited exclusions; FT-AVATAR counter */
                    " texShed=%u texShedFp=%u shedAv=%u texShedOn=%d spinStarts=%llu spinEnds=%llu\n",   /* [REV3c] */
                    static_cast<unsigned long long>(frame), plPending, meshDecodeQ, texDecodeQ, avatarCount,
                    avatarCount - waiting, plBudgetAv, otherAv, holds ? 1 : 0, bdReasonList(plReasons).c_str(),
                    g_plFirstHold ? static_cast<long long>(g_plFirstHold) : -1LL, plNrBudget, plNrOther, plPumpQ,
                    stagedParked.size(), snapshotErrors, plCapExcluded, plCapComplete, capMiss.size(),
                    plTexMeshDeferred, static_cast<unsigned long long>(plTexReqLatMax), plTexReqOver60,
                    plStalled, stallOn() ? 1 : 0, plStalledQueued, static_cast<unsigned long long>(unstallRecv),
                    !holds ? "-" : (stallOn() && plStalled) ? "stall" : "clean",
                    stuck.empty() ? "-" : stuck.c_str(),
                    plCapInherit, capInheritOn() ? 1 : 0, ftLeaves.left.size(), ftAdv ? 1 : 0,
                    plTexShed, plTexShedFp, plShedAv, texShedOn() ? 1 : 0,
                    static_cast<unsigned long long>(spinStarts), static_cast<unsigned long long>(spinEnds));
    }
    std::fflush(stdout);
}
