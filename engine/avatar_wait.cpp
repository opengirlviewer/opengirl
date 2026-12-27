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
#include <cmath>   /* [MUDDY P v3 DROP] std::ceil: nearest-rank linger stats */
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
/* [AVDEMAND] F2 (Muddy's fix, lane-GUI 2026-12-20). atlasHeldAv = the last census's avatars with >= 1 atlasPause or
 * atlasFull wait reason (0 before the first census and with OPENGIRL_AVWAIT=0). Written by the census, read by the
 * texture governor: both on hs-render (the census runs in the processQueue export right after processQueue, where the
 * governor runs), so the atomics carry no cross-thread ordering duty. g_avDemandActive = the governor's avDemand latch,
 * read by Haskell through engine_avdemand_active (any thread). PIN_RENDER writers; no lock. */
std::atomic<uint32_t> g_avwaitAtlasHeldAv{0};
std::atomic<uint8_t> g_avDemandActive{0};
void avatarWaitAtlasHeld(uint64_t& frame, uint32_t& heldAv) {
    frame = g_avwaitFrame.load(std::memory_order_relaxed); heldAv = g_avwaitAtlasHeldAv.load(std::memory_order_relaxed);
}
void avDemandSetActive(bool on) { g_avDemandActive.store(on ? 1 : 0, std::memory_order_relaxed); }
extern "C" RENDERER_API uint8_t engine_avdemand_active() { return g_avDemandActive.load(std::memory_order_relaxed); }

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
/* [MUDDY F1] print-only: the pump's avatar-lane mode as MeshCache reads it (1 on, 0 OPENGIRL_MESHPUMP_AVATAR_LANE=0, 2 the
 * OPENGIRL_MESHPUMP_AVATAR_LANE_NEGCTL=1 arm). The engine takes no decision from it. */
int avLaneMode() {
    static const int m = [] {
        const char* e = og_getenv("OPENGIRL_MESHPUMP_AVATAR_LANE");
        if (e && e[0]=='0' && e[1]=='\0') return 0;
        const char* n = og_getenv("OPENGIRL_MESHPUMP_AVATAR_LANE_NEGCTL");
        return (n && n[0]=='1' && n[1]=='\0') ? 2 : 1;
    }();
    return m;
}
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
/* [MUDDY P v3 DROP] (Envy 12-20 23:49) ONE per-avatar computation, called by the census AND by the per-frame keep step:
 * scanAvatar = the census's part loop (what each part owes), keepOwed = the CLOUD-KEEP predicate on its result ("owes body
 * geometry or an own bake"). Only the lookups differ: the census passes its whole-set snapshots, the per-frame step passes
 * per-uuid reads of the same sets (TextureManager::isResolved/isFailed/isPermanentlyDropped, mesh_peek_batch_impl,
 * mesh_dropped_mask_impl). A second copy of either is how hole 1 comes back: change them here, nowhere else. */
struct AvScan {
    std::set<Id> missingMesh, missingTex, bakeMissing, warmMeshes;
    std::set<Id> texOnLoaded;                             /* [M6k-W2c] */
    std::map<Id, std::vector<Id>> texMeshes;              /* [M6k-W2c] texture -> its parts' MISSING meshes */
    /* LOADGATE v2: who owns each missing texture. 0 = a resident part in fp (or fp cold), 1 = a resident part off fp,
     * 2 = a part whose mesh is missing (inherits that mesh's reason), 3 = a bake-resolved slot. */
    std::vector<std::pair<Id, std::pair<Id, uint8_t>>> texOwners;
    unsigned body = 0, warm = 0, excludedParts = 0;
};
/* meshOf(mid) -> the resolved handle or nullptr; fpState(mid) -> 0 in fp (or fp cold) / 1 off fp; texHave(tid) = resident
 * or terminally failed; mapHeld(tid) = a MAT S2 held map; onPart / onHeld = census-only witnesses (no-ops per frame). */
template<class MeshOf, class FpState, class TexHave, class MapHeld, class OnPart, class OnHeld>
void scanAvatar(const CSceneObject& av, const CAvatarWaitPart* const* parts, size_t nParts, MeshOf meshOf, FpState fpState,
                TexHave texHave, MapHeld mapHeld, OnPart onPart, OnHeld onHeld, AvScan& s) {
    for (size_t i = 0; i < nParts; ++i) {
        const auto& part = *parts[i];
        /* ANIMESH (lane D re-gate 2026-10-04): a part under an attachment root the animesh fix hid is the pet's,
         * not the wearer's: never drawn, so never requested. Excluded from the waiting set, counted by the census. */
        if (part.animeshHidden) { ++s.excludedParts; continue; }
        const Id mid=idOf(part.meshId);
        onPart(part, mid);   /* [MUDDY F1] avPartIds, [M6p] avProt */
        const MeshBuffersC_S* mesh = meshOf(mid);
        if (!mesh) s.missingMesh.insert(mid);
        else {
            if (!mesh->is_rigged) continue;
            ++s.body;
            if (!mesh->vertex_buffer || mesh->tier_state.load(std::memory_order_relaxed)!=MESH_TIER_HOT) {
                ++s.warm; s.warmMeshes.insert(mid);
            }
        }
        const uint8_t partState = !mesh ? 2u : fpState(mid);   /* LOADGATE v2 */
        // Missing meshes carry conditional texture requirements until their
        // rigged metadata arrives. These are exposed, never used to gate draws.
        for (unsigned j=0; j<std::min<unsigned>(part.texIdCount,SCENE_MAX_TEX_IDS); ++j) {
            Id tid=idOf(part.textureIDs[j]);
            uint8_t st = partState;
            const auto bake=bakeSlots.find(tid);
            if (bake!=bakeSlots.end()) {
                if (bake->second < av.texIdCount && idOf(av.textureIDs[bake->second])!=Id{}) { tid=idOf(av.textureIDs[bake->second]); st = 3u; }
                else { s.bakeMissing.insert(tid); continue; }
            }
            if (tid==Id{} || tid==white || tid==plywood || texHave(tid)) continue;
            /* MAT S2: a held avatar map counts under its own reason `held`, outside every waiting term (missingTex
             * feeds the completion test, v2wait, notreq / notreqProtected, plPending and the stall tracker) */
            if (mapHeld(tid)) { onHeld(tid); continue; }
            s.missingTex.insert(tid);
            s.texOwners.push_back({tid, {mid, st}});                                       /* LOADGATE v2 */
            if (mesh) s.texOnLoaded.insert(tid); else s.texMeshes[tid].push_back(mid);   /* [M6k-W2c] */
        }
    }
}
/* [REV3b] capture-exclusion inheritance: a missing texture (not itself capture-limited) whose every owner part has a
 * cap-excluded missing mesh is itself excluded. The census's texInh set and keepOwed's texCx both come from here. */
template<class CapMiss>
bool texInherits(const AvScan& s, const Id& id, CapMiss capMiss) {
    if (!capInheritOn() || capMiss(id)) return false;
    std::vector<bool> capx;
    const auto tmm = s.texMeshes.find(id);
    if (tmm != s.texMeshes.end()) for (const Id& m : tmm->second) capx.push_back(capMiss(m));
    return avwait_w2c::inherits_capture_exclusion(s.texOnLoaded.count(id) != 0, capx);
}
/* The CLOUD-KEEP predicate's inputs (rules at cloudKeepRec). geom = missing part meshes that are not terminal (permanently
 * dropped = the fetch gave up) and not capture-limited. bakeSlot = effB: own bake slots with no bake id, capture-limited
 * excluded. bakeTex = Envy 12-20 decision 2: a PUBLISHED own bake still downloading keeps the cloud until its first
 * (lowest) mip is up: texOwners state 3 = a resolved bake slot, and every texOwners id is in missingTex = no GPU handle at
 * any level (resident = snapshotResolved, texture_manager.h:378-385). Permanently dropped and capture-limited (direct or
 * inherited) bakes are not owed (failed ones never reach missingTex). owed() > 0 = the avatar owes geometry or own bake. */
struct AvOwed {
    std::vector<Id> geom, bakeSlot, bakeTex;
    size_t geomOwed() const { return geom.size(); }
    size_t bakeOwed() const { return bakeSlot.size() + bakeTex.size(); }
    size_t owed() const { return geomOwed() + bakeOwed(); }
};
template<class MeshDropped, class CapMiss, class TexDropped>
AvOwed keepOwed(const AvScan& s, MeshDropped meshDropped, CapMiss capMiss, TexDropped texDropped) {
    AvOwed o;
    for (const auto& id : s.missingMesh) if (!meshDropped(id) && !capMiss(id)) o.geom.push_back(id);
    for (const auto& id : s.bakeMissing) if (!capMiss(id)) o.bakeSlot.push_back(id);
    /* seen: one test per DISTINCT bake. texOwners has a row per (part, face) and texInherits walks every missing mesh that
     * wears the bake, so a test per row was quadratic: 0.9 to 1.5 s in the f120 census of a busy place (2026-12-22). */
    std::set<Id> bakeTex, seen;
    for (const auto& t : s.texOwners)
        if (t.second.second == 3u && seen.insert(t.first).second && !texDropped(t.first) && !(capMiss(t.first) || texInherits(s, t.first, capMiss)))
            bakeTex.insert(t.first);
    o.bakeTex.assign(bakeTex.begin(), bakeTex.end());
    return o;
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
/* [MUDDY F1] pump calls at the stop water (0.93) since the last census, and what the avatar lane published in them
 * (16 B each, capped): the census classifies those against its own avatar part list for [PRESSURE-LOADGATE]. */
uint32_t g_stopCalls = 0;
std::vector<uint8_t> g_stopPub;
constexpr size_t kStopPubCapBytes = 4096u * 16u;
/* [MUDDY P v2] the last census's CLOUD-KEEP avatars (local ids): waiting avatars that still owe body geometry or an own
 * bake (Envy 12-20, hole 2). Published through engine_avwait_budget_held_ids (the export keeps its v1 name: no FFI or
 * stub churn). Under g_bdMutex; the census writes it and the draw loop's cloud block reads it, both on hs-render. */
std::vector<uint32_t> g_cloudKeep;
/* [MUDDY P v2] the per-avatar keep state (rules at the census's CLOUD-KEEP block). [MUDDY P v3 DROP] at namespace scope
 * now: the per-frame keep step writes it too (keepSettled, both on hs-render). */
struct KeepRec {
    double lastProgressMs = 0; size_t lastOwed = 0; bool everComplete = false, timedOut = false;
    double zeroSinceMs = -1; uint64_t zeroSinceF = 0;   /* [MUDDY P v3 SETTLE] start of the current owed == 0 run; < 0 = none */
};
std::unordered_map<Id, KeepRec, IdHash> cloudKeepRec;
/* The census's owed == 0 branch, shared with the per-frame drop: geometry-complete (sticky) when a body part is up, so a
 * later outfit change cannot bring the cloud back (no flicker). */
void keepSettled(KeepRec& kr, unsigned body) { if (body) kr.everComplete = true; kr.lastOwed = 0; kr.zeroSinceMs = -1; }
/* [MUDDY P v3 SETTLE] (Envy 12-21 00:2x, R1 = (b)) the settle window, ONE rule for both paths (census + per-frame). A kept
 * avatar whose owed reads 0 is NOT dropped at once: it stays kept until owed == 0 has held for W ms of wall time (not
 * frames: club fps varies), and only then is it settled (keepSettled: the everComplete latch) and dropped. Any owed > 0
 * in between ends the run (keepOwedAgain), so an attachment that arrives after the last known item restarts it instead
 * of landing after the drop (pop-in) or bringing the cloud back (flicker). Census-sampled, the drop used to land 0-119
 * frames after owed == 0 by accident; this makes that wait explicit and bounded. W = OPENGIRL_CLOUD_KEEP_SETTLE_MS,
 * default 500: the v2 stdouts cannot give a last-known-item -> next-part gap (their only per-avatar part rows are the
 * census's [AVWAIT], once per 120 frames, with no per-part arrival time). 0 = no window (fcdfd324c behaviour). */
double keepSettleMs() {
    static const double w = [] {
        const char* e = og_getenv("OPENGIRL_CLOUD_KEEP_SETTLE_MS");
        const double v = e ? std::strtod(e, nullptr) : 500.0;
        return v > 0.0 ? std::min(v, 60000.0) : 0.0;
    }();
    return w;
}
/* owed == 0 now: true = the window has elapsed, settled (drop it); false = still settling (keep it). */
bool keepSettleStep(KeepRec& kr, unsigned body, double nowMs, uint64_t frame) {
    kr.lastOwed = 0;   /* owed is 0 now: a later owed > 0 restarts the 180 s timer (keepSettled's reset, kept in the window) */
    if (kr.zeroSinceMs < 0) { kr.zeroSinceMs = nowMs; kr.zeroSinceF = frame; }
    if (nowMs - kr.zeroSinceMs < keepSettleMs()) return false;
    keepSettled(kr, body);
    kr.zeroSinceMs = -1;   /* zeroSinceF stays: the run that settled, for the linger print */
    return true;
}
/* owed > 0 now: ends any settle run; true = a run was open (a reset). */
bool keepOwedAgain(KeepRec& kr) { const bool open = kr.zeroSinceMs >= 0; kr.zeroSinceMs = -1; kr.zeroSinceF = 0; return open; }
/* [MUDDY P v3 DROP] CHANGE-DRIVEN CLOUD-KEEP DROP (Envy 12-20 23:49, conditions 1-4). The census rebuilds g_cloudKeep every
 * 120 frames, so an avatar that finished owing between censuses kept its cloud 0-119 frames (census phase, not load).
 * Now every frame (keepStepFrame, PIN_RENDER: hs-render, inside the processQueue export like the census) walks ONLY the
 * kept avatars: each carries the list of what it owed at its last evaluation (KeepTrack.items) and a cursor that
 * advances past the items that no longer owe (per-uuid reads; amortized O(1) per kept avatar per frame + O(1) per
 * arrival). When the cursor reaches the end, the avatar is re-evaluated NOW through the census's own scanAvatar +
 * keepOwed on a fresh part list (scene_avatar_wait_parts_of); owed == 0 -> the settle window opens and the avatar is
 * dropped from g_cloudKeep once owed == 0 has held W ms (keepSettleStep, shared with the census), owed > 0 -> re-tracked
 * from that evaluation (and any open window ends). At most kKeepEvalsPerFrame evaluations per frame. The cursor only decides WHEN to evaluate, never WHAT: a
 * change it cannot see (a detach, a rebake, a new capture miss) waits for the census, which still rebuilds the set
 * (backstop), and the 180 s timeout stays in the census. Linger (Envy: REPORT) = frames from a drop to the first frame
 * the avatar's cloud is gone ([CLOUD-KEEP-LINGER] per drop, [CLOUD-KEEP-DROP] summary per census). The drop has NO
 * separate opt-out: the former drop-only env knob (keep without drop) was removed at land (Envy 12-21 land call:
 * a kept cloud then waits out the 180 s timeout, worse than master). */
struct KeepItem { Id id; char kind; };   /* 'm' owed mesh, 't' own bake with no mip up, 'b' own bake slot with no bake id */
struct KeepTrack {
    Id avId{}; std::vector<KeepItem> items; size_t cursor = 0;
    bool settling = false; double nextCheckMs = 0;   /* [MUDDY P v3 SETTLE] owed == 0, window open: re-checked every W/4 */
};
std::unordered_map<uint32_t, KeepTrack> g_keepTrack;   /* lid -> track, exactly the lids in g_cloudKeep; hs-render only */
/* [MUDDY P v3 SETTLE] R2: at most this many full re-evaluations per frame; the rest carry to the next frame (rotating
 * start by lid, so none starves). A cursor check is cheap and is not capped. */
constexpr size_t kKeepEvalsPerFrame = 4;
struct LingerRec { uint32_t lid; uint64_t dropF; char path; uint64_t zeroF; };   /* path 'f' frame, 'c' census; zeroF = the
                                                                                   settle run's first owed == 0 frame */
std::unordered_map<Id, LingerRec, IdHash> g_lingerPending;       /* dropped, cloud still displayed */
std::unordered_map<uint32_t, uint64_t> g_frameDropped;           /* lid -> frame drop frame, since the last census */
struct KeepDropStats {
    uint64_t stepFrames = 0, evals = 0, drops = 0, retracks = 0, gone = 0, censusDrops = 0, timeoutDrops = 0, reowed = 0;
    uint64_t noCloudF = 0, noCloudC = 0;   /* drops with no cloud displayed at the drop: no linger sample */
    uint64_t partChecks = 0, partMism = 0;
    uint64_t settleStarts = 0, settleResets = 0, carried = 0, capFrames = 0;   /* [MUDDY P v3 SETTLE] */
    double stepCumUs = 0, stepMaxUs = 0, evalCumUs = 0, evalMaxUs = 0;
    std::vector<uint32_t> lingerF, lingerC;   /* every linger sample this session, by path */
} g_keepDrop;
void keepItemsOf(const AvOwed& o, std::vector<KeepItem>& items) {
    items.clear();
    for (const auto& id : o.geom) items.push_back({id, 'm'});
    for (const auto& id : o.bakeTex) items.push_back({id, 't'});
    for (const auto& id : o.bakeSlot) items.push_back({id, 'b'});   /* last: its check reads the avatar row */
}
uint64_t g_plFirstHold = 0;
/* [M6k-W2c] request latency of textures on LOADED meshes that nobody requested: first census frame seen in that state. */
std::map<Id, uint64_t> g_texNotreqSince;                        /* first census frame the loadgate held; 0 = not yet */

void bdReset() {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    g_bdMesh.clear(); g_bdStaged.clear(); g_bdPump.clear(); g_plFirstHold = 0;
    g_stopCalls = 0; g_stopPub.clear();   /* [MUDDY F1] */
    g_cloudKeep.clear();                  /* [MUDDY P v2] */
    g_keepTrack.clear(); g_lingerPending.clear(); g_frameDropped.clear();   /* [MUDDY P v3 DROP] */
}

/* [MUDDY F1] the avatar lane publishes avatar parts out of `needed` order (it skips scenery), so the published uuids are
 * not the epoch's first `published` entries. Move them to the head of the needed range, in needed order, and return how
 * many were found there (the epoch's published count). The parked tail is untouched. */
uint32_t bdFrontPublished(BdEpoch& e, const uint8_t* pub, uint32_t nPub) {
    IdSet ps; ps.reserve(nPub);
    for (uint32_t i = 0; i < nPub; ++i) ps.insert(idOf(pub + 16 * static_cast<size_t>(i)));
    std::vector<uint8_t> out; out.reserve(e.ids.size());
    uint32_t front = 0;
    for (int pass = 0; pass < 2; ++pass)
        for (uint32_t i = 0; i < e.nNeeded; ++i) {
            const uint8_t* p = e.ids.data() + 16 * static_cast<size_t>(i);
            if ((ps.count(idOf(p)) != 0) != (pass == 0)) continue;
            out.insert(out.end(), p, p + 16);
            if (pass == 0) ++front;
        }
    out.insert(out.end(), e.ids.begin() + 16 * static_cast<size_t>(e.nNeeded), e.ids.end());
    e.ids.swap(out);
    return front;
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

/* [MUDDY P v2] engine -> Haskell: up to `cap` local ids of the last census's CLOUD-KEEP set (g_cloudKeep: waiting
 * avatars still owing body geometry or an own bake, never geometry-complete, inside the no-progress timeout); returns
 * how many were written. The v1 name (budget-held) is kept so the FFI and its stubs do not change. A copy taken under
 * g_bdMutex; empty before the first census, after a TP reset, and with OPENGIRL_AVWAIT=0 (no census). */
/* [MUDDY P v4 GHOST] (Envy 12-21 GO, part 2) the read returns only the kept lids that are an avatar in the scene store NOW.
 * A kill leaves the store at once (replay: synchronously on the replay thread; live: the scene-buffer consumer), but
 * g_cloudKeep forgets the lid only at the next census swap (<= 120 f) or when the per-frame step finds it due + gone, and
 * dlfAvatars keeps a killed lid until the collect swap. With v4 part 1 (a kept avatar holds its cloud even with no
 * loadedMap entry) that gap would be a ghost cloud at the departed avatar's last position for up to ~120 f; filtered here
 * it is <= 1 frame. LOCKS: g_bdMutex is RELEASED before the store's shared_lock is taken (no nesting, no new lock-order
 * edge). Thread: the single caller is readCloudKeepAvatarIds in the cloud block on hs-render (PIN_RENDER).
 * Opt-out OPENGIRL_CLOUD_KEEP_GHOST_GUARD=0 (the part-2-off arm). g_ghost* = lid-frames filtered out (hs-render only). */
bool keepGhostGuardOn() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_CLOUD_KEEP_GHOST_GUARD"); return !(e && e[0]=='0' && e[1]=='\0'); }(); return on; }
uint64_t g_ghostFilteredLidFrames = 0, g_ghostFilteredFrames = 0;
uint32_t g_ghostFilteredMax = 0;
extern "C" RENDERER_API uint32_t engine_avwait_budget_held_ids(uint32_t* out, uint32_t cap) {
    if (!out || cap == 0) return 0;
    uint32_t n = 0;
    {
        std::lock_guard<std::mutex> lk(g_bdMutex);
        n = std::min<uint32_t>(cap, static_cast<uint32_t>(g_cloudKeep.size()));
        if (n) std::memcpy(out, g_cloudKeep.data(), n * sizeof(uint32_t));
    }
    if (n == 0 || !keepGhostGuardOn()) return n;
    const uint32_t k = scene_filter_present_avatars(out, n);   /* g_bdMutex released above */
    if (k < n) {
        g_ghostFilteredLidFrames += n - k; ++g_ghostFilteredFrames;
        g_ghostFilteredMax = std::max(g_ghostFilteredMax, n - k);
    }
    return k;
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
 * of the needed list was deferred by `reason`, and the stash's parked tail is kBdStagingPark.
 * [MUDDY F1] atStop = the call ran at the stop water (0.93); pub / nPub = what the avatar lane published (<= 24 uuids,
 * none otherwise): those are moved to the epoch's head (bdFrontPublished) and kept for the census's stop-water witness. */
extern "C" RENDERER_API void engine_budget_mesh_pump(uint8_t mode, uint32_t published, uint8_t reason,
                                                     uint8_t fromEngine, const uint8_t* needed, uint32_t nNeeded,
                                                     uint8_t atStop, const uint8_t* pub, uint32_t nPub) {
    std::lock_guard<std::mutex> lk(g_bdMutex);
    const uint64_t f = g_bdFrame.load(std::memory_order_relaxed), s = ++g_bdSeq;
    if (!pub) nPub = 0;
    if (atStop) {
        ++g_stopCalls;
        const size_t room = (kStopPubCapBytes - std::min(kStopPubCapBytes, g_stopPub.size())) / 16;
        g_stopPub.insert(g_stopPub.end(), pub, pub + 16 * std::min<size_t>(nPub, room));
    }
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
    e.published = (nPub && e.nNeeded) ? bdFrontPublished(e, pub, nPub)   /* [MUDDY F1] */
                                      : std::min<uint32_t>(published, e.nNeeded);
    if (mode == 0) {
        if (!g_bdPump.empty()) g_bdRecycleN.swap(g_bdPump.front().ids);
        g_bdPump.clear();
    } else if (g_bdPump.size() >= 33) {
        g_bdPump.erase(g_bdPump.begin() + 1);             /* keep the full list, drop the oldest delta */
    }
    g_bdPump.push_back(std::move(e));
}

/* [MUDDY P v4 WITNESS] the draw builder's myAvatarLocalID of its last build (draw_builder.cpp engine_build_draws; 0 =
 * none yet). Read here only to keep the self avatar out of the P5E bar (the cloud block never holds self unless
 * SELF_BLOCK_ZERO). Atomic: the writer's thread is not pinned by this file. C linkage: defined inside draw_builder.cpp's
 * extern "C" export region. */
extern "C" std::atomic<uint32_t> g_dbMyAvatarLid;
/* [MUDDY P v4 D1] the last build's (camSLx, camSLy, camSLz, drawDist), the C1 nearby query's arguments (draw_builder.cpp,
 * beside g_dbMyAvatarLid; drawDist -1 = no build yet). Relaxed: the four may straddle two builds (print-only). */
extern "C" std::atomic<float> g_dbV4Cam[4];

namespace {
/* [MUDDY P v4 WITNESS] (Envy 12-21 GO, prereg-DELTA conditions 1-3). PRINT-ONLY: no decision reads anything below.
 * Evaluated once per cloud sync (v4WitnessFrame from engine_avatar_wait_clouds = the end of
 * Renderer_SyncCloudParticleSources, i.e. AFTER the frame's sync), PIN_RENDER: the cloud block's FFI on hs-render. It tests
 * the g_cloudKeep the cloud block read this frame: the set's only writers (the census and the per-frame keep step) run in
 * the processQueue export, never between the cloud block's read and its sync. It does its OWN store read
 * (scene_filter_present_avatars on a copy), independent of part 2's read, so it witnesses the mechanism and also runs in
 * the OPENGIRL_CLOUD_KEEP_GHOST_GUARD=0 and OPENGIRL_CLOUD_KEEP_NOENTRY=0 arms. LOCKS: g_bdMutex alone for the copy, then
 * the store's shared_lock alone (no nesting, no new lock-order edge; the same pair as part 2).
 *   P5E (cond 1, the engine-side BAR): a kept lid that is an avatar in the store now, not self, whose uuid is not in
 *        displayedClouds after the sync. Per-avatar summary (cond 3, no row cap): [CLOUD-KEEP-P5E] at each census, one row
 *        per avatar with P5E frames since the last print (lid, firstF, lastF, frames).
 *   GHOST (cond 2): a kept lid that is NOT an avatar in the store now (departed) whose uuid is still in displayedClouds
 *        more than 1 frame after the first sync that saw it absent. [CLOUD-KEEP-KILL] per departure of a kept lid (keptKills
 *        > 0 = "the replay has a kill of a kept avatar"), [CLOUD-KEEP-GHOST] when that record closes (ghost frames).
 * Frame stamp = g_bdFrame (the last processQueue frame: the census's frame clock). Frames after the last census are
 * not printed.
 *   D1 (Envy 12-21 03:4x): every P5E frame is classed by scene_avatar_range_batch with the last build's camera + draw
 *        distance (the nearby query's own test; a seated avatar by its root): cls i = in range, o = beyond draw distance,
 *        b = chain broken (no root reaches it), n = not an avatar by the second read, u = no build yet. Only o leaves the
 *        bar on the engine side (the arrival window is the reader's interval arithmetic against [ARRIVAL-GAP]). Rows:
 *        the [CLOUD-KEEP-P5E] counts split by class + lastDist / reach / dd; [CLOUD-KEEP-P5E-RUN] = one row per run of
 *        consecutive evaluations of one avatar with one lid and one class (split on a flip, a gap or a lid change),
 *        printed when it closes, and at each census while open (open=1; the reader keeps the last row per
 *        uuid + lid + startF). LOCKS: the range batch is a second store shared_lock, taken alone like the first. */
struct P5eAv {
    uint32_t lid = 0; uint64_t firstF = 0, lastF = 0, frames = 0, sinceF = 0;
    uint64_t inF = 0, outF = 0, brokenF = 0, otherF = 0;            /* [D1] frames by class */
    float lastDist = -1.f, lastReach = -1.f, lastDD = -1.f;
    bool runOpen = false; char runCls = 'u'; uint32_t runLid = 0; uint64_t runStart = 0, runFrames = 0;
};
std::unordered_map<Id, P5eAv, IdHash> g_p5eAv;            /* every avatar with a P5E frame this session */
struct GhostRec { Id avId{}; uint64_t absentF = 0, ghostFrames = 0, maxAge = 0; bool cloudAtAbsent = false; };
std::unordered_map<uint32_t, GhostRec> g_ghostTrack;       /* departed kept lid -> its record, until its cloud is gone */
std::unordered_map<uint32_t, Id> s_prevKeep;               /* [D2] the last evaluation's keep set, lid -> uuid */
std::unordered_map<Id, char, IdHash> g_onkSeen;            /* [E3] owed-not-kept avatars printed, by reason */
struct V4Wit {
    uint64_t evalFrames = 0, p5eFrames = 0, p5eAvFrames = 0, selfP5eFrames = 0, noTrack = 0;
    uint64_t keptKills = 0, ghostFrames = 0, ghostLidFrames = 0, ghostLids = 0, ghostMaxAge = 0;
    uint64_t p5eOutAvFrames = 0, p5eBrokenAvFrames = 0, p5eOtherAvFrames = 0, runRows = 0;   /* [D1] */
    uint32_t p5eMax = 0, onkNow = 0;                         /* onkNow: [E3] this census, reset at its print */
    double cumUs = 0, maxUs = 0;
    uint64_t lastF = 0;
} g_v4;
/* [MUDDY P v5 KILLFILTER] state (rules at engine_cloud_held_filter). hs-render only: the filter export and the post-sync
 * check both run in the cloud block / its sync, and the census print reads the totals on the same thread. */
bool cloudKillFilterOn() { static const bool on=[] { const char* e=og_getenv("OPENGIRL_CLOUD_KILL_FILTER"); return !(e && e[0]=='0' && e[1]=='\0'); }(); return on; }
struct V5Kill {
    uint64_t calls = 0, rows = 0, dropFrames = 0, dropRows = 0, conflicts = 0, uidxMoved = 0, uidxGone = 0;
    uint64_t plantRuns = 0, plantHits = 0, plantSkips = 0, heldKills = 0;
    uint32_t dropMax = 0;
} g_v5;
std::vector<std::pair<uint32_t, Id>> s_v5DropNow;          /* this call's APPLIED drops (lid, uuid): the post-sync check */
std::unordered_map<uint32_t, Id> s_v5HeldNow, s_v5HeldPrev; /* this / the previous call's held rows (lid -> uuid) */
std::unordered_map<uint32_t, Id> s_v5Departed;              /* held rows already noted as a kill (v4WitnessFrame) */
uint32_t s_v5PlantLid = 0; Id s_v5PlantId{};               /* the first PRESENT row of the last call: the census plant */
/* the conflict detector, through the store's UUID INDEX (scene_find_by_uuid), not the lid map the filter reads: 1 = the
 * uuid resolves to exactly this lid and that lid is an avatar = the pair is in the store. 2 = the uuid is in the store
 * under ANOTHER lid (a stale row of a re-added avatar: dropping it is right). 0 = not in the store. */
int v5PairInStore(uint32_t lid, const Id& av) {
    const uint32_t at = scene_find_by_uuid(av.data());
    if (at == 0) return 0;
    if (at != lid) return 2;
    uint32_t l = lid;
    return scene_filter_present_avatars(&l, 1) == 1 ? 1 : 0;
}
/* the census half: totals + one planted check. The plant takes the last call's first PRESENT row, confirms it is still
 * present by the filter's own pair read, and runs the conflict detector on it as if it had been dropped: the detector must
 * say "in the store" (expect=1). got=0 = the detector is blind (the hard bar cannot be trusted). Print-only, nothing drops. */
void v5CensusPrint(uint64_t frame) {
    if (s_v5PlantLid != 0) {
        uint8_t k = 0;
        const uint32_t lid = s_v5PlantLid;
        scene_present_avatar_pairs(s_v5PlantId.data(), &lid, 1, &k);
        if (k) {
            const int got = v5PairInStore(lid, s_v5PlantId);
            ++g_v5.plantRuns; if (got == 1) ++g_v5.plantHits;
            std::printf("[CLOUD-KILL-CHKPLANT] f=%llu uuid=%s lid=%u expect=1 got=%d\n",
                static_cast<unsigned long long>(frame), avTag(s_v5PlantId).c_str(), lid, got == 1 ? 1 : 0);
        } else {
            ++g_v5.plantSkips;   /* the row left the store since the call: no plant this census */
        }
    }
    std::printf("[CLOUD-KILL-V5] f=%llu filter=%u calls=%llu rows=%llu dropFrames=%llu dropRows=%llu dropMax=%u"
        " conflicts=%llu uidxMoved=%llu uidxGone=%llu plantRuns=%llu plantHits=%llu plantSkips=%llu heldKills=%llu\n",
        static_cast<unsigned long long>(frame), cloudKillFilterOn() ? 1u : 0u,
        static_cast<unsigned long long>(g_v5.calls), static_cast<unsigned long long>(g_v5.rows),
        static_cast<unsigned long long>(g_v5.dropFrames), static_cast<unsigned long long>(g_v5.dropRows), g_v5.dropMax,
        static_cast<unsigned long long>(g_v5.conflicts), static_cast<unsigned long long>(g_v5.uidxMoved),
        static_cast<unsigned long long>(g_v5.uidxGone), static_cast<unsigned long long>(g_v5.plantRuns),
        static_cast<unsigned long long>(g_v5.plantHits), static_cast<unsigned long long>(g_v5.plantSkips),
        static_cast<unsigned long long>(g_v5.heldKills));
}
/* after the sync (engine_avatar_wait_clouds): every APPLIED drop of this call re-read through the uuid index. In the store
 * = [CLOUD-KILL-CONFLICT] (a cloud removed from an avatar that is in the store: the hard bar). */
void v5PostSync() {
    const uint64_t frame = g_bdFrame.load(std::memory_order_relaxed);
    for (const auto& d : s_v5DropNow) {
        const int r = v5PairInStore(d.first, d.second);
        if (r == 1) {
            ++g_v5.conflicts;
            std::printf("[CLOUD-KILL-CONFLICT] f=%llu uuid=%s lid=%u\n", static_cast<unsigned long long>(frame),
                avTag(d.second).c_str(), d.first);
        } else if (r == 2) {
            ++g_v5.uidxMoved;
        } else {
            ++g_v5.uidxGone;
        }
    }
    s_v5DropNow.clear();
}
void v4GhostClose(uint32_t lid, const GhostRec& g, uint64_t frame, const char* by) {
    std::printf("[CLOUD-KEEP-GHOST] f=%llu uuid=%s lid=%u absentF=%llu ghostFrames=%llu maxAge=%llu cloudAtAbsent=%u by=%s guard=%u\n",
        static_cast<unsigned long long>(frame), avTag(g.avId).c_str(), lid, static_cast<unsigned long long>(g.absentF),
        static_cast<unsigned long long>(g.ghostFrames), static_cast<unsigned long long>(g.maxAge), g.cloudAtAbsent ? 1u : 0u,
        by, keepGhostGuardOn() ? 1u : 0u);
}
/* [D1] one run row: endF = the run's last P5E frame (a.lastF, not yet advanced when a new frame closes it) */
void v4RunPrint(const Id& av, const P5eAv& a, uint64_t frame, bool open) {
    ++g_v4.runRows;
    std::printf("[CLOUD-KEEP-P5E-RUN] f=%llu uuid=%s lid=%u startF=%llu endF=%llu frames=%llu cls=%c open=%u lastDist=%.1f"
        " reach=%.1f\n",
        static_cast<unsigned long long>(frame), avTag(av).c_str(), a.runLid, static_cast<unsigned long long>(a.runStart),
        static_cast<unsigned long long>(a.lastF), static_cast<unsigned long long>(a.runFrames), a.runCls, open ? 1u : 0u,
        a.lastDist, a.lastReach);
}
/* the census print: per-avatar P5E rows (new frames since the last print) + one summary line; E3 + E4 ride the summary.
 * [D1] then every open run: still open = it took a P5E frame at the last evaluation (open=1 snapshot), else it closed
 * there and prints closed. flush (frames restarted) closes every run. */
void v4WitnessPrint(uint64_t frame, bool flush = false) {
    for (auto& kv : g_p5eAv) {
        P5eAv& a = kv.second;
        if (!a.sinceF) continue;
        std::printf("[CLOUD-KEEP-P5E] f=%llu uuid=%s lid=%u firstF=%llu lastF=%llu frames=%llu new=%llu inF=%llu outF=%llu"
            " brokenF=%llu otherF=%llu lastDist=%.1f reach=%.1f dd=%.1f\n",
            static_cast<unsigned long long>(frame), avTag(kv.first).c_str(), a.lid, static_cast<unsigned long long>(a.firstF),
            static_cast<unsigned long long>(a.lastF), static_cast<unsigned long long>(a.frames),
            static_cast<unsigned long long>(a.sinceF), static_cast<unsigned long long>(a.inF),
            static_cast<unsigned long long>(a.outF), static_cast<unsigned long long>(a.brokenF),
            static_cast<unsigned long long>(a.otherF), a.lastDist, a.lastReach, a.lastDD);
        a.sinceF = 0;
    }
    for (auto& kv : g_p5eAv) {
        P5eAv& a = kv.second;
        if (!a.runOpen) continue;
        const bool live = !flush && a.lastF == g_v4.lastF;
        v4RunPrint(kv.first, a, frame, live);
        if (!live) a.runOpen = false;
    }
    std::printf("[CLOUD-KEEP-V4] f=%llu evalFrames=%llu p5eFrames=%llu p5eAvFrames=%llu p5eOutAvFrames=%llu"
        " p5eBrokenAvFrames=%llu p5eOtherAvFrames=%llu runRows=%llu camDD=%.1f engFC=%llu p5eMax=%u p5eAvatars=%zu selfLid=%u"
        " selfP5eFrames=%llu noTrack=%llu keptKills=%llu ghostOpen=%zu ghostFrames=%llu ghostLidFrames=%llu ghostLids=%llu"
        " ghostMaxAge=%llu guard=%u ghostFilteredLidFrames=%llu ghostFilteredFrames=%llu ghostFilteredMax=%u"
        " owedNotKeptNow=%u owedNotKeptAvatars=%zu witCumUs=%.0f witMaxUs=%.0f\n",
        static_cast<unsigned long long>(frame), static_cast<unsigned long long>(g_v4.evalFrames),
        static_cast<unsigned long long>(g_v4.p5eFrames), static_cast<unsigned long long>(g_v4.p5eAvFrames),
        static_cast<unsigned long long>(g_v4.p5eOutAvFrames), static_cast<unsigned long long>(g_v4.p5eBrokenAvFrames),
        static_cast<unsigned long long>(g_v4.p5eOtherAvFrames), static_cast<unsigned long long>(g_v4.runRows),
        g_dbV4Cam[3].load(std::memory_order_relaxed),
        static_cast<unsigned long long>(Renderer_GetEngineFrameCount()),   /* [D1 clock] f= is g_bdFrame; this pairs it with */
        g_v4.p5eMax,                                                       /* the counter the Haskell V4H engF= reads */
        g_p5eAv.size(), g_dbMyAvatarLid.load(std::memory_order_relaxed), static_cast<unsigned long long>(g_v4.selfP5eFrames),
        static_cast<unsigned long long>(g_v4.noTrack), static_cast<unsigned long long>(g_v4.keptKills), g_ghostTrack.size(),
        static_cast<unsigned long long>(g_v4.ghostFrames), static_cast<unsigned long long>(g_v4.ghostLidFrames),
        static_cast<unsigned long long>(g_v4.ghostLids), static_cast<unsigned long long>(g_v4.ghostMaxAge),
        keepGhostGuardOn() ? 1u : 0u, static_cast<unsigned long long>(g_ghostFilteredLidFrames),
        static_cast<unsigned long long>(g_ghostFilteredFrames), g_ghostFilteredMax, g_v4.onkNow, g_onkSeen.size(),
        g_v4.cumUs, g_v4.maxUs);
    g_v4.onkNow = 0;
    v5CensusPrint(frame);   /* [MUDDY P v5 KILLFILTER] totals + the planted detector check, on the same census */
}
/* [E3] (census, inside the CLOUD-KEEP block) an avatar that owes body geometry or an own bake and is NOT put in the keep
 * set: why = 'l' latched geometry-complete (everComplete), 't' timed out (the 180 s no-progress rule). One row the first
 * census an avatar is seen so (or its reason changes); the count rides [CLOUD-KEEP-V4]. */
void v4OwedNotKept(uint64_t frame, const Id& avId, uint32_t lid, char why, size_t geom, size_t bake) {
    ++g_v4.onkNow;
    const auto s = g_onkSeen.find(avId);
    if (s != g_onkSeen.end() && s->second == why) return;
    g_onkSeen[avId] = why;
    std::printf("[CLOUD-KEEP-OWEDNK] f=%llu uuid=%s lid=%u why=%c geom=%zu bake=%zu\n",
        static_cast<unsigned long long>(frame), avTag(avId).c_str(), lid, why, geom, bake);
}
void v4WitnessFrame() {
    const uint64_t frame = g_bdFrame.load(std::memory_order_relaxed);
    if (frame == 0 || frame == g_v4.lastF) return;   /* one evaluation per frame stamp */
    if (frame < g_v4.lastF) {                         /* frames restarted (TP / relog): flush, then start over */
        v4WitnessPrint(g_v4.lastF, true);
        for (const auto& kv : g_ghostTrack) v4GhostClose(kv.first, kv.second, g_v4.lastF, "restart");
        g_ghostTrack.clear(); g_p5eAv.clear(); g_onkSeen.clear(); s_prevKeep.clear();
        s_v5HeldNow.clear(); s_v5HeldPrev.clear(); s_v5DropNow.clear(); s_v5Departed.clear(); s_v5PlantLid = 0;   /* [MUDDY P v5] */
        g_v4.lastF = 0;
    }
    const uint64_t prevF = g_v4.lastF;   /* [D1] the previous evaluation's frame: a run continues only from it */
    g_v4.lastF = frame;
    std::vector<uint32_t> keep;
    {
        std::lock_guard<std::mutex> lk(g_bdMutex);
        keep = g_cloudKeep;
    }
    /* [D2, Envy 03:4x] a kill counts when the lid was in the keep set at the kill frame, also when the per-frame step
     * (!found) or a census rebuild removed it BEFORE this sync: so the previous evaluation's keep set (lid -> uuid) is
     * tested too. A departed record lives until its cloud is gone AND the lid is out of the keep set (any cloud path
     * counts as a ghost), or the lid is an avatar again. */
    /* [MUDDY P v5] the held rows widen the ghost witness: a departure of ANY row the cloud block held (every cloudHeld
     * clause, not only the keep set) opens a ghost record (via=held), so POS5's ghost 0 covers clause 1. */
    if (keep.empty() && g_ghostTrack.empty() && s_prevKeep.empty() && s_v5HeldNow.empty() && s_v5HeldPrev.empty()) return;
    const auto t0 = std::chrono::steady_clock::now();
    ++g_v4.evalFrames;
    std::vector<uint32_t> present(keep);   /* the presence batch: keep U prevKeep U open departed records U held rows */
    for (const auto& kv : s_prevKeep) present.push_back(kv.first);
    for (const auto& kv : g_ghostTrack) present.push_back(kv.first);
    for (const auto& kv : s_v5HeldNow) present.push_back(kv.first);
    for (const auto& kv : s_v5HeldPrev) present.push_back(kv.first);
    std::sort(present.begin(), present.end());
    present.erase(std::unique(present.begin(), present.end()), present.end());
    if (!present.empty())   /* g_bdMutex released above */
        present.resize(scene_filter_present_avatars(present.data(), static_cast<uint32_t>(present.size())));
    const auto isPresent = [&](uint32_t l) { return std::binary_search(present.begin(), present.end(), l); };
    std::vector<uint32_t> ks(keep);
    std::sort(ks.begin(), ks.end());
    const auto noteKill = [&](uint32_t lid, const Id& av, const char* via) {
        GhostRec r; r.avId = av; r.absentF = frame; r.cloudAtAbsent = displayedClouds.count(av) != 0;
        if (std::strcmp(via, "held") == 0) ++g_v5.heldKills; else ++g_v4.keptKills;   /* [MUDDY P v5] keptKills keeps v4's meaning */
        std::printf("[CLOUD-KEEP-KILL] f=%llu uuid=%s lid=%u cloud=%u via=%s guard=%u keptKills=%llu heldKills=%llu filter=%u\n",
            static_cast<unsigned long long>(frame), avTag(av).c_str(), lid, r.cloudAtAbsent ? 1u : 0u, via,
            keepGhostGuardOn() ? 1u : 0u, static_cast<unsigned long long>(g_v4.keptKills),
            static_cast<unsigned long long>(g_v5.heldKills), cloudKillFilterOn() ? 1u : 0u);
        return g_ghostTrack.emplace(lid, r).first;
    };
    for (const auto& kv : s_prevKeep)   /* kept last evaluation, out of the set now, gone from the store = a kill */
        if (!std::binary_search(ks.begin(), ks.end(), kv.first) && !isPresent(kv.first) && !g_ghostTrack.count(kv.first))
            noteKill(kv.first, kv.second, "unkept");
    std::unordered_map<uint32_t, Id> nextPrev;
    const uint32_t selfLid = g_dbMyAvatarLid.load(std::memory_order_relaxed);
    uint32_t p5eNow = 0, ghostNow = 0;
    bool selfP5e = false;
    std::vector<uint32_t> p5eLids;   /* [D1] this frame's P5E avatars, classed below in one store batch */
    std::vector<Id> p5eIds;
    for (const uint32_t lid : keep) {
        const auto t = g_keepTrack.find(lid);
        if (t == g_keepTrack.end()) { ++g_v4.noTrack; continue; }   /* not expected: g_keepTrack mirrors g_cloudKeep */
        const Id& av = t->second.avId;
        nextPrev.emplace(lid, av);
        auto g = g_ghostTrack.find(lid);
        if (isPresent(lid)) {
            if (displayedClouds.count(av)) continue;
            if (selfLid != 0 && lid == selfLid) { selfP5e = true; continue; }
            ++p5eNow;
            p5eLids.push_back(lid); p5eIds.push_back(av);
            continue;
        }
        if (g != g_ghostTrack.end() && !(g->second.avId == av)) {   /* lid reused while kept: a new departure */
            v4GhostClose(lid, g->second, frame, "reused"); g_ghostTrack.erase(g); g = g_ghostTrack.end();
        }
        if (g == g_ghostTrack.end()) noteKill(lid, av, "kept");
    }
    if (!p5eLids.empty()) {   /* [D1] class every P5E frame: one store shared_lock, alone (no lock held here) */
        const size_t np = p5eLids.size();
        float cam[4];
        for (int c = 0; c < 4; ++c) cam[c] = g_dbV4Cam[c].load(std::memory_order_relaxed);
        std::vector<uint8_t> cls(np, 4);   /* 4 = no build yet */
        std::vector<float> dist(np, -1.f), reach(np, -1.f);
        if (std::isfinite(cam[0]) && std::isfinite(cam[1]) && std::isfinite(cam[2]) && std::isfinite(cam[3]) && cam[3] > 0.f)
            scene_avatar_range_batch(p5eLids.data(), static_cast<uint32_t>(np), cam[0], cam[1], cam[2], cam[3],
                                     cls.data(), dist.data(), reach.data());
        static const char kCls[5] = {'o', 'i', 'b', 'n', 'u'};
        for (size_t i = 0; i < np; ++i) {
            const char c = kCls[cls[i] < 5 ? cls[i] : 4];
            const uint32_t lid = p5eLids[i];
            P5eAv& a = g_p5eAv[p5eIds[i]];
            if (a.frames && a.lastF == frame) continue;   /* a lid listed twice in the keep set: one frame, one count */
            const bool cont = a.runOpen && a.lastF == prevF && a.runCls == c && a.runLid == lid;
            if (a.runOpen && !cont) v4RunPrint(p5eIds[i], a, frame, false);   /* closes at its last frame a.lastF */
            if (!cont) { a.runOpen = true; a.runCls = c; a.runLid = lid; a.runStart = frame; a.runFrames = 0; }
            ++a.runFrames;
            if (!a.frames) a.firstF = frame;
            a.lid = lid; a.lastF = frame; ++a.frames; ++a.sinceF;
            a.lastDist = dist[i]; a.lastReach = reach[i]; a.lastDD = cam[3];
            switch (c) {
                case 'i': ++a.inF; break;
                case 'o': ++a.outF; ++g_v4.p5eOutAvFrames; break;
                case 'b': ++a.brokenF; ++g_v4.p5eBrokenAvFrames; break;
                default:  ++a.otherF; ++g_v4.p5eOtherAvFrames; break;
            }
        }
    }
    /* [MUDDY P v5] a held row (this or the previous call) gone from the store = a kill, via=held, once per departure:
     * s_v5Departed remembers it while the stale row is still held (a swept row outlives the kill by up to a sweep), and
     * forgets it when the lid is an avatar again or no longer held. Kept lids were noted above (via=kept / unkept). */
    for (const auto* hs : {&s_v5HeldNow, &s_v5HeldPrev})
        for (const auto& kv : *hs) {
            if (isPresent(kv.first) || g_ghostTrack.count(kv.first)) continue;
            const auto d = s_v5Departed.find(kv.first);
            if (d != s_v5Departed.end() && d->second == kv.second) continue;
            s_v5Departed[kv.first] = kv.second;
            noteKill(kv.first, kv.second, "held");
        }
    for (auto it = s_v5Departed.begin(); it != s_v5Departed.end(); ) {
        if (isPresent(it->first) || (!s_v5HeldNow.count(it->first) && !s_v5HeldPrev.count(it->first)))
            it = s_v5Departed.erase(it);
        else
            ++it;
    }
    /* every open departed record: a ghost frame = its cloud still displayed > 1 frame after the kill; it closes when the
     * lid is an avatar again (returned) or when it is out of the keep set AND its cloud is gone (cleared) */
    for (auto it = g_ghostTrack.begin(); it != g_ghostTrack.end(); ) {
        GhostRec& g = it->second;
        if (isPresent(it->first)) { v4GhostClose(it->first, g, frame, "returned"); it = g_ghostTrack.erase(it); continue; }
        const bool cloud = displayedClouds.count(g.avId) != 0;
        const uint64_t age = frame - g.absentF;
        if (cloud && age > 1) {
            if (!g.ghostFrames) ++g_v4.ghostLids;
            ++g.ghostFrames; g.maxAge = std::max(g.maxAge, age);
            g_v4.ghostMaxAge = std::max(g_v4.ghostMaxAge, age);
            ++ghostNow;
        }
        if (!cloud && !std::binary_search(ks.begin(), ks.end(), it->first)) {
            v4GhostClose(it->first, g, frame, "cleared"); it = g_ghostTrack.erase(it); continue;
        }
        ++it;
    }
    s_prevKeep.swap(nextPrev);
    if (p5eNow) { ++g_v4.p5eFrames; g_v4.p5eAvFrames += p5eNow; g_v4.p5eMax = std::max(g_v4.p5eMax, p5eNow); }
    if (selfP5e) ++g_v4.selfP5eFrames;
    if (ghostNow) { ++g_v4.ghostFrames; g_v4.ghostLidFrames += ghostNow; }
    const double us = std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - t0).count();
    g_v4.cumUs += us; g_v4.maxUs = std::max(g_v4.maxUs, us);
}
}

void engine_avatar_wait_clouds(const uint8_t* uuids, uint32_t count) {
    if (!enabled()) return;
    displayedClouds.clear();
    for (uint32_t i=0;i<count;++i) displayedClouds.insert(idOf(uuids+16*i));
    v4WitnessFrame();   /* [MUDDY P v4 WITNESS] after the sync: print-only */
    v5PostSync();       /* [MUDDY P v5 KILLFILTER] each applied drop re-read through the uuid index (the hard bar) */
}

/* [MUDDY P v5 KILLFILTER] (Envy 12-21 GO; cause note CAUSE_NOTE_POS4_GHOST_f536 9d30743d) A SERVER KILL BEATS EVERY CLOUD
 * PATH. The cloud block passes every non-self row that passed cloudHeld (all three clauses) as (uuid, lid); keep[i] = 1 iff
 * the store holds an avatar at lids[i] whose fullId is uuids[i] NOW (scene_present_avatar_pairs). v4's guard filtered only
 * the keep read, so clause 1 (loadedMap Just False, not drawn) still held a cloud on a killed avatar's swept dlfAvatars row
 * until the next collect sweep (POS4: 8 ghost frames). With this filter the cloud goes on the first frame after the kill.
 * Safe for the main bar by construction: a pair that is in the store is never dropped (and v5PostSync checks that through
 * the uuid index, a different map from the one read here).
 * Opt-out OPENGIRL_CLOUD_KILL_FILTER=0 = the MOCK arm: the mask is computed and witnessed with applied=0, every row kept.
 * WITNESS [CLOUD-KILL-DROP] one line per dropped (or would-drop) row per call. Called once per cloud block, also with
 * n = 0 (an empty held set still advances the held-row history the ghost witness reads).
 * PIN_RENDER: the single caller is the cloud block on hs-render. LOCKS: the store's shared_lock alone, no g_bdMutex held
 * (no nesting, no new lock-order edge). */
extern "C" RENDERER_API uint32_t engine_cloud_held_filter(const uint8_t* uuids, const uint32_t* lids, uint32_t n,
                                                          uint8_t* keep) {
    s_v5HeldPrev.swap(s_v5HeldNow);
    s_v5HeldNow.clear();
    s_v5DropNow.clear();
    if (!enabled()) { if (keep && n) std::memset(keep, 1, n); return n; }   /* OPENGIRL_AVWAIT=0: no witness, no filter */
    if (n == 0 || !keep) return 0;
    if (!uuids || !lids) { std::memset(keep, 1, n); return n; }
    const uint64_t frame = g_bdFrame.load(std::memory_order_relaxed);
    const bool on = cloudKillFilterOn();
    scene_present_avatar_pairs(uuids, lids, n, keep);
    ++g_v5.calls; g_v5.rows += n;
    uint32_t drops = 0;
    s_v5PlantLid = 0;
    for (uint32_t i = 0; i < n; ++i) {
        const Id av = idOf(uuids + 16u * i);
        s_v5HeldNow[lids[i]] = av;
        if (keep[i]) {
            if (s_v5PlantLid == 0) { s_v5PlantLid = lids[i]; s_v5PlantId = av; }
            continue;
        }
        ++drops;
        std::printf("[CLOUD-KILL-DROP] f=%llu uuid=%s lid=%u applied=%u\n", static_cast<unsigned long long>(frame),
            avTag(av).c_str(), lids[i], on ? 1u : 0u);
        if (on) s_v5DropNow.emplace_back(lids[i], av);
    }
    if (drops) { ++g_v5.dropFrames; g_v5.dropRows += drops; g_v5.dropMax = std::max(g_v5.dropMax, drops); }
    if (!on) { std::memset(keep, 1, n); return n; }
    return n - drops;
}

namespace {
/* [MUDDY P v3 DROP] the per-frame keep step (rules at g_keepTrack). PIN_RENDER: hs-render, inside the processQueue export,
 * the census's thread; every read below takes its owner's lock alone (no nesting, no new lock-order edge). */
bool capMissHas(const Id& id) { std::lock_guard<std::mutex> lk(g_bdMutex); return g_capMiss.count(id) != 0; }
bool mapHeldHas(const Id& id) { std::lock_guard<std::mutex> lk(g_bdMutex); return g_mapHeld.count(id) != 0; }
/* the per-item form of keepOwed's filters: true once the item no longer owes. A wrong "done" costs one evaluation; a
 * missed one waits for the census. Advances tr.cursor; true = every tracked item is done. */
bool keepCursorDone(uint32_t lid, KeepTrack& tr, TextureManager& tm) {
    static CSceneObject row;   /* hs-render only; read for 'b' items, which sort last */
    bool haveRow = false;
    while (tr.cursor < tr.items.size()) {
        const KeepItem& k = tr.items[tr.cursor];
        bool done = false;
        if (k.kind == 'm') {
            MeshBuffersC_S* h = nullptr; uint8_t d = 0;
            mesh_peek_batch_impl(k.id.data(), 1u, &h);
            if (!h) mesh_dropped_mask_impl(k.id.data(), 1u, &d);
            done = h != nullptr || d != 0 || capMissHas(k.id);
        } else if (k.kind == 't') {
            done = tm.isResolved(k.id.data()) || tm.isFailed(k.id.data()) || tm.isPermanentlyDropped(k.id.data())
                || capMissHas(k.id) || mapHeldHas(k.id);
        } else {
            if (!haveRow) { haveRow = true; if (!scene_get_object(lid, &row)) row.texIdCount = 0; }
            const auto slot = bakeSlots.find(k.id);
            done = capMissHas(k.id) || (slot != bakeSlots.end() && slot->second < row.texIdCount
                                        && idOf(row.textureIDs[slot->second]) != Id{});
        }
        if (!done) return false;
        ++tr.cursor;
    }
    return true;
}
/* one avatar's census rows, fresh (scene_avatar_wait_parts_of); false = not an avatar now */
bool keepPartsOf(uint32_t lid, CSceneObject* row, std::vector<CAvatarWaitPart>& buf, uint32_t& n) {
    uint32_t errs = 0;
    for (;;) {
        if (!scene_avatar_wait_parts_of(lid, row, buf.data(), static_cast<uint32_t>(buf.size()), &n, &errs)) return false;
        if (n <= buf.size()) return true;
        buf.resize(n + 1);
    }
}
/* the census's predicate NOW on one avatar: scanAvatar + keepOwed with per-uuid reads of the census's sets */
bool keepEvalNow(uint32_t lid, TextureManager& tm, CSceneObject& avRow, AvScan& s, AvOwed& o) {
    static std::vector<CAvatarWaitPart> buf(512);
    uint32_t n = 0;
    if (!keepPartsOf(lid, &avRow, buf, n)) return false;
    std::vector<const CAvatarWaitPart*> ptrs(n);
    std::vector<uint8_t> ids(16u * static_cast<size_t>(n));
    for (uint32_t i = 0; i < n; ++i) { ptrs[i] = &buf[i]; std::memcpy(ids.data() + 16u * static_cast<size_t>(i), buf[i].meshId, 16); }
    std::vector<MeshBuffersC_S*> hs(n, nullptr);
    mesh_peek_batch_impl(ids.data(), n, hs.data());
    std::unordered_map<Id, MeshBuffersC_S*, IdHash> meshOf;
    meshOf.reserve(n);
    for (uint32_t i = 0; i < n; ++i) meshOf.emplace(idOf(buf[i].meshId), hs[i]);
    /* [MUDDY P v3 SETTLE] R2: per-id reads of g_capMiss / g_mapHeld (capMissHas / mapHeldHas, g_bdMutex alone each), never
     * a copy of either set per evaluation. */
    std::unordered_map<Id, bool, IdHash> have;   /* parts share textures: one read per uuid */
    scanAvatar(avRow, ptrs.data(), ptrs.size(),
        [&](const Id& m) -> const MeshBuffersC_S* { const auto f = meshOf.find(m); return f == meshOf.end() ? nullptr : f->second; },
        [](const Id&) { return static_cast<uint8_t>(0u); },   /* fp state feeds only the census's LOADGATE v2 owner ranks */
        [&](const Id& t) {
            const auto f = have.find(t);
            if (f != have.end()) return f->second;
            const bool h = tm.isResolved(t.data()) || tm.isFailed(t.data());
            have.emplace(t, h);
            return h;
        },
        [](const Id& t) { return mapHeldHas(t); },
        [](const CAvatarWaitPart&, const Id&) {}, [](const Id&) {}, s);
    std::vector<uint8_t> mm;
    mm.reserve(16u * s.missingMesh.size());
    for (const auto& id : s.missingMesh) mm.insert(mm.end(), id.begin(), id.end());
    std::vector<uint8_t> md(s.missingMesh.size(), 0);
    mesh_dropped_mask_impl(mm.data(), static_cast<uint32_t>(md.size()), md.data());
    IdSet meshDrop;
    size_t i = 0;
    for (const auto& id : s.missingMesh) { if (md[i++]) meshDrop.insert(id); }
    o = keepOwed(s, [&](const Id& m) { return meshDrop.count(m) != 0; }, [](const Id& x) { return capMissHas(x); },
                 [&](const Id& t) { return tm.isPermanentlyDropped(t.data()); });
    return true;
}
double usSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - t0).count();
}
/* every frame: (1) a dropped avatar whose cloud is gone now closes its linger; (2) cursorStep (not on census frames: the
 * census rebuilds the set) advances every kept avatar's cursor and evaluates the ones whose items are all done. The cost
 * (steady_clock = QPC, around both parts, only on frames with any work) is printed cumulative + max per census. */
void keepStepFrame(uint64_t frame, TextureManager& tm, bool cursorStep) {
    static uint64_t lastStep = 0;
    if (frame == lastStep) return;
    if (frame < lastStep) { g_keepTrack.clear(); g_lingerPending.clear(); g_frameDropped.clear(); }   /* frames restarted */
    lastStep = frame;
    const bool stepKeep = cursorStep && !g_keepTrack.empty();
    if (g_lingerPending.empty() && !stepKeep) return;
    const auto t0 = std::chrono::steady_clock::now();
    for (auto it = g_lingerPending.begin(); it != g_lingerPending.end(); ) {
        if (displayedClouds.count(it->first)) { ++it; continue; }
        const uint64_t lf = frame - it->second.dropF;
        (it->second.path == 'f' ? g_keepDrop.lingerF : g_keepDrop.lingerC).push_back(static_cast<uint32_t>(std::min<uint64_t>(lf, UINT32_MAX)));
        /* [MUDDY P v3 SETTLE] fromZero = frames from the settle run's first owed == 0 to the cloud gone (~W + linger); 0 with
         * zeroF=0 when the drop had no settle run (a latched / timed-out / census-only path) */
        const uint64_t zf = it->second.zeroF, fz = (zf && zf <= frame) ? frame - zf : 0;
        std::printf("[CLOUD-KEEP-LINGER] f=%llu uuid=%s lid=%u path=%c dropF=%llu linger=%llu zeroF=%llu fromZero=%llu\n",
            static_cast<unsigned long long>(frame), avTag(it->first).c_str(), it->second.lid, it->second.path,
            static_cast<unsigned long long>(it->second.dropF), static_cast<unsigned long long>(lf),
            static_cast<unsigned long long>(zf), static_cast<unsigned long long>(fz));
        it = g_lingerPending.erase(it);
    }
    if (stepKeep) {
        std::vector<uint32_t> out;
        /* [MUDDY P v3 SETTLE] due this frame = a settling avatar at its check time, else one whose cursor has passed every
         * tracked item. At most kKeepEvalsPerFrame are evaluated, starting after the last lid evaluated (sorted, wrapping);
         * the rest carry: a cursor stays at its end and a check time stays due, so they lead the next frame's list. */
        const double nowT = nowMs(), w = keepSettleMs();
        std::vector<uint32_t> due;
        for (auto& kv : g_keepTrack) {
            KeepTrack& tr = kv.second;
            if (tr.settling ? nowT >= tr.nextCheckMs : keepCursorDone(kv.first, tr, tm)) due.push_back(kv.first);
        }
        static uint32_t s_lastEvalLid = 0;
        if (due.size() > kKeepEvalsPerFrame) {
            std::sort(due.begin(), due.end());
            std::rotate(due.begin(), std::upper_bound(due.begin(), due.end(), s_lastEvalLid), due.end());
            g_keepDrop.carried += due.size() - kKeepEvalsPerFrame; ++g_keepDrop.capFrames;
            due.resize(kKeepEvalsPerFrame);
        }
        for (const uint32_t lid : due) {
            const auto ti = g_keepTrack.find(lid);
            if (ti == g_keepTrack.end()) continue;
            KeepTrack& tr = ti->second;
            s_lastEvalLid = lid;
            const auto e0 = std::chrono::steady_clock::now();
            static CSceneObject avRow;
            AvScan s; AvOwed o;
            const bool found = keepEvalNow(lid, tm, avRow, s, o) && idOf(avRow.fullId) == tr.avId;
            const double eUs = usSince(e0);
            ++g_keepDrop.evals; g_keepDrop.evalCumUs += eUs; g_keepDrop.evalMaxUs = std::max(g_keepDrop.evalMaxUs, eUs);
            if (!found) {   /* left the scene / lid reused: close any open window (no stale run on a return) */
                const auto g = cloudKeepRec.find(tr.avId);
                if (g != cloudKeepRec.end()) g->second.zeroSinceMs = -1;
                ++g_keepDrop.gone; out.push_back(lid); continue;
            }
            KeepRec& kr = cloudKeepRec[tr.avId];
            if (o.owed() == 0) {
                const double z0 = kr.zeroSinceMs;
                if (!kr.everComplete && !kr.timedOut) {
                    if (!keepSettleStep(kr, s.body, nowT, frame)) {   /* window open: stay kept, re-check at W/4 */
                        if (z0 < 0) ++g_keepDrop.settleStarts;
                        tr.settling = true; tr.items.clear(); tr.cursor = 0;
                        tr.nextCheckMs = std::min(nowT + w / 4.0, kr.zeroSinceMs + w);
                        continue;
                    }
                } else keepSettled(kr, s.body);   /* already latched (not normally tracked): drop at once, as before */
                const double settledMs = z0 < 0 ? 0.0 : nowT - z0;
                ++g_keepDrop.drops; out.push_back(lid); g_frameDropped[lid] = frame;
                const bool cloud = displayedClouds.count(tr.avId) != 0;
                if (cloud) g_lingerPending[tr.avId] = LingerRec{lid, frame, 'f', kr.zeroSinceF}; else ++g_keepDrop.noCloudF;
                std::printf("[CLOUD-KEEP-DROPPED] f=%llu uuid=%s lid=%u path=f cloud=%u body=%u items=%zu evalUs=%.0f"
                    " zeroF=%llu settleMs=%.0f\n",
                    static_cast<unsigned long long>(frame), avTag(tr.avId).c_str(), lid, cloud ? 1u : 0u, s.body,
                    tr.items.size(), eUs, static_cast<unsigned long long>(kr.zeroSinceF), settledMs);
            } else {
                if (keepOwedAgain(kr)) ++g_keepDrop.settleResets;
                tr.settling = false; keepItemsOf(o, tr.items); tr.cursor = 0; ++g_keepDrop.retracks;
            }
        }
        if (!out.empty()) {
            std::sort(out.begin(), out.end());
            {
                std::lock_guard<std::mutex> lk(g_bdMutex);
                g_cloudKeep.erase(std::remove_if(g_cloudKeep.begin(), g_cloudKeep.end(),
                    [&](uint32_t l) { return std::binary_search(out.begin(), out.end(), l); }), g_cloudKeep.end());
            }
            for (const uint32_t l : out) g_keepTrack.erase(l);
        }
    }
    const double us = usSince(t0);
    ++g_keepDrop.stepFrames; g_keepDrop.stepCumUs += us; g_keepDrop.stepMaxUs = std::max(g_keepDrop.stepMaxUs, us);
}
/* the census oracle's row key: one census row, order-free */
uint64_t partHash(const CAvatarWaitPart& p) {
    uint64_t h = 1469598103934665603ull;
    const auto mix = [&](const uint8_t* d, size_t n) { for (size_t i = 0; i < n; ++i) { h ^= d[i]; h *= 1099511628211ull; } };
    const uint8_t c = static_cast<uint8_t>(std::min<unsigned>(p.texIdCount, SCENE_MAX_TEX_IDS));
    mix(p.meshId, 16); mix(&c, 1); mix(&p.textureIDs[0][0], 16u * c); mix(&p.animeshHidden, 1);
    return h;
}
/* nearest-rank median / p95 / max of a sample list */
void lingerStats(std::vector<uint32_t> v, uint32_t& med, uint32_t& p95, uint32_t& mx) {
    med = p95 = mx = 0;
    if (v.empty()) return;
    std::sort(v.begin(), v.end());
    const auto rank = [&](double q) { size_t k = static_cast<size_t>(std::ceil(q * v.size())); return v[(k ? k : 1) - 1]; };
    med = rank(0.50); p95 = rank(0.95); mx = v.back();
}
}

void engine_avatar_wait(uint64_t frame, TextureManager& tm, const SceneGraph* scene) {
    g_bdFrame.store(frame, std::memory_order_relaxed);   /* [M6k-W2] the frame stamp of Haskell-side budget decisions */
    if (!enabled() || frame == 0) return;
    keepStepFrame(frame, tm, frame % 120 != 0);   /* [MUDDY P v3 DROP] every frame; the census frames rebuild the set below */
    if (frame % 120 != 0) return;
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
    /* [MUDDY P v2] CLOUD-KEEP (Envy 12-20, hole 2): the cloud retires only when ALL owed body geometry has committed,
     * not on the first drawn part. Per avatar: geomOwed = missing part meshes that are not terminal (permanently dropped
     * = the fetch gave up) and not capture-limited; bakeOwed = effB (own bake slots with no bake id, capture-limited
     * excluded) + published own bakes with no mip up yet (Envy decision 2, at the keep block). Other textures never keep
     * the cloud (texture-only cloud = BAD IDEA, Envy). An avatar is kept while
     * owed > 0, it was never seen geometry-complete (owed 0 with body > 0: sticky, so a later outfit change cannot bring
     * the cloud back = no flicker), and the NO-PROGRESS timer is inside kKeepTimeoutMs. The timer restarts when owed
     * first turns > 0 or DECREASES, and is frozen while every owed asset is an off-frustum never-requested mesh (nothing
     * is in play: the camera, not a dead asset, holds it; fix-list row 82 owns that fetch). A timeout is sticky too.
     * kKeepTimeoutMs = 180 s, from the v1 legs' [AVWAIT] lines (BoxName replay, ~4 fps, census = 120 frames ~ 30 s): the
     * longest unchanged in-play owed count on an avatar that later completed was 360 frames = 93 s (NEG, the budget
     * hold, f1320-f1680, 8 avatars); POS never held one for a full census. 180 s = 1.9x that, so a slow-but-moving load
     * keeps its cloud and a dead asset releases it. Wall clock, not frames: a fast box only adds margin. */
    /* KeepRec / cloudKeepRec: namespace scope since [MUDDY P v3 DROP] (the per-frame step settles avatars too) */
    static std::vector<uint32_t> prevBudgetHeld;   /* heldNoCloud keeps its v1 meaning: the last BUDGET set */
    static uint64_t keepTimeouts = 0;
    constexpr double kKeepTimeoutMs = 180000.0;
    static uint64_t previousFrame = 0;
    if (frame < previousFrame) { since.clear(); bdReset(); stallTrack.clear(); unstallRecv = 0; ftLeaves = {};   /* [M6k-W2] frames restarted: old stamps would read fresh */
                                 spinback.clear(); spinStarts = spinEnds = 0;                                   /* [REV3c] */
                                 cloudKeepRec.clear(); prevBudgetHeld.clear(); keepTimeouts = 0; }              /* [MUDDY P v2] */
    previousFrame = frame;
    unsigned waiting = 0, cloudDrawn = 0, cloudNoDraw = 0, drawnAvatars = 0, notreqSum = 0, animeshExcluded = 0;
    unsigned resNoDraw = 0, drawnLt = 0, drawnLtParts = 0;   /* [MUDDY ORACLE] print-only, [CLOUD-STUCK-SUM] */
    std::string drawnLtIds;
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
    IdSet avPartIds;                    /* [MUDDY F1] every delivered avatar's part meshes: the stop-water witness's key */
    std::unordered_map<uint32_t, bool> waitingCloud;   /* [MUDDY P] waiting avatar (local id) -> a cloud is displayed */
    std::vector<uint32_t> budgetHeldIds;   /* [MUDDY P] waiting avatars holding >= 1 budget reason (local ids): REPORT only */
    std::vector<uint32_t> cloudKeepIds;    /* [MUDDY P v2] the CLOUD-KEEP set (above): what the cloud block reads */
    std::unordered_map<uint32_t, KeepTrack> newTrack;   /* [MUDDY P v3 DROP] this census's owed items per kept avatar */
    uint32_t atlasHeldAv = 0;              /* [AVDEMAND] F2: avatars with >= 1 atlasPause / atlasFull reason */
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
        /* [MUDDY P v3 DROP] the part loop is scanAvatar now (shared with the per-frame keep step); the census passes its
         * snapshots and its witness hooks. The names below are the loop's old locals, unchanged for everything after it. */
        AvScan scan;
        bool avProt=false;                                    /* [M6p] */
        {
            const auto& gp = grouped[av.localId];
            scanAvatar(av, gp.data(), gp.size(),
                [&](const Id& m) -> const MeshBuffersC_S* { const auto f = meshes.find(m); return f == meshes.end() ? nullptr : f->second; },
                [&](const Id& m) { return static_cast<uint8_t>((fpSet.empty() || fpSet.count(m)) ? 0u : 1u); },
                [&](const Id& t) { return resident.count(t) != 0 || failed.count(t) != 0; },
                [&](const Id& t) { return mapHeld.count(t) != 0; },
                [&](const CAvatarWaitPart& part, const Id& mid) {
                    avPartIds.insert(mid);   /* [MUDDY F1] */
                    if (fpLive && !avProt && engine_fp_contains(part.meshId)) avProt=true;   /* [M6p] */
                },
                [&](const Id& t) { heldSeen.insert(t); }, scan);
        }
        const std::set<Id>& missingMesh = scan.missingMesh;
        const std::set<Id>& missingTex = scan.missingTex;
        const std::set<Id>& bakeMissing = scan.bakeMissing;
        const std::set<Id>& warmMeshes = scan.warmMeshes;
        const std::set<Id>& texOnLoaded = scan.texOnLoaded;   /* [M6k-W2c] */
        const std::map<Id, std::vector<Id>>& texMeshes = scan.texMeshes;
        const auto& texOwners = scan.texOwners;
        const unsigned body = scan.body, warm = scan.warm, excludedParts = scan.excludedParts;
        std::set<Id> budgetMesh;                              /* [M6k-W2c] */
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
        {   /* [MUDDY ORACLE] print-only: resident HOT rigged parts vs committed body draws for EVERY avatar ([CLOUD-STUCK]
             * prints that pair only while a cloud shows). resNoDraw = resident but nothing drawn; drawnLt = fewer committed
             * body draws than resident HOT rigged parts. No decision reads them. */
            const unsigned hot = body > warm ? body - warm : 0u;
            if (hot && !drawnParts) ++resNoDraw;
            if (drawnParts < hot) {
                ++drawnLt; drawnLtParts += hot - drawnParts;
                if (drawnLt <= 8) { if (!drawnLtIds.empty()) drawnLtIds += ','; drawnLtIds += avTag(avId); }
                /* [MUDDY ORACLE v2] drawnLt split, print-only, the first 8 per census. UNITS: hot counts census PARTS,
                 * drawn counts committed body FACES (committedSkinnedDrawParts). faces= classifies the avatar's
                 * REGISTERED skinned faces by the commit loop's ready clauses (SceneGraph::skinnedFaceReasons, the
                 * current registry); regParts = parts with >= 1 registered non-root face; unregLB = hot - regParts
                 * (floor 0) = a lower bound on HOT parts with no registered face at all (never handed to the scene). */
                if (drawnLt <= 8 && scene) {
                    uint32_t fr[8];
                    scene->skinnedFaceReasons(av.localId, &Renderer_PaletteStructurallyReady, fr);
                    std::printf("[AVWAIT-DRAWNLT] f=%llu uuid=%s lid=%u hot=%u drawn=%u regParts=%u unregLB=%u"
                                " faces=ready:%u,root:%u,twin:%u,noPal:%u,noVb:%u,noIb:%u,idx0:%u display_cloud=%u\n",
                        static_cast<unsigned long long>(frame), avTag(avId).c_str(), av.localId, hot, drawnParts, fr[7],
                        hot > fr[7] ? hot - fr[7] : 0u, fr[0], fr[1], fr[2], fr[3], fr[4], fr[5], fr[6], displayCloud ? 1u : 0u);
                }
            }
        }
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
            /* [MUDDY P v2] nothing missing and body > 0: geometry-complete. [MUDDY P v3 SETTLE] an avatar kept NOW settles
             * through the window here too (it stays in the keep set, complete for every other census purpose); one not kept
             * now latches at once as before. */
            auto& kr = cloudKeepRec[avId];
            const auto kt = g_keepTrack.find(av.localId);
            const bool keptNow = kt != g_keepTrack.end() && kt->second.avId == avId && !kr.everComplete && !kr.timedOut;
            if (!keptNow) keepSettled(kr, body);
            else {
                const bool opened = kr.zeroSinceMs < 0;
                if (!keepSettleStep(kr, body, started, frame)) {
                    if (opened) ++g_keepDrop.settleStarts;
                    cloudKeepIds.push_back(av.localId);
                    newTrack[av.localId].avId = avId;   /* no items: the per-frame step re-checks it next frame */
                }
            }
            continue;
        }
        ++waiting;
        waitingCloud[av.localId] = displayCloud;   /* [MUDDY P] heldNoCloud witness */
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
        const auto capMissFn = [&](const Id& x) { return capMiss.count(x) != 0; };
        for (const auto& id:missingTex) if (texInherits(scan, id, capMissFn)) texInh.insert(id);   /* [MUDDY P v3 DROP] shared */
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
        size_t kvGeom = 0, kvBake = 0; bool kvKept = false;   /* [MUDDY P v3] the keep inputs, for the [AVWAIT] suffix */
        {   /* [MUDDY P v2] CLOUD-KEEP (rules at cloudKeepRec): owed = keepOwed (the ONE predicate, shared with the per-frame
             * keep step since [MUDDY P v3 DROP]: non-terminal, non-capture-limited missing meshes + effB + published own
             * bakes with no mip up); inPlay = the owed assets that are not off-frustum never-requested meshes (meshWhy 'o'). */
            const AvOwed ko = keepOwed(scan, [&](const Id& m) { return meshDrop.count(m) != 0; }, capMissFn,
                                       [&](const Id& t) { return dropped.count(t) != 0; });
            const size_t geomOwed = ko.geomOwed(), bakeOwed = ko.bakeOwed();
            /* Envy decision 4: the freeze holds only while ALL owed meshes are off-frustum never-requested; any owed mesh
             * on-screen (or requested), or any owed bake, keeps the timer running (it thaws at the first census after). */
            size_t inPlay = bakeOwed;
            for (const auto& id : ko.geom) {
                const auto w = meshWhy.find(id);
                if (w == meshWhy.end() || w->second != 'o') ++inPlay;
            }
            const size_t owed = geomOwed + bakeOwed;
            kvGeom = geomOwed; kvBake = bakeOwed;   /* [MUDDY P v3] */
            /* [MUDDY P v3 DROP] REOWED witness (REPORT): an avatar the per-frame step dropped since the last census that this
             * census sees owing again (a part that arrived after the drop, or a drop the census would not have made) */
            const auto fd = g_frameDropped.find(av.localId);
            if (fd != g_frameDropped.end() && owed > 0) {
                ++g_keepDrop.reowed;
                std::printf("[CLOUD-KEEP-REOWED] f=%llu uuid=%s lid=%u dropF=%llu geom=%zu bake=%zu everComplete=%u display_cloud=%u reowed=%llu\n",
                    static_cast<unsigned long long>(frame), avTag(avId).c_str(), av.localId,
                    static_cast<unsigned long long>(fd->second), geomOwed, bakeOwed, cloudKeepRec[avId].everComplete ? 1u : 0u,
                    displayCloud ? 1u : 0u, static_cast<unsigned long long>(g_keepDrop.reowed));
            }
            auto& kr = cloudKeepRec[avId];
            /* [MUDDY P v3 SETTLE] owed == 0: an avatar kept NOW (tracked, same uuid, not latched) settles only through the
             * window (keepSettleStep, the per-frame step's rule); one not kept now settles at once as before (opening a
             * window for it would put up a cloud it does not have = flicker). owed > 0 ends any open window. */
            if (owed > 0 && keepOwedAgain(kr)) ++g_keepDrop.settleResets;
            if (owed == 0) {
                const auto kt = g_keepTrack.find(av.localId);
                const bool keptNow = kt != g_keepTrack.end() && kt->second.avId == avId && !kr.everComplete && !kr.timedOut;
                const bool opened = kr.zeroSinceMs < 0;
                if (!keptNow) keepSettled(kr, body);
                else if (!keepSettleStep(kr, body, started, frame)) {
                    if (opened) ++g_keepDrop.settleStarts;
                    cloudKeepIds.push_back(av.localId); kvKept = true;
                    auto& nt = newTrack[av.localId]; nt.avId = avId;   /* no items: the per-frame step re-checks it next frame */
                }
            }
            else if (!kr.everComplete && !kr.timedOut) {
                if (kr.lastOwed == 0 || owed < kr.lastOwed || inPlay == 0) kr.lastProgressMs = started;
                kr.lastOwed = owed;
                if (started - kr.lastProgressMs >= kKeepTimeoutMs) {
                    kr.timedOut = true; ++keepTimeouts;
                    std::printf("[AVWAIT-KEEP] f=%llu uuid=%s lid=%u phase=timeout owed=%zu geom=%zu bake=%zu inPlay=%zu stillMs=%.0f display_cloud=%u timeouts=%llu\n",
                        static_cast<unsigned long long>(frame), avTag(avId).c_str(), av.localId, owed, geomOwed, bakeOwed, inPlay,
                        started - kr.lastProgressMs, displayCloud ? 1u : 0u, static_cast<unsigned long long>(keepTimeouts));
                } else {
                    cloudKeepIds.push_back(av.localId); kvKept = true;   /* [MUDDY P v3] kvKept */
                    auto& nt = newTrack[av.localId]; nt.avId = avId; keepItemsOf(ko, nt.items);   /* [MUDDY P v3 DROP] */
                }
            }
            /* [MUDDY P v4 WITNESS] E3 owedNotKept (REPORT): owes, but latched or timed out above, so not kept */
            if (owed > 0 && !kvKept)
                v4OwedNotKept(frame, avId, av.localId, kr.everComplete ? 'l' : 't', geomOwed, bakeOwed);
        }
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
        {   /* [MUDDY P] held by a budget: any reason bdIsBudget counts (the same reasons budget_reasons= prints) */
            bool held = false;
            for (unsigned r=0; r<kBdCount && !held; ++r) held = avReasons[r] && bdIsBudget(static_cast<uint8_t>(r));
            if (held) budgetHeldIds.push_back(av.localId);
            if (avReasons[kBdAtlasPause] || avReasons[kBdAtlasFull]) ++atlasHeldAv;   /* [AVDEMAND] F2 */
        }
        for (const auto& id:bakeMissing) age('b',id);
        for (const auto& id:warmMeshes) age('w',id);
        if (!body && missingMesh.empty()) age('a',avId);
        const std::string m0=missingMesh.empty()?"-":shortId(*missingMesh.begin());
        const std::string t0=missingTex.empty()?"-":shortId(*missingTex.begin());
        const std::string w0=warmMeshes.empty()?"-":shortId(*warmMeshes.begin());
        if (waiting<=60) std::printf("[AVWAIT] uuid=%s state=%s waiting=mesh:%zu tex:%zu bake:%u notreq:%u oldest_ms=%.0f f=%llu queued=%u enqueue_out=%u texflight=%u texdrop=%u meshflight=%u meshdrop=%u body=%u warm=%u m0=%s t0=%s closure=%u display_cloud=%u meshstaged=%u warm_unique=%zu w0=%s notreq_budget=%u notreq_other=%u pumpq=%u queued_budget=%u staged_budget=%u flight_budget=%u budget_deferred=%u budget_reasons=%s cap_excluded=mesh:%u,tex:%u,bake:%u,other:%u cap_complete=%u prot=%u nr=none:%u,off:%u,atlas:%u tnr=none:%u,off:%u,atlas:%u,mesh:%u v2wait=%u stalled=%u quiet=%u cap_inherit=%u texshed=%u texshed_fp=%u lid=%u geom_owed=%zu bake_owed=%zu kept=%u\n",
            avTag(avId).c_str(),body?"partial":"cloud",missingMesh.size(),missingTex.size(),bakeMissing.empty()?0u:1u,notreq,oldest,
            static_cast<unsigned long long>(frame),queued,enqueueOut,texFlight,texDrop,meshReq,meshDropped,body,warm,m0.c_str(),t0.c_str(),snapshotErrors,displayCloud?1u:0u,meshStage,warmMeshes.size(),w0.c_str(),
            nrBudget,nrOther,pumpQ,queuedBudget,stagedBudget,flightBudget,avBudget?1u:0u,bdReasonList(avReasons).c_str(),
            exKind[1],exKind[2],exKind[3],exKind[4]+exKind[0],avCapComplete?1u:0u,avProt?1u:0u,
            nrNone,nrOff,nrAtlas,trNone,trOff,trAtlas,trMesh,v2wait,avStalled?1u:0u,avQuiet,exInh,shedOff,shedFp,
            av.localId,kvGeom,kvBake,kvKept?1u:0u);   /* [MUDDY P v3] lid + keep inputs: closes the replay gaps M1-M3 */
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
    /* [MUDDY P v2] publish the CLOUD-KEEP snapshot; [MUDDY F1] take the stop-water window and classify what the avatar
     * lane published against this census's avatar part list (avPart = an avatar's part mesh, scene = anything else). */
    uint32_t stopCalls = 0;
    std::vector<uint8_t> stopPub;
    const unsigned budgetHeldN = static_cast<unsigned>(budgetHeldIds.size());   /* report only since v2 */
    const unsigned cloudKeepN = static_cast<unsigned>(cloudKeepIds.size());
    std::vector<uint32_t> curKeep(cloudKeepIds);   /* [MUDDY P v3] this census's keep set = owing geometry / own bake NOW */
    std::sort(curKeep.begin(), curKeep.end());
    {
        std::lock_guard<std::mutex> lk(g_bdMutex);
        g_cloudKeep.swap(cloudKeepIds);
        stopCalls = g_stopCalls; g_stopCalls = 0;
        stopPub.swap(g_stopPub);
    }
    unsigned stopAvPub = 0;
    const unsigned stopPubN = static_cast<unsigned>(stopPub.size() / 16);
    for (unsigned i = 0; i < stopPubN; ++i) if (avPartIds.count(idOf(stopPub.data() + 16 * static_cast<size_t>(i)))) ++stopAvPub;
    /* [MUDDY P] heldNoCloud (v1 meaning, report): the LAST census's budget-held avatars that are still waiting now and
     * show no cloud. [MUDDY P v2] keepNoCloud (the v2 P5 witness): the same over the keep snapshot the cloud block has
     * used since the last census (cloudKeepIds holds it after the swap). POS bar = 0 (the self avatar, when it is kept and
     * the self cloud is off, is the one known benign count). */
    const auto noCloud = [&](const std::vector<uint32_t>& set) {
        unsigned n = 0;
        for (const uint32_t lid : set) { const auto w = waitingCloud.find(lid); if (w != waitingCloud.end() && !w->second) ++n; }
        return n;
    };
    const unsigned heldNoCloud = noCloud(prevBudgetHeld);
    const unsigned keepNoCloud = noCloud(cloudKeepIds);
    /* [MUDDY P v3] keepOwedNoCloud (the v3 P5 census witness, Envy 12-20 decision 1): the keep set the cloud block used
     * since the last census (cloudKeepIds after the swap) narrowed to the avatars that STILL owe geometry or an own bake
     * now (curKeep; a timed-out avatar leaves it), waiting with no cloud. keepNoCloud (v2: the stale set tested against
     * "waiting", which also counts non-bake texture misses) stays as REPORT. */
    unsigned keepOwedNoCloud = 0;
    for (const uint32_t lid : cloudKeepIds) {
        if (!std::binary_search(curKeep.begin(), curKeep.end(), lid)) continue;
        const auto w = waitingCloud.find(lid);
        if (w != waitingCloud.end() && !w->second) ++keepOwedNoCloud;
    }
    prevBudgetHeld.swap(budgetHeldIds);
    {   /* [MUDDY P v3 DROP] the census side of the change-driven drop. (a) Census drops = the set the cloud block used since
         * the last census (cloudKeepIds after the swap) minus this census's set: a linger starts at this frame (path 'c';
         * a census-granular start, so it UNDER-states). Timeouts are counted apart (not a "settled" drop). Re-kept avatars
         * end any pending linger (the rule keeps their cloud). (b) The tracks follow the new set. (c) ORACLE (REPORT): the
         * per-avatar part list the per-frame step reads (scene_avatar_wait_parts_of) vs this census's snapshot rows, for up
         * to 4 kept avatars per census (rotating); a scene write between the two reads can show as a mismatch. */
        for (const uint32_t lid : cloudKeepIds) {
            if (std::binary_search(curKeep.begin(), curKeep.end(), lid)) continue;
            const auto t = g_keepTrack.find(lid);
            if (t == g_keepTrack.end()) continue;
            const auto kr = cloudKeepRec.find(t->second.avId);
            if (kr != cloudKeepRec.end() && kr->second.timedOut) { ++g_keepDrop.timeoutDrops; continue; }
            ++g_keepDrop.censusDrops;
            if (displayedClouds.count(t->second.avId))
                g_lingerPending[t->second.avId] = LingerRec{lid, frame, 'c', kr != cloudKeepRec.end() ? kr->second.zeroSinceF : 0};
            else ++g_keepDrop.noCloudC;
        }
        for (const auto& kv : newTrack) g_lingerPending.erase(kv.second.avId);
        g_keepTrack.swap(newTrack);
        g_frameDropped.clear();
        static size_t partRot = 0;
        static std::vector<CAvatarWaitPart> ownBuf(512);
        const size_t nk = curKeep.size();
        for (size_t c = 0; c < std::min<size_t>(4u, nk); ++c) {
            const uint32_t lid = curKeep[(partRot + c) % nk];
            std::vector<uint64_t> snapH, ownH;
            for (const auto* pp : grouped[lid]) snapH.push_back(partHash(*pp));
            uint32_t n = 0;
            if (keepPartsOf(lid, nullptr, ownBuf, n)) for (uint32_t i = 0; i < n; ++i) ownH.push_back(partHash(ownBuf[i]));
            std::sort(snapH.begin(), snapH.end()); std::sort(ownH.begin(), ownH.end());
            ++g_keepDrop.partChecks;
            if (snapH != ownH) {
                ++g_keepDrop.partMism;
                if (g_keepDrop.partMism <= 20)
                    std::printf("[CLOUD-KEEP-PARTS] f=%llu lid=%u snapParts=%zu ownParts=%zu mism=%llu\n",
                        static_cast<unsigned long long>(frame), lid, snapH.size(), ownH.size(),
                        static_cast<unsigned long long>(g_keepDrop.partMism));
            }
        }
        partRot += 4;
        uint32_t fMed, fP95, fMax, cMed, cP95, cMax;
        lingerStats(g_keepDrop.lingerF, fMed, fP95, fMax);
        lingerStats(g_keepDrop.lingerC, cMed, cP95, cMax);
        /* cumulative for the session; costs in microseconds (steady_clock); linger in frames, nearest-rank */
        std::printf("[CLOUD-KEEP-DROP] f=%llu on=%u kept=%u stepFrames=%llu stepCumUs=%.0f stepMaxUs=%.0f evals=%llu evalCumUs=%.0f"
            " evalMaxUs=%.0f drops=%llu retracks=%llu gone=%llu censusDrops=%llu timeoutDrops=%llu noCloudF=%llu noCloudC=%llu"
            " reowed=%llu lingerPending=%zu lingerN=%zu lingerMed=%u lingerP95=%u lingerMax=%u cLingerN=%zu cLingerMed=%u"
            " cLingerP95=%u cLingerMax=%u partChecks=%llu partMism=%llu"
            " settleW=%.0f settleStarts=%llu settleResets=%llu evalCap=%zu carried=%llu capFrames=%llu\n",
            static_cast<unsigned long long>(frame), 1u /* on=: always 1 since the knob went; field kept for readers */, cloudKeepN,
            static_cast<unsigned long long>(g_keepDrop.stepFrames), g_keepDrop.stepCumUs, g_keepDrop.stepMaxUs,
            static_cast<unsigned long long>(g_keepDrop.evals), g_keepDrop.evalCumUs, g_keepDrop.evalMaxUs,
            static_cast<unsigned long long>(g_keepDrop.drops), static_cast<unsigned long long>(g_keepDrop.retracks),
            static_cast<unsigned long long>(g_keepDrop.gone), static_cast<unsigned long long>(g_keepDrop.censusDrops),
            static_cast<unsigned long long>(g_keepDrop.timeoutDrops), static_cast<unsigned long long>(g_keepDrop.noCloudF),
            static_cast<unsigned long long>(g_keepDrop.noCloudC), static_cast<unsigned long long>(g_keepDrop.reowed),
            g_lingerPending.size(), g_keepDrop.lingerF.size(), fMed, fP95, fMax, g_keepDrop.lingerC.size(), cMed, cP95, cMax,
            static_cast<unsigned long long>(g_keepDrop.partChecks), static_cast<unsigned long long>(g_keepDrop.partMism),
            keepSettleMs(), static_cast<unsigned long long>(g_keepDrop.settleStarts),
            static_cast<unsigned long long>(g_keepDrop.settleResets), kKeepEvalsPerFrame,
            static_cast<unsigned long long>(g_keepDrop.carried), static_cast<unsigned long long>(g_keepDrop.capFrames));
        v4WitnessPrint(frame);   /* [MUDDY P v4 WITNESS] P5E rows + [CLOUD-KEEP-V4] (E1-E4), print-only */
    }
    since.swap(next);
    stallTrack.swap(stallNext);
    avwait_stall::ft_close(ftLeaves, std::move(ftNow), ftMiss);   /* [REV3b] */
    if (plStalled > 8) stuck += "+" + std::to_string(plStalled - 8);
    if (frame >= 3000) std::printf("[CLOUD-STUCK-SUM] f=%llu cloud_drawn=%u cloud_no_draw=%u displayed_clouds=%zu total=%u snapshot_errors=%u drawn_avatars=%u display_basis=live_emitters draw_basis=committed_body_commands"
        " resNoDraw=%u drawnLt=%u drawnLtParts=%u drawnLtIds=%s\n",   /* [MUDDY ORACLE] */
        static_cast<unsigned long long>(frame),cloudDrawn,cloudNoDraw,displayedClouds.size(),avatarCount,snapshotErrors,drawnAvatars,
        resNoDraw,drawnLt,drawnLtParts,drawnLtIds.empty()?"-":drawnLtIds.c_str());
    g_avwaitWaiting.store(waiting, std::memory_order_relaxed); g_avwaitTotal.store(avatarCount, std::memory_order_relaxed);
    g_avwaitNotreq.store(notreqSum, std::memory_order_relaxed); g_avwaitDrawn.store(drawnAvatars, std::memory_order_relaxed);
    g_avwaitAtlasHeldAv.store(atlasHeldAv, std::memory_order_relaxed);   /* [AVDEMAND] F2 */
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
                    " texShed=%u texShedFp=%u shedAv=%u texShedOn=%d spinStarts=%llu spinEnds=%llu"   /* [REV3c] */
                    /* [MUDDY F1] pump calls at the stop water since the last census, the uuids the avatar lane published in
                     * them, how many of those are an avatar's part mesh (this census's list) and how many are not; avLane =
                     * 1 on / 0 opt-out / 2 NEGCTL. [MUDDY P] budgetHeld = waiting avatars held by a budget (report only since
                     * v2); heldNoCloud = the last budget set's avatars still waiting with no cloud. [MUDDY P v2] cloudKeep =
                     * this census's CLOUD-KEEP set (what the cloud block reads from now on); keepNoCloud = the last keep
                     * set's avatars still waiting with no cloud (the v2 P5 witness); keepTimeouts = cumulative timeouts.
                     * [MUDDY P v3] keepOwedNoCloud = the v3 P5 census witness (computed at the swap below). */
                    " stopCalls=%u stopPub=%u avPub=%u scenePub=%u avLane=%d budgetHeld=%u heldNoCloud=%u"
                    " cloudKeep=%u keepNoCloud=%u keepTimeouts=%llu keepOwedNoCloud=%u\n",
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
                    static_cast<unsigned long long>(spinStarts), static_cast<unsigned long long>(spinEnds),
                    stopCalls, stopPubN, stopAvPub, stopPubN - stopAvPub, avLaneMode(), budgetHeldN, heldNoCloud,
                    cloudKeepN, keepNoCloud, static_cast<unsigned long long>(keepTimeouts), keepOwedNoCloud);
    }
    std::fflush(stdout);
}
