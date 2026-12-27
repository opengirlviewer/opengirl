#pragma once
// [TEXANIM] runtime: source table, per-face animated material copies, per-frame evaluator. Lane D 2026-10-01.
// Included once, by draw_builder.cpp. Spec: memory/_LANED_TEXANIM_SPEC_2026-10-01.md.
//
// Classes (PIN taxonomy): intake (renderer_texanim_set/_clear) is FREE, any thread, POD into a queue.
// Table apply (renderer_texanim_frame) and the evaluator (frame hook, after the slot fence) are PIN_RENDER,
// C++ over POD, no thunks forced. Draw-time lookups run on hs-render (prims, HUD) and on the engine-frame
// thread (rigged attachments); they share `mu`, a LEAF lock never held across a Renderer_* call.
//
// Copy lifetime: one copy per (localId, face) for the source's UUID. A copy is never re-pointed at another
// object: a cleared source leaves its copy restored to the base look; a reused localId orphans the old copy.
// World copies retire at the TP flush (same safety argument as releaseMaterialCache), HUD copies at the next
// HUD rebuild that no longer names them. Bound kMaxCopies; past it a face draws its static base material and
// `overflow` counts it. Never a wrong face.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "texanim_eval.h"
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>
#include <vector>

extern void (*g_materialFrameHook)();   // resource_manager.h MaterialFrameHook; called after the slot fence
// The includer's reaction to a changed source table (draw_builder: join the engine-frame worker, then drop the feed
// build plan's cached face materials so animated faces re-resolve to their copies).
#ifndef TEXANIM_ON_TABLE_CHANGED
#define TEXANIM_ON_TABLE_CHANGED() ((void)0)
#endif

namespace texanim_rt {

constexpr uint32_t kMaxCopies = 4096;
constexpr uint32_t kMaxSources = 8192;

struct Source {
    uint8_t uuid[16]{}; uint8_t bytes[16]{}; texanim::Block block;
    double d0 = 0; int64_t anchorNs = 0;           // travelled distance d(t) = d0 + rate * (t - anchor)
    uint32_t resends = 0, restarts = 0, carried = 0;
    uint64_t serial = 0;                            // moves on every change of this lid's source
    uint64_t evalFrame = 0; texanim::Value value;   // per-frame value cache
};
struct Copy {
    uint32_t lid = 0, face = 0; uint8_t uuid[16]{};
    uint64_t handle = 0, base = 0, baseSerial = 0;  // baseSerial 0: re-derive from base before the next write
    TexAnimBaseInfo info{}; bool infoValid = false;
    bool hud = false, restored = false;
    uint64_t hudBuild = 0, lookups = 0;            // lookups: draw-time re-resolves (frustum re-entry, LOD, rebuilds)
    TextureTransform lastUv[4]{}; uint32_t writtenMask = 0;
};
struct Op { uint8_t kind = 0; uint32_t lid = 0; uint8_t uuid[16]{}; uint8_t bytes[16]{}; uint64_t epoch = 0; int64_t ns = 0; };

static bool enabled() {
    static const bool on = [] { const char* v = og_getenv("OPENGIRL_TEXTURE_ANIMATION"); return !(v && std::strcmp(v, "0") == 0); }();
    return on;
}
static bool envOn(const char* name) { const char* v = og_getenv(name); return !(v && std::strcmp(v, "0") == 0); }
// Mode-math opt-out (texanim_eval.h Opts), read once: OPENGIRL_TEXANIM_LEN0=0. The two OPEN readings (D1 length-0
// ROTATE/SCALE, D2 stepped) keep their Opts defaults (off = pre-item-67) and have no env switch.
static const texanim::Opts& opts() {
    static const texanim::Opts o = [] { texanim::Opts x; x.lengthDefault = envOn("OPENGIRL_TEXANIM_LEN0"); return x; }();
    return o;
}
// [TEXANIM-LEGACYMAPS] public llSetTextureAnim caveat: while an animation runs, a Blinn-Phong face's normal and
// specular maps follow the diffuse transform. On the animated face they now take the animated slot-0 transform.
// OPENGIRL_TEXANIM_LEGACY_MAPS=0 keeps their own authored transforms (the old behaviour).
static bool legacyMapsFollow() { static const bool on = envOn("OPENGIRL_TEXANIM_LEGACY_MAPS"); return on; }
static int64_t nowNs() {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now().time_since_epoch()).count();
}

static std::mutex intakeMu; static std::vector<Op> intake;
static std::mutex mu;
static std::unordered_map<uint32_t, Source> table;
static std::unordered_map<uint64_t, Copy> copies;  // key (lid << 8) | face
static std::vector<Copy> orphans;                 // replaced identities, kept until their retire point
static uint64_t tableEpoch = 0, serialNext = 0, hudBuildSerial = 1, frames = 0;
static std::atomic<uint64_t> lidBits[1024];       // set-only prefilter on lid & 0xFFFF; cleared at epoch change
static std::vector<uint64_t> pendingRetire;
static std::thread::id renderThread;
struct Counters {
    uint64_t starts = 0, resends = 0, restarts = 0, carried = 0, clears = 0, rejects = 0, staleEpoch = 0;
    uint64_t overflow = 0, failures = 0, minted = 0, refreshes = 0, retired = 0, writes = 0, restores = 0;
    uint64_t threadMismatch = 0, peakCopies = 0;
};
static Counters n;
static double evalUsSum = 0, evalUsMax = 0, writesWindow = 0, framesWindow = 0;

static inline bool prefilter(uint32_t lid) {
    return (lidBits[(lid & 0xFFFFu) >> 6].load(std::memory_order_relaxed) >> (lid & 63)) & 1u;
}
static inline void prefilterSet(uint32_t lid) {
    lidBits[(lid & 0xFFFFu) >> 6].fetch_or(1ull << (lid & 63), std::memory_order_relaxed);
}
static inline double distanceAt(const Source& s, int64_t t) {
    return s.d0 + double(s.block.rate) * double(t - s.anchorNs) * 1e-9;
}
static const texanim::Value& valueAt(Source& s, int64_t t, uint64_t frame) {
    if (s.evalFrame != frame || frame == 0) { s.value = texanim::evaluate(s.block, distanceAt(s, t), opts()); s.evalFrame = frame; }
    return s.value;
}
static inline texanim::UV toUV(const TextureTransform& t) {
    texanim::UV u; u.offset[0] = t.offset[0]; u.offset[1] = t.offset[1]; u.scale[0] = t.scale[0]; u.scale[1] = t.scale[1]; u.rotation = t.rotation; return u;
}
static inline TextureTransform fromUV(const texanim::UV& u) {
    TextureTransform t; t.offset[0] = u.offset[0]; t.offset[1] = u.offset[1]; t.scale[0] = u.scale[0]; t.scale[1] = u.scale[1]; t.rotation = u.rotation; return t;
}
// PBR materials animate all four texture transforms. Legacy materials animate the base-colour transform; their
// normal (slot 1) and specular (slot 2) maps take that same animated transform ([TEXANIM-LEGACYMAPS]); slot 3 keeps its own.
static void animatedUV(const texanim::Block& b, const texanim::Value& v, const TexAnimBaseInfo& info, TextureTransform out[4]) {
    for (int i = 0; i < 4; ++i)
        out[i] = (i == 0 || info.pbr) ? fromUV(texanim::apply(b, v, toUV(info.uv[i]), info.khr[i])) : info.uv[i];
    if (!info.pbr && legacyMapsFollow()) { out[1] = out[0]; out[2] = out[0]; }
}

// Apply queued intake under `mu`. True when the drawn face set may have changed.
static bool applyIntakeLocked(std::vector<Op>& ops) {
    bool changed = false;
    for (const Op& op : ops) {
        if (op.epoch < tableEpoch) { ++n.staleEpoch; continue; }
        if (op.epoch > tableEpoch) {
            tableEpoch = op.epoch; table.clear(); changed = true;
            for (auto& w : lidBits) w.store(0, std::memory_order_relaxed);
        }
        auto it = table.find(op.lid);
        if (op.kind == 1) {   // clear
            if (it != table.end()) { table.erase(it); ++n.clears; changed = true; }
            continue;
        }
        texanim::Block b;
        const bool decoded = texanim::decode(op.bytes, 16, b);
        if (!decoded || !(b.mode & texanim::ON)) {   // ON clear or malformed: the face returns to its base look
            if (it != table.end()) { table.erase(it); ++n.clears; changed = true; }
            if (!decoded) ++n.rejects;
            continue;
        }
        if (it != table.end() && std::memcmp(it->second.uuid, op.uuid, 16) == 0) {
            Source& s = it->second;
            const texanim::Reapply r = texanim::reapply(s.bytes, s.block, op.bytes, b);   // restart rule: bytes only
            if (r == texanim::Reapply::Resend) { ++s.resends; ++n.resends; continue; }
            if (r == texanim::Reapply::Carry) { s.d0 = distanceAt(s, op.ns); ++s.carried; ++n.carried; }
            else { s.d0 = 0; ++s.restarts; ++n.restarts; }
            s.anchorNs = op.ns; s.block = b; std::memcpy(s.bytes, op.bytes, 16); s.serial = ++serialNext; s.evalFrame = 0;
            changed = true; continue;
        }
        if (it == table.end() && table.size() >= kMaxSources) { ++n.rejects; continue; }
        Source s; std::memcpy(s.uuid, op.uuid, 16); std::memcpy(s.bytes, op.bytes, 16); s.block = b;
        s.anchorNs = op.ns; s.serial = ++serialNext;
        table[op.lid] = s; prefilterSet(op.lid); ++n.starts; changed = true;
    }
    return changed;
}

// Draw-time substitution. Any build thread. Returns `base` unless this face has a live source and a copy.
// [POOLFULL] *noCopy = true when the face should have its own copy and got none (the texture stands still).
static uint64_t lookup(uint32_t lid, const uint8_t uuid[16], uint32_t face, uint64_t base, bool hud, bool* noCopy = nullptr) {
    if (!enabled() || !base || face > 255 || !prefilter(lid)) return base;
    const uint64_t key = (uint64_t(lid) << 8) | face;
    texanim::Block block; double d = 0;
    {
        std::lock_guard<std::mutex> lk(mu);
        auto s = table.find(lid);
        if (s == table.end() || std::memcmp(s->second.uuid, uuid, 16) != 0 || !texanim::includesFace(s->second.block, face)) return base;
        auto c = copies.find(key);
        if (c != copies.end() && std::memcmp(c->second.uuid, uuid, 16) == 0) {
            Copy& cp = c->second;
            if (!cp.handle) return base;                       // another thread is minting it
            if (cp.base != base) { cp.base = base; cp.baseSerial = 0; cp.writtenMask = 0; }
            cp.restored = false; ++cp.lookups;
            if (hud) cp.hudBuild = hudBuildSerial;
            return cp.handle;
        }
        if (c != copies.end()) { orphans.push_back(c->second); copies.erase(c); }   // localId reused by another object
        if (copies.size() + orphans.size() >= kMaxCopies) { ++n.overflow; return base; }
        Copy nc; nc.lid = lid; nc.face = face; std::memcpy(nc.uuid, uuid, 16); nc.base = base; nc.hud = hud; nc.hudBuild = hudBuildSerial;
        copies.emplace(key, nc);
        block = s->second.block; d = distanceAt(s->second, nowNs());
    }
    TexAnimBaseInfo info{};
    uint64_t h = 0;
    TextureTransform uv[4];
    if (Renderer_TexAnimReadBase(base, &info)) {
        animatedUV(block, texanim::evaluate(block, d, opts()), info, uv);
        h = Renderer_TexAnimCreateCopy(base, uv);
    }
    std::lock_guard<std::mutex> lk(mu);
    auto c = copies.find(key);
    if (c == copies.end() || std::memcmp(c->second.uuid, uuid, 16) != 0 || c->second.handle) {
        if (h) pendingRetire.push_back(h);                     // the reservation was withdrawn meanwhile
        return base;
    }
    if (!h) { copies.erase(c); ++n.failures; if (noCopy) *noCopy = true; return base; }
    Copy& cp = c->second;
    cp.handle = h; cp.info = info; cp.infoValid = true;
    cp.baseSerial = cp.base == base ? info.publishSerial : 0;
    for (int i = 0; i < 4; ++i) cp.lastUv[i] = uv[i];
    cp.writtenMask = ~0u;                                      // create wrote every slot
    ++n.minted;
    const uint64_t live = copies.size() + orphans.size();
    if (live > n.peakCopies) n.peakCopies = live;
    return h;
}

// Face collapse guard: an addressed single face must not share the object's one draw.
static bool addressesSingleFace(uint32_t lid, const uint8_t uuid[16]) {
    if (!enabled() || !prefilter(lid)) return false;
    std::lock_guard<std::mutex> lk(mu);
    auto s = table.find(lid);
    return s != table.end() && std::memcmp(s->second.uuid, uuid, 16) == 0 && s->second.block.face >= 0;
}

// Default-off animated reflection capture (OPENGIRL_ANIMATED_IBL=1): discrete frame sources on its measured grids,
// as atlas rows carrying the current cell. Render thread.
[[maybe_unused]] static void atlasRows(std::vector<TextureAtlasRowV1>& out, uint64_t& epoch) {
    out.clear();
    std::lock_guard<std::mutex> lk(mu);
    epoch = tableEpoch;
    const int64_t now = nowNs();
    for (auto& kv : table) {
        Source& s = kv.second;
        if (texanim::kind(s.block) != texanim::Kind::Frame || (s.block.mode & texanim::SMOOTH)) continue;
        const uint32_t nx = texanim::gridX(s.block), ny = texanim::gridY(s.block);
        if (!textureAtlasGridSupported(nx, ny)) continue;
        const texanim::Value v = texanim::evaluate(s.block, distanceAt(s, now), opts());
        TextureAtlasRowV1 r{};
        std::memcpy(r.uuid, s.uuid, 16); r.localId = kv.first; r.face = s.block.face;
        r.frameIndex = uint32_t(v.row) * nx + uint32_t(v.col); r.sizeX = nx; r.sizeY = ny; r.revision = s.serial;
        out.push_back(r);
    }
}

// [MATSWEEP] the material each copy was made from: a refresh reads it again (every 16 frames).
template <class Fn>
static void forEachBase(Fn&& fn) {
    std::lock_guard<std::mutex> lk(mu);
    for (const auto& kv : copies) fn(kv.second.base);
}

static void retire(std::vector<uint64_t>& handles) {
    if (handles.empty()) return;
    renderer_queue_material_destroy_batch(handles.data(), uint32_t(handles.size()));
    n.retired += handles.size();
    handles.clear();
}

static std::vector<uint64_t> dumpFrames() {
    std::vector<uint64_t> out;
    if (const char* v = og_getenv("OPENGIRL_TEXANIM_DUMP_AT")) {
        const char* p = v;
        while (*p) { char* e = nullptr; unsigned long long f = std::strtoull(p, &e, 10); if (e == p) break; out.push_back(f); p = *e ? e + 1 : e; }
    }
    return out;
}
static void hex16(const uint8_t* b, char* out) { for (int i = 0; i < 16; ++i) std::snprintf(out + 2 * i, 3, "%02x", b[i]); }

struct Write { uint64_t handle, base, key; bool refresh; TextureTransform uv[4]; texanim::Block block; texanim::Value value; };

// The frame hook: once per frame, owner thread, after the slot fence and the material drains, before recording.
static void evaluateFrame() {
    if (!enabled()) return;
    if (renderThread != std::thread::id() && std::this_thread::get_id() != renderThread) ++n.threadMismatch;
    const auto t0 = std::chrono::steady_clock::now();
    static const std::vector<uint64_t> dumpAt = dumpFrames();
    static std::vector<Write> writes; writes.clear();
    std::vector<uint64_t> retireNow;
    const int slot = Renderer_TexAnimCurrentSlot();
    if (slot < 0) return;
    const uint32_t slotBit = 1u << slot;
    uint64_t frame;
    bool dump = false;
    const int64_t now = nowNs();   // one clock sample per frame: evaluation and dump agree
    {
        std::lock_guard<std::mutex> lk(mu);
        frame = ++frames;
        for (uint64_t f : dumpAt) dump |= f == frame;
        retireNow.swap(pendingRetire);
        for (auto& kv : copies) {
            Copy& c = kv.second;
            if (!c.handle || !c.infoValid) continue;
            auto s = table.find(c.lid);
            const bool live = s != table.end() && std::memcmp(s->second.uuid, c.uuid, 16) == 0 && texanim::includesFace(s->second.block, c.face);
            Write w; w.handle = c.handle; w.base = c.base; w.key = kv.first;
            // Staggered base re-derive: every 16 frames per copy, or at once after a base handle change.
            w.refresh = c.baseSerial == 0 || ((frame + kv.first) & 15) == 0;
            if (!live) {
                if (c.restored) continue;
                c.restored = true; ++n.restores;
                for (int i = 0; i < 4; ++i) w.uv[i] = c.info.uv[i];
                w.block = texanim::Block{}; w.value = texanim::Value{};
                w.block.mode = 0;
                writes.push_back(w); continue;
            }
            w.block = s->second.block; w.value = valueAt(s->second, now, frame);
            animatedUV(w.block, w.value, c.info, w.uv);
            const bool same = std::memcmp(w.uv, c.lastUv, sizeof(w.uv)) == 0;
            if (same && (c.writtenMask & slotBit) && !w.refresh) continue;
            writes.push_back(w);
        }
    }
    uint32_t written = 0;
    for (Write& w : writes) {
        bool full = false;
        TexAnimBaseInfo info{};
        if (w.refresh && Renderer_TexAnimReadBase(w.base, &info)) {
            std::lock_guard<std::mutex> lk(mu);
            auto c = copies.find(w.key);
            if (c == copies.end() || c->second.handle != w.handle) continue;
            if (info.publishSerial != c->second.baseSerial) {
                c->second.info = info; c->second.baseSerial = info.publishSerial; full = true;
                if (w.block.mode) animatedUV(w.block, w.value, info, w.uv);
                else for (int i = 0; i < 4; ++i) w.uv[i] = info.uv[i];
            }
        }
        const bool ok = full ? Renderer_TexAnimRefreshCopy(w.handle, w.base, w.uv) : Renderer_TexAnimWriteUV(w.handle, w.uv);
        std::lock_guard<std::mutex> lk(mu);
        auto c = copies.find(w.key);
        if (c == copies.end() || c->second.handle != w.handle) continue;
        if (!ok) { ++n.failures; continue; }
        if (full) ++n.refreshes;
        Copy& cp = c->second;
        if (std::memcmp(cp.lastUv, w.uv, sizeof(w.uv)) != 0 || full) { std::memcpy(cp.lastUv, w.uv, sizeof(w.uv)); cp.writtenMask = full ? ~0u : 0u; }
        cp.writtenMask |= slotBit;
        ++written;
    }
    retire(retireNow);
    n.writes += written;
    const double us = std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - t0).count();
    evalUsSum += us; if (us > evalUsMax) evalUsMax = us; writesWindow += written; framesWindow += 1;
    if (dump) {
        std::lock_guard<std::mutex> lk(mu);
        for (auto& kv : copies) {
            const Copy& c = kv.second;
            auto s = table.find(c.lid);
            if (!c.handle || !c.infoValid || s == table.end() || std::memcmp(s->second.uuid, c.uuid, 16) != 0 || !texanim::includesFace(s->second.block, c.face)) continue;
            char u[33], b[33]; hex16(c.uuid, u); hex16(s->second.bytes, b);
            const Source& src = s->second;
            std::printf("[TEXANIM-DUMP] f=%llu lid=%u uuid=%s face=%u hud=%d pbr=%d khr=%d handle=%llu lookups=%llu block=%s d=%.9g tAnchor=%.6f"
                        " resends=%u restarts=%u carried=%u orig=%.9g,%.9g,%.9g,%.9g,%.9g out=%.9g,%.9g,%.9g,%.9g,%.9g\n",
                (unsigned long long)frame, c.lid, u, c.face, int(c.hud), int(c.info.pbr), int(c.info.khr[0]), (unsigned long long)c.handle,
                (unsigned long long)c.lookups, b, distanceAt(src, now), double(now - src.anchorNs) * 1e-9,
                src.resends, src.restarts, src.carried,
                c.info.uv[0].offset[0], c.info.uv[0].offset[1], c.info.uv[0].scale[0], c.info.uv[0].scale[1], c.info.uv[0].rotation,
                c.lastUv[0].offset[0], c.lastUv[0].offset[1], c.lastUv[0].scale[0], c.lastUv[0].scale[1], c.lastUv[0].rotation);
        }
        std::fflush(stdout);
    }
    if (frame % 600 == 0) {
        size_t sources, live, hudCopies = 0;
        { std::lock_guard<std::mutex> lk(mu); sources = table.size(); live = copies.size(); for (auto& kv : copies) hudCopies += kv.second.hud; }
        std::printf("[TEXANIM] f=%llu sources=%zu copies=%zu hudCopies=%zu orphans=%zu peakCopies=%llu bound=%u overflow=%llu"
                    " evalUs=%.1f evalUsMax=%.1f writesPerFrame=%.1f starts=%llu resends=%llu restarts=%llu carried=%llu clears=%llu"
                    " rejects=%llu staleEpoch=%llu minted=%llu refreshes=%llu restores=%llu retired=%llu failures=%llu threadMismatch=%llu\n",
            (unsigned long long)frame, sources, live, hudCopies, orphans.size(), (unsigned long long)n.peakCopies, kMaxCopies,
            (unsigned long long)n.overflow, evalUsSum / std::max(1.0, framesWindow), evalUsMax, writesWindow / std::max(1.0, framesWindow),
            (unsigned long long)n.starts, (unsigned long long)n.resends, (unsigned long long)n.restarts, (unsigned long long)n.carried,
            (unsigned long long)n.clears, (unsigned long long)n.rejects, (unsigned long long)n.staleEpoch, (unsigned long long)n.minted,
            (unsigned long long)n.refreshes, (unsigned long long)n.restores, (unsigned long long)n.retired, (unsigned long long)n.failures,
            (unsigned long long)n.threadMismatch);
        std::fflush(stdout);
        evalUsSum = evalUsMax = writesWindow = framesWindow = 0;
    }
}

// TP flush: world copies (and world orphans) retire with the material cache. HUD copies stay with their HUD array.
static void retireWorld() {
    std::vector<uint64_t> handles;
    {
        std::lock_guard<std::mutex> lk(mu);
        for (auto it = copies.begin(); it != copies.end();) {
            if (it->second.hud) { ++it; continue; }
            if (it->second.handle) handles.push_back(it->second.handle);
            it = copies.erase(it);
        }
        std::vector<Copy> keep;
        for (auto& o : orphans) { if (o.hud) keep.push_back(o); else if (o.handle) handles.push_back(o.handle); }
        orphans.swap(keep);
        handles.insert(handles.end(), pendingRetire.begin(), pendingRetire.end()); pendingRetire.clear();
    }
    retire(handles);
}

static void forgetAll() {
    std::lock_guard<std::mutex> lk(mu);
    table.clear(); copies.clear(); orphans.clear(); pendingRetire.clear();
    for (auto& w : lidBits) w.store(0, std::memory_order_relaxed);
    tableEpoch = 0; frames = 0;
    std::lock_guard<std::mutex> il(intakeMu); intake.clear();
}

} // namespace texanim_rt

extern "C" {
// Intake, any thread. block = the 16 TextureAnim wire bytes. 0 queued, -1 malformed.
RENDERER_API int32_t renderer_texanim_set(uint32_t lid, const uint8_t* uuid, const uint8_t* block, uint64_t epoch) {
    if (!texanim_rt::enabled()) return 0;   // opt-out: nothing queued, nothing drawn animated
    if (!uuid || !block || !lid) return -1;
    texanim::Block b; if (!texanim::decode(block, 16, b)) return -1;
    texanim_rt::Op op; op.kind = 0; op.lid = lid; std::memcpy(op.uuid, uuid, 16); std::memcpy(op.bytes, block, 16);
    op.epoch = epoch; op.ns = texanim_rt::nowNs();
    std::lock_guard<std::mutex> lk(texanim_rt::intakeMu); texanim_rt::intake.push_back(op); return 0;
}
RENDERER_API void renderer_texanim_clear(uint32_t lid, uint64_t epoch) {
    if (!texanim_rt::enabled()) return;
    texanim_rt::Op op; op.kind = 1; op.lid = lid; op.epoch = epoch; op.ns = texanim_rt::nowNs();
    std::lock_guard<std::mutex> lk(texanim_rt::intakeMu); texanim_rt::intake.push_back(op);
}
// Once per frame on hs-render, before the draw build. 1 when the drawn face set may have changed (fire 0x4000).
RENDERER_API int32_t renderer_texanim_frame(void) {
    if (!texanim_rt::enabled()) return 0;
    if (texanim_rt::renderThread == std::thread::id()) texanim_rt::renderThread = std::this_thread::get_id();
    std::vector<texanim_rt::Op> ops;
    { std::lock_guard<std::mutex> lk(texanim_rt::intakeMu); ops.swap(texanim_rt::intake); }
    if (ops.empty()) return 0;
    bool changed;
    { std::lock_guard<std::mutex> lk(texanim_rt::mu); changed = texanim_rt::applyIntakeLocked(ops); }
    if (changed) TEXANIM_ON_TABLE_CHANGED();
    return changed ? 1 : 0;
}
// HUD fingerprint term: changes whenever this lid's source changes (0 = none).
RENDERER_API uint64_t renderer_texanim_serial(uint32_t lid) {
    if (!texanim_rt::enabled() || !texanim_rt::prefilter(lid)) return 0;
    std::lock_guard<std::mutex> lk(texanim_rt::mu);
    auto s = texanim_rt::table.find(lid);
    return s == texanim_rt::table.end() ? 0 : s->second.serial;
}
RENDERER_API uint64_t renderer_texanim_hud_material(uint32_t lid, const uint8_t* uuid, uint32_t face, uint64_t base) {
    return uuid ? texanim_rt::lookup(lid, uuid, face, base, true) : base;
}
// phase 0 opens a HUD rebuild; phase 1 closes it and retires HUD copies the rebuilt array no longer names.
RENDERER_API void renderer_texanim_hud_build(int32_t phase) {
    std::vector<uint64_t> handles;
    {
        std::lock_guard<std::mutex> lk(texanim_rt::mu);
        if (phase == 0) { ++texanim_rt::hudBuildSerial; return; }
        for (auto it = texanim_rt::copies.begin(); it != texanim_rt::copies.end();) {
            if (it->second.hud && it->second.hudBuild != texanim_rt::hudBuildSerial) {
                if (it->second.handle) handles.push_back(it->second.handle);
                it = texanim_rt::copies.erase(it);
            } else ++it;
        }
        std::vector<texanim_rt::Copy> keep;
        for (auto& o : texanim_rt::orphans) { if (o.hud) { if (o.handle) handles.push_back(o.handle); } else keep.push_back(o); }
        texanim_rt::orphans.swap(keep);
    }
    texanim_rt::retire(handles);
}
void texture_animation_forget_after_cleanup(void) { texanim_rt::forgetAll(); }
}

static const bool g_texanimHookRegistered = (g_materialFrameHook = &texanim_rt::evaluateFrame, true);
