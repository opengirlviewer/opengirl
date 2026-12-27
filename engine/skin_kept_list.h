/* skin_kept_list.h  [SKKEPT] item 167 (lane-HPENG, 2026-12-22)
 *
 * WHAT. The skinned body build used to copy every record of every unchanged avatar out of the per-avatar store
 * (g_skRetainRecs), sort the whole output and sign every record, on every build: 7.1-7.2 ms per build on the Ryzen 1700
 * (measured, 4 legs, ~7,300 records of 1,432 bytes), while about one avatar per build really changed. This header keeps
 * the OUTPUT as a sorted INDEX over the store instead: one small entry per record, in today's canonical order, plus per
 * avatar what the build needs to know about its records (six digests, mesh keys, counts). A finished build touches only
 * the avatars that were rebuilt, entered or left.
 *
 * WHAT IT IS NOT. It holds no record bytes. The store stays the only owner; readers get a record through at(). The store's
 * `mm` is stale for unchanged avatars: every reader that keeps a record re-stamps mm and paletteId, as the splice always did.
 *
 * THREADS. update() runs at the end of a body build (PIN_SEQ(bodyBuildWindow), after the frame-part gate). rebind(), at() and
 * the entries are read on the render thread between engine_skin_input_begin's barrier and the next kick (PIN_RENDER). No body
 * build runs in that window, so nothing here is locked and nothing is shared at the same time.
 *
 * RULES THE CALLER KEEPS.
 *  1. Any build that may have changed the store without update() (inline build, abandoned build, teleport clear, G2 off)
 *     calls invalidate(). The next update() then builds everything from the store again.
 *  2. The list may be used only when usable() says so: ascending keys without a tie, no key that collides with the eye/lash
 *     prefix, not empty. Otherwise that build takes the old full path. Served records that carry an occlusion-mismatch mark are
 *     counted (icServed): the caller must report their objectLIDs, as the old append did.
 *
 * No viewer types here, so the CPU selftest (engine/tests/skin_kept_list_selftest.cpp) runs this exact code. */
#pragma once
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <unordered_map>
#include <vector>
#include "l1_skin_patch.h"   /* l1sk::VEnt: an entry of this list IS the entry L1's plan reads */

namespace skkl {

enum { D_FULL = 0, D_GEO, D_MAT, D_VIS, D_META, D_BODY, D_N };

/* One avatar's share of what the build needs from its records. The caller's Traits::fold adds one record to it. */
struct Digest {
    uint64_t d[D_N] = {};      /* the six P0 signatures, each the XOR of (record hash | 1) */
    uint32_t bodyN = 0;        /* records with removeRange != 0: the body signature exists only when this is > 0 */
    uint32_t filtDrop = 0;     /* [SKGUARD-FILT] system-range records dropped by the old filter */
    uint32_t filtEl = 0;       /* [SKGUARD-FILT] attachment records the old filter let through */
    uint32_t icN = 0;          /* records that carry the occlusion-mismatch mark */
};

/* The nearby snapshot the canonical key looks into. A record's high key half is the snapshot index of the object whose
 * localId equals the record's LOW 24 localId bits (meshIdBase >> 8), or 0xFFFFFFFF. So only snapshot objects with a localId
 * below 2^24 can ever matter: lo..hi is their range, lo > hi = none. */
struct Snap {
    const std::unordered_map<uint32_t, uint32_t>* idx = nullptr;
    uint32_t count = 0;
    uint32_t lo = 1, hi = 0;
    uint64_t gen = 0;          /* changes when idx is written again */
};

struct LidMemo { uint32_t lid = 0xFFFFFFFFu, ix = 0xFFFFFFFFu; };   /* records of one object are neighbours: one lookup each */

inline uint64_t canonicalKey(const Snap& sn, uint32_t meshIdBase, LidMemo& m) {
    const uint32_t lid = meshIdBase >> 8;
    if (!sn.idx || lid < sn.lo || lid > sn.hi) return (0xFFFFFFFFull << 32) | meshIdBase;
    if (lid != m.lid) {
        auto it = sn.idx->find(lid);
        m.lid = lid;
        m.ix = (it != sn.idx->end() && it->second < sn.count) ? it->second : 0xFFFFFFFFu;
    }
    return ((uint64_t)m.ix << 32) | meshIdBase;
}

/* A set with a use count per key and a flat vector of its members (order free). */
template <class K, class H>
struct CountedSet {
    struct C { uint32_t n, pos; };
    std::unordered_map<K, C, H> m;
    std::vector<K> v;
    void clear() { m.clear(); v.clear(); }
    void add(const std::vector<K>& ks) {
        for (const K& k : ks) {
            auto r = m.emplace(k, C{0u, (uint32_t)v.size()});
            if (r.second) v.push_back(k);
            ++r.first->second.n;
        }
    }
    void drop(const std::vector<K>& ks) {
        for (const K& k : ks) {
            auto it = m.find(k);
            if (it == m.end() || --it->second.n != 0) continue;
            const uint32_t pos = it->second.pos;
            m.erase(it);
            if (pos + 1u < v.size()) { v[pos] = v.back(); m.find(v[pos])->second.pos = pos; }
            v.pop_back();
        }
    }
};

/* Why the list had to be built from the store again. */
enum Why : uint32_t { W_FIRST = 0, W_INLINE, W_ABANDON, W_TPCLEAR, W_G2OFF, W_ORACLE, W_PLANT, W_OTHER, W_N };

/* Test only: one deliberate break in the next update (0 = none). It is used on the first avatar it applies to, and only where
 * it makes a visible difference; `av` then names it. The update after it builds the list from the store again. */
enum PlantKind : int { P_NONE = 0, P_STALE_AVATAR, P_KEEP_LEFT, P_MISS_ENTERED, P_STALE_DIGEST, P_STALE_MESHKEYS, P_KEEP_OLD_KEY, P_KINDS };
struct Plant { int want = P_NONE; int done = P_NONE; uint32_t av = 0; };

struct Stats {
    uint64_t updates = 0, full = 0, unchanged = 0;
    uint64_t rebuilt = 0, entered = 0, left = 0, freed = 0, unknownClean = 0;
    uint64_t refills = 0, candidates = 0, moved = 0, freshRecs = 0;
    uint64_t why[W_N] = {};
};

/* Traits: StoreRec, MeshKey, MeshHash; av(r), meshIdBase(r), vb(r), ib(r), meshKey(r), fold(r, Digest&). */
template <class Traits>
struct List {
    using StoreRec = typename Traits::StoreRec;
    using MeshKey  = typename Traits::MeshKey;
    using MeshHash = typename Traits::MeshHash;
    using Recs     = std::vector<StoreRec>;

    struct Slot {
        uint32_t av = 0, n = 0;
        bool used = false;     /* the avatar has records in the store */
        bool served = false;   /* its records are in the list */
        bool drop = false;     /* only inside update(): its old entries go */
        uint64_t seen = 0, gen = 0;
        Digest dig;
        std::vector<MeshKey> mk;      /* its mesh keys, each once */
        const Recs* recs = nullptr;   /* bound by update() and rebind(), never carried past a build */
    };
    struct Loc { uint32_t slot, idx; };
    struct Fresh { l1sk::VEnt e; Loc at; };
    static constexpr uint32_t kMovedAway = 0xFFFFFFFFu;

    std::vector<l1sk::VEnt> ent;      /* the output, in canonical order */
    std::vector<Loc>        loc;      /* parallel to ent: where the record is */
    std::vector<Slot>       slots;
    CountedSet<MeshKey, MeshHash> servedKeys;   /* mesh keys of the avatars in the list */
    CountedSet<MeshKey, MeshHash> storeKeys;    /* mesh keys of every avatar in the store */
    uint64_t ver = 0;                 /* changes whenever ent changes */
    Stats    st;
    Plant    plant;

    bool   valid() const { return valid_; }
    /* the list equals the store and may stand in for the old output */
    bool   usable() const { return valid_ && seqOk_ && !ent.empty(); }
    bool   seqOk() const { return seqOk_; }
    uint32_t icServed() const { return icServed_; }
    size_t size() const { return ent.size(); }

    void invalidate(uint32_t why) { if (valid_) { valid_ = false; why_ = why; } }

    /* The record behind entry k, or nullptr when the store no longer has it where the entry says (never expected). */
    const StoreRec* at(size_t k) const {
        const Loc& l = loc[k];
        const Slot& s = slots[l.slot];
        if (!s.recs || l.idx >= s.recs->size()) return nullptr;
        const StoreRec& r = (*s.recs)[l.idx];
        return (Traits::av(r) == s.av && Traits::meshIdBase(r) == (uint32_t)ent[k].key) ? &r : nullptr;
    }

    /* Render thread, once per hand-over: bind the served avatars to the store again, so that at() can never follow a pointer
     * the build left behind. Returns how many avatars are not as the build left them (never expected). */
    template <class Store>
    size_t rebind(const Store& store) {
        size_t bad = 0;
        for (Slot& s : slots) {
            if (!s.used || !s.served) continue;
            auto it = store.find(s.av);
            s.recs = it == store.end() ? nullptr : &it->second;
            if (!s.recs || s.recs->size() != s.n) ++bad;
        }
        return bad;
    }

    template <class F> void forServed(F f) const { for (const Slot& s : slots) if (s.used && s.served) f(s); }

    /* Bring the list to the state of the store after a finished build.
     * build    a number no earlier update() used (the same one again only after invalidate())
     * avs      avatar -> non-zero when this build rebuilt it: every avatar with candidates in this build
     * store    avatar -> its records, final for this build
     * present  avatar has a skin state (the prune takes the others out of the store right after)
     * genOf    the avatar's retention generation, already raised for the avatars of this build
     * touchAll test only: this build's touch set is the whole store, so a stale served count would not show */
    template <class AvDirty, class Store, class PresentF, class GenF>
    void update(uint64_t build, const AvDirty& avs, const Store& store, const Snap& sn, PresentF present, GenF genOf,
                bool touchAll = false) {
        const bool full = !valid_ || plant.done != P_NONE;
        if (full) { ++st.full; ++st.why[valid_ ? (uint32_t)W_PLANT : why_]; reset(); }
        ++st.updates;
        plant.done = P_NONE; plant.av = 0;
        if (full) plant.want = P_NONE;
        LidMemo memo;
        bool drops = false;
        fresh_.clear(); freed_.clear();

        for (const auto& kv : avs) {
            const uint32_t av = kv.first;
            const bool dirty = kv.second != 0;
            auto vit = store.find(av);
            if (vit == store.end() || vit->second.empty() || !present(av)) continue;   /* the sweep below takes it out */
            const Recs& v = vit->second;
            auto sit = slotOf_.find(av);
            const bool isNew = sit == slotOf_.end();
            if (plant.want == P_MISS_ENTERED && (isNew || !slots[sit->second].served)) {
                planted(av); if (!isNew) { slots[sit->second].seen = build; slots[sit->second].recs = &v; } continue;
            }
            const uint32_t si = isNew ? newSlot(av) : sit->second;
            Slot& s = slots[si];
            s.seen = build; s.recs = &v;
            const bool enter = !s.served;
            const bool read = dirty || isNew || v.size() != s.n;
            if (read) {
                Digest nd; foldAll(v, nd);
                const bool sigMoved = !isNew && memcmp(nd.d, s.dig.d, sizeof nd.d) != 0;
                if (plant.want == P_STALE_AVATAR && !enter && sigMoved) { planted(av); continue; }
                if (!dirty && !full) ++st.unknownClean;
                if (!isNew) storeKeys.drop(s.mk);
                if (!enter) { servedKeys.drop(s.mk); icServed_ -= s.dig.icN; s.drop = true; drops = true; ++st.rebuilt; }
                const Digest old = s.dig;
                s.dig = nd; s.n = (uint32_t)v.size(); s.gen = genOf(av);
                keysOf(v, s.mk);
                if (plant.want == P_STALE_DIGEST && !enter && sigMoved) { planted(av); memcpy(s.dig.d, old.d, sizeof old.d); }
                storeKeys.add(s.mk);
            }
            if (read || enter) {
                if (enter && plant.want == P_STALE_MESHKEYS && !touchAll && soleUser(s.mk)) planted(av);
                else servedKeys.add(s.mk);
                icServed_ += s.dig.icN;
                for (uint32_t i = 0; i < s.n; ++i) {
                    const StoreRec& r = v[i];
                    fresh_.push_back(Fresh{ l1sk::VEnt{ canonicalKey(sn, Traits::meshIdBase(r), memo), s.gen, Traits::vb(r),
                                                        Traits::ib(r), av, 0u }, Loc{ si, i } });
                }
            }
            if (enter) { s.served = true; ++st.entered; }
        }

        for (uint32_t si = 0; si < (uint32_t)slots.size(); ++si) {   /* everyone this build did not see */
            Slot& s = slots[si];
            if (!s.used || s.seen == build) continue;
            auto vit = store.find(s.av);
            const bool gone = vit == store.end() || vit->second.empty() || !present(s.av);
            s.recs = gone ? nullptr : &vit->second;
            if (s.served && plant.want == P_KEEP_LEFT && !gone) { planted(s.av); continue; }
            if (s.served) {
                s.served = false; s.drop = true; drops = true; ++st.left;
                servedKeys.drop(s.mk); icServed_ -= s.dig.icN;
            }
            if (gone) { storeKeys.drop(s.mk); freed_.push_back(si); ++st.freed; }
            else if (vit->second.size() != s.n) {   /* never expected: only a build that saw the avatar writes its records */
                ++st.unknownClean;
                storeKeys.drop(s.mk);
                readSlot(s, vit->second, genOf(s.av));
                storeKeys.add(s.mk);
            }
        }
        if (plant.done == P_STALE_MESHKEYS) {   /* another avatar of this build may have brought the same keys: then nothing would show */
            Slot& s = slots[slotOf_.find(plant.av)->second];
            if (!soleUser(s.mk)) { servedKeys.add(s.mk); plant.want = plant.done; plant.done = P_NONE; plant.av = 0; }
        }
        if (full)   /* avatars that wait in the store without being served: the touch set needs their mesh keys */
            for (const auto& kv : store)
                if (!kv.second.empty() && present(kv.first) && !slotOf_.count(kv.first)) {
                    Slot& s = slots[newSlot(kv.first)];
                    s.seen = build; s.recs = &kv.second;
                    readSlot(s, kv.second, genOf(kv.first));
                    storeKeys.add(s.mk);
                }

        /* The snapshot index was written again: look up every kept entry a small localId can reach under the old or the new
         * range. Only an entry whose key really changed moves. */
        if (!full && sn.gen != prevGen_) {
            ++st.refills;
            for (size_t i = 0; i < ent.size(); ++i) {
                const uint32_t mib = (uint32_t)ent[i].key, lid = mib >> 8;
                if (!((lid >= prevLo_ && lid <= prevHi_) || (lid >= sn.lo && lid <= sn.hi))) continue;
                if (slots[loc[i].slot].drop) continue;
                ++st.candidates;
                const uint64_t k = canonicalKey(sn, mib, memo);
                if (k == ent[i].key) continue;
                if (plant.want == P_KEEP_OLD_KEY) { planted(ent[i].av); continue; }
                Fresh f{ ent[i], loc[i] };
                f.e.key = k;
                fresh_.push_back(f);
                loc[i].slot = kMovedAway;
                ++st.moved;
            }
        }
        prevLo_ = sn.lo; prevHi_ = sn.hi; prevGen_ = sn.gen;

        if (drops || !fresh_.empty()) merge(); else if (!full) ++st.unchanged;
        if (full && fresh_.empty()) { seqOk_ = true; ++ver; }
        if (drops) for (Slot& s : slots) s.drop = false;
        for (uint32_t si : freed_) { slotOf_.erase(slots[si].av); slots[si] = Slot(); freeSlots_.push_back(si); }
        st.freshRecs += fresh_.size();
        valid_ = true;
    }

private:
    bool     valid_ = false, seqOk_ = false;
    uint32_t why_ = W_FIRST, icServed_ = 0;
    uint32_t prevLo_ = 1, prevHi_ = 0;
    uint64_t prevGen_ = 0;
    std::unordered_map<uint32_t, uint32_t> slotOf_;
    std::vector<uint32_t> freeSlots_, freed_;
    std::vector<Fresh> fresh_;
    std::vector<l1sk::VEnt> tmpE_;
    std::vector<Loc> tmpL_;

    void reset() {
        ent.clear(); loc.clear(); slots.clear(); slotOf_.clear(); freeSlots_.clear();
        servedKeys.clear(); storeKeys.clear(); icServed_ = 0; seqOk_ = false; ++ver;
    }
    void planted(uint32_t av) { plant.done = plant.want; plant.want = P_NONE; plant.av = av; }
    uint32_t newSlot(uint32_t av) {
        uint32_t si;
        if (!freeSlots_.empty()) { si = freeSlots_.back(); freeSlots_.pop_back(); }
        else { si = (uint32_t)slots.size(); slots.emplace_back(); }
        slots[si] = Slot(); slots[si].av = av; slots[si].used = true;
        slotOf_[av] = si;
        return si;
    }
    static void foldAll(const Recs& v, Digest& d) { for (const StoreRec& r : v) Traits::fold(r, d); }
    static void keysOf(const Recs& v, std::vector<MeshKey>& out) {   /* each key once, first-seen order */
        out.clear();
        std::unordered_map<MeshKey, char, MeshHash> seen;
        for (const StoreRec& r : v) if (seen.emplace(Traits::meshKey(r), 1).second) out.push_back(Traits::meshKey(r));
    }
    void readSlot(Slot& s, const Recs& v, uint64_t gen) {
        s.dig = Digest(); foldAll(v, s.dig); s.n = (uint32_t)v.size(); s.gen = gen; keysOf(v, s.mk);
    }
    bool soleUser(const std::vector<MeshKey>& mk) const { for (const MeshKey& k : mk) if (!servedKeys.m.count(k)) return true; return false; }

    void merge() {
        std::sort(fresh_.begin(), fresh_.end(), [](const Fresh& a, const Fresh& b) { return a.e.key < b.e.key; });
        tmpE_.clear(); tmpL_.clear();
        tmpE_.reserve(ent.size() + fresh_.size()); tmpL_.reserve(ent.size() + fresh_.size());
        bool ok = true;
        auto push = [&](const l1sk::VEnt& e, const Loc& l) {
            if (!tmpE_.empty() && !(tmpE_.back().key < e.key)) ok = false;      /* a tie: the old sort broke it by input order */
            if (l1sk::bodyKeyCollidesWithPrefix(e)) ok = false;
            tmpE_.push_back(e); tmpL_.push_back(l);
        };
        size_t j = 0;
        for (size_t i = 0; i < ent.size(); ++i) {
            if (loc[i].slot == kMovedAway || slots[loc[i].slot].drop) continue;
            while (j < fresh_.size() && fresh_[j].e.key < ent[i].key) { push(fresh_[j].e, fresh_[j].at); ++j; }
            push(ent[i], loc[i]);
        }
        for (; j < fresh_.size(); ++j) push(fresh_[j].e, fresh_[j].at);
        ent.swap(tmpE_); loc.swap(tmpL_);
        seqOk_ = ok;
        ++ver;
    }
};

} /* namespace skkl */
