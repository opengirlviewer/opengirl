/* frame_core_stamp.cpp -- STAMP (CPU arc lane B, rung 2). See frame_core_stamp.h for the contract.
 *
 * One open-addressing table UUID -> {epoch, flush generation}; every derived set is a sorted vector of 16-byte
 * keys held as two big-endian uint64 (so (hi, lo) order == memcmp order == Data.Set LLUUID order). Buffers belong
 * to the module and only grow (g.grows counts it). No engine headers: the same file is compiled standalone into
 * the QuickCheck selftest (FCST_STANDALONE).
 */
#include "frame_core_stamp.h"

#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <algorithm>

#if !defined(FCST_STANDALONE)
/* renderer_c_api.cpp (same DLL): stamps last_used_frame for the registered meshes among the n uuids. */
extern "C" void mesh_touch_batch(const uint8_t* uuids, uint32_t n, uint64_t frame);
#  if defined(_WIN32)
#    ifndef WIN32_LEAN_AND_MEAN
#      define WIN32_LEAN_AND_MEAN
#    endif
#    ifndef NOMINMAX
#      define NOMINMAX
#    endif
#    include <windows.h>
#    define FCST_TIMED 1
#  endif
#endif

namespace {

struct Key {
    uint64_t hi, lo;
};
inline bool keyLess(const Key& a, const Key& b) { return a.hi < b.hi || (a.hi == b.hi && a.lo < b.lo); }
inline bool keyEq(const Key& a, const Key& b) { return a.hi == b.hi && a.lo == b.lo; }

inline uint64_t loadBE(const uint8_t* p) {
    uint64_t v = 0;
    for (int i = 0; i < 8; ++i) v = (v << 8) | (uint64_t)p[i];
    return v;
}
inline void storeBE(uint8_t* p, uint64_t v) {
    for (int i = 7; i >= 0; --i) { p[i] = (uint8_t)(v & 0xffu); v >>= 8; }
}
inline Key keyOf(const uint8_t* p) { return Key{loadBE(p), loadBE(p + 8)}; }
inline void putKey(uint8_t* p, const Key& k) { storeBE(p, k.hi); storeBE(p + 8, k.lo); }

struct Slot {
    uint64_t hi, lo;
    uint32_t epoch;   // last window vis-stamped in; 0 = never
    uint32_t tgen;    // flush generation it was made pending in; == g.G means pending now
    uint32_t occ;
    uint32_t pad;
};

template <class T> struct Vec {
    T* p;
    uint32_t n;
    uint32_t cap;
};

struct State {
    Slot* tab;
    uint32_t cap, occ;
    uint32_t P, G, K;
    Vec<Key> pending, kept, vis, scratch;
    Vec<uint8_t> visFlat, candFlat, outFlat, warmFlag, warmFlat;
    bool visValid;
    uint32_t visP;
    uint32_t negctl;
    uint64_t stampCalls, uuidsIn, fam[5], newVis, newPending, advances, flushes, flushedN, mats, rehashes;
    uint64_t keptSets, keptUnique, grows, ns, lastMat, refusals;
};

State g = {};

template <class T> bool reserve(Vec<T>& v, uint32_t need) {
    if (need <= v.cap) return true;
    uint32_t c = v.cap ? v.cap : 1024u;
    while (c < need) {
        if (c > 0x3fffffffu) return false;
        c *= 2u;
    }
    void* q = realloc(v.p, (size_t)c * sizeof(T));
    if (!q) return false;
    v.p = (T*)q;
    v.cap = c;
    ++g.grows;
    return true;
}
template <class T> void freeVec(Vec<T>& v) {
    free(v.p);
    v.p = nullptr;
    v.n = v.cap = 0;
}

inline uint32_t slotOf(const Key& k, uint32_t mask) {
    uint64_t h = k.hi ^ (k.lo * 0x9e3779b97f4a7c15ull);
    h ^= h >> 33; h *= 0xff51afd7ed558ccdull;
    h ^= h >> 33; h *= 0xc4ceb9fe1a85ec53ull;
    h ^= h >> 33;
    return (uint32_t)h & mask;
}

inline bool visLive(uint32_t epoch) {
    return epoch != 0 && (uint64_t)epoch + (uint64_t)g.K >= (uint64_t)g.P;
}
inline bool slotAlive(const Slot& s) {
    return s.occ && (visLive(s.epoch) || s.tgen == g.G);
}

bool ensureInit() {
    if (g.tab) return true;
    if (g.K == 0) g.K = 16;
    if (g.P == 0) g.P = 1;
    if (g.G == 0) g.G = 1;
    g.cap = 4096u;
    g.tab = (Slot*)calloc(g.cap, sizeof(Slot));
    if (!g.tab) { g.cap = 0; return false; }
    g.occ = 0;
    return true;
}

// Rebuild into a table that holds the live entries at <= 1/3 load. Dead entries (vis window passed and not
// pending) are dropped: nothing can revive them except a new stamp, which re-inserts. Capacity never shrinks.
bool rehash() {
    uint32_t alive = 0;
    for (uint32_t i = 0; i < g.cap; ++i) if (slotAlive(g.tab[i])) ++alive;
    uint32_t nc = g.cap;
    while ((uint64_t)nc < ((uint64_t)alive + 1u) * 3u) {
        if (nc > 0x3fffffffu) return false;
        nc *= 2u;
    }
    Slot* nt = (Slot*)calloc(nc, sizeof(Slot));
    if (!nt) return false;
    const uint32_t mask = nc - 1u;
    for (uint32_t i = 0; i < g.cap; ++i) {
        const Slot& s = g.tab[i];
        if (!slotAlive(s)) continue;
        uint32_t j = slotOf(Key{s.hi, s.lo}, mask);
        while (nt[j].occ) j = (j + 1u) & mask;
        nt[j] = s;
    }
    free(g.tab);
    if (nc != g.cap) ++g.grows;
    g.tab = nt;
    g.cap = nc;
    g.occ = alive;
    ++g.rehashes;
    return true;
}

Slot* upsert(const Key& k) {
    if (!ensureInit()) return nullptr;
    if (((uint64_t)g.occ + 1u) * 2u > (uint64_t)g.cap && !rehash()) return nullptr;
    const uint32_t mask = g.cap - 1u;
    uint32_t i = slotOf(k, mask);
    for (;;) {
        Slot& s = g.tab[i];
        if (!s.occ) {
            s.hi = k.hi; s.lo = k.lo; s.epoch = 0; s.tgen = 0; s.occ = 1;
            ++g.occ;
            return &s;
        }
        if (s.hi == k.hi && s.lo == k.lo) return &s;
        i = (i + 1u) & mask;
    }
}

// Returns the number of new vis epochs + new pending entries for this key (0..2).
inline uint32_t stampKey(const Key& k, uint32_t flags) {
    Slot* s = upsert(k);
    if (!s) { ++g.refusals; return 0; }
    uint32_t nw = 0;
    if ((flags & FCST_VIS) && s->epoch != g.P) {
        s->epoch = g.P;
        g.visValid = false;
        ++g.newVis;
        ++nw;
    }
    if ((flags & FCST_TOUCH) && s->tgen != g.G) {
        s->tgen = g.G;
        if (reserve(g.pending, g.pending.n + 1u)) g.pending.p[g.pending.n++] = k;
        else ++g.refusals;
        ++g.newPending;
        ++nw;
    }
    return nw;
}

void noteFamily(uint32_t flags, uint32_t n) {
    const uint32_t f = (flags >> FCST_FAM_SHIFT) & 0xfu;
    if (f >= 1u && f <= 4u) g.fam[f] += n;
    g.uuidsIn += n;
    ++g.stampCalls;
}

void sortKeys(Key* p, uint32_t n) { std::sort(p, p + n, keyLess); }

bool flatten(Vec<uint8_t>& out, const Key* p, uint32_t n) {
    if (!reserve(out, n * 16u + 16u)) return false;
    for (uint32_t i = 0; i < n; ++i) putKey(out.p + (size_t)i * 16u, p[i]);
    out.n = n * 16u;
    return true;
}

// Materialise visSet(P) into g.vis (sorted) and g.visFlat (the OUTPUT, after NEGCTL bit0).
bool materialize() {
    if (!ensureInit()) return false;
    if (g.visValid && g.visP == g.P) return true;
    g.vis.n = 0;
    if (!reserve(g.vis, g.occ + 1u)) { ++g.refusals; return false; }
    for (uint32_t i = 0; i < g.cap; ++i) {
        const Slot& s = g.tab[i];
        if (s.occ && visLive(s.epoch)) g.vis.p[g.vis.n++] = Key{s.hi, s.lo};
    }
    sortKeys(g.vis.p, g.vis.n);
    const uint32_t skip = ((g.negctl & FCST_NEG_VIS) && g.vis.n) ? 1u : 0u;
    if (!flatten(g.visFlat, g.vis.p + skip, g.vis.n - skip)) { ++g.refusals; return false; }
    g.visValid = true;
    g.visP = g.P;
    ++g.mats;
    g.lastMat = g.vis.n - skip;
    return true;
}

uint32_t copyOut(uint8_t* out, uint32_t cap, const uint8_t* src, uint32_t n) {
    const uint32_t m = n < cap ? n : cap;
    if (out && m) memcpy(out, src, (size_t)m * 16u);
    return n;
}

#ifdef FCST_TIMED
struct Timer {
    LARGE_INTEGER t0;
    Timer() { QueryPerformanceCounter(&t0); }
    ~Timer() {
        LARGE_INTEGER t1, f;
        QueryPerformanceCounter(&t1);
        QueryPerformanceFrequency(&f);
        if (f.QuadPart > 0) g.ns += (uint64_t)((t1.QuadPart - t0.QuadPart) * 1000000000.0 / (double)f.QuadPart);
    }
};
#  define FCST_TIME Timer fcstTimer_
#else
#  define FCST_TIME (void)0
#endif

} // namespace

extern "C" {

FCST_API void fcst_config(uint32_t k) {
    if (k == 0) k = 1;
    if (k != g.K) { g.K = k; g.visValid = false; }
}

FCST_API uint32_t fcst_stamp(const uint8_t* u, uint32_t n, uint32_t flags) {
    FCST_TIME;
    noteFamily(flags, n);
    if (!u || n == 0) return 0;
    uint32_t nw = 0;
    for (uint32_t i = 0; i < n; ++i) nw += stampKey(keyOf(u + (size_t)i * 16u), flags);
    return nw;
}

FCST_API void fcst_vis_advance(void) {
    ensureInit();
    ++g.P;
    g.visValid = false;
    ++g.advances;
}

FCST_API uint32_t fcst_vis_size(void) {
    FCST_TIME;
    if (!materialize()) return 0;
    return g.visFlat.n / 16u;
}

FCST_API uint32_t fcst_vis_members(uint8_t* out, uint32_t cap) {
    FCST_TIME;
    if (!materialize()) return 0;
    return copyOut(out, cap, g.visFlat.p, g.visFlat.n / 16u);
}

FCST_API uint32_t fcst_vis_flat(const uint8_t** out) {
    FCST_TIME;
    if (!materialize()) { if (out) *out = nullptr; return 0; }
    if (out) *out = g.visFlat.p;
    return g.visFlat.n / 16u;
}

FCST_API uint32_t fcst_window_members(uint8_t* out, uint32_t cap) {
    if (!ensureInit()) return 0;
    g.scratch.n = 0;
    if (!reserve(g.scratch, g.occ + 1u)) return 0;
    for (uint32_t i = 0; i < g.cap; ++i) {
        const Slot& s = g.tab[i];
        if (s.occ && s.epoch == g.P) g.scratch.p[g.scratch.n++] = Key{s.hi, s.lo};
    }
    sortKeys(g.scratch.p, g.scratch.n);
    if (!flatten(g.outFlat, g.scratch.p, g.scratch.n)) return 0;
    return copyOut(out, cap, g.outFlat.p, g.scratch.n);
}

FCST_API uint32_t fcst_pending_members(uint8_t* out, uint32_t cap) {
    g.scratch.n = 0;
    if (!reserve(g.scratch, g.pending.n + 1u)) return 0;
    if (g.pending.n) memcpy(g.scratch.p, g.pending.p, (size_t)g.pending.n * sizeof(Key));
    g.scratch.n = g.pending.n;
    sortKeys(g.scratch.p, g.scratch.n);
    if (!flatten(g.outFlat, g.scratch.p, g.scratch.n)) return 0;
    return copyOut(out, cap, g.outFlat.p, g.scratch.n);
}

FCST_API uint32_t fcst_touch_flush(uint64_t frameNum) {
    FCST_TIME;
    ensureInit();
    const uint32_t n = g.pending.n;
    if (n) {
        if (flatten(g.outFlat, g.pending.p, n)) {
#if !defined(FCST_STANDALONE)
            mesh_touch_batch(g.outFlat.p, n, frameNum);
#else
            (void)frameNum;
#endif
        } else {
            ++g.refusals;
        }
    }
    ++g.G;
    g.pending.n = 0;
    ++g.flushes;
    g.flushedN += n;
    return n;
}

FCST_API uint32_t fcst_kept_set(const uint8_t* u, uint32_t n) {
    FCST_TIME;
    g.kept.n = 0;
    if (!u || n == 0) { ++g.keptSets; return 0; }
    if (!reserve(g.kept, n + 1u)) { ++g.refusals; return 0; }
    for (uint32_t i = 0; i < n; ++i) g.kept.p[i] = keyOf(u + (size_t)i * 16u);
    sortKeys(g.kept.p, n);
    uint32_t m = 0;
    for (uint32_t i = 0; i < n; ++i)
        if (m == 0 || !keyEq(g.kept.p[m - 1], g.kept.p[i])) g.kept.p[m++] = g.kept.p[i];
    g.kept.n = m;
    ++g.keptSets;
    g.keptUnique += m;
    return m;
}

FCST_API uint32_t fcst_kept_size(void) { return g.kept.n; }

FCST_API uint32_t fcst_kept_stamp(uint32_t flags) {
    FCST_TIME;
    noteFamily(flags, g.kept.n);
    uint32_t nw = 0;
    for (uint32_t i = 0; i < g.kept.n; ++i) nw += stampKey(g.kept.p[i], flags);
    return nw;
}

FCST_API uint32_t fcst_kept_cand(const uint8_t* fp, uint32_t fpN, uint32_t skipLane, const uint8_t** outCand) {
    FCST_TIME;
    if (outCand) *outCand = nullptr;
    // fp as keys (sorted; sorted defensively if a caller ever hands an unsorted buffer)
    g.scratch.n = 0;
    if (!reserve(g.scratch, fpN + 1u)) { ++g.refusals; return 0; }
    bool sorted = true;
    for (uint32_t i = 0; i < fpN; ++i) {
        g.scratch.p[i] = keyOf(fp + (size_t)i * 16u);
        if (i && !keyLess(g.scratch.p[i - 1], g.scratch.p[i])) sorted = false;
    }
    g.scratch.n = fpN;
    if (!sorted) {
        sortKeys(g.scratch.p, fpN);
        uint32_t m = 0;
        for (uint32_t i = 0; i < fpN; ++i)
            if (m == 0 || !keyEq(g.scratch.p[m - 1], g.scratch.p[i])) g.scratch.p[m++] = g.scratch.p[i];
        g.scratch.n = m;
    }
    const Key* a = g.kept.p;
    const uint32_t na = g.kept.n;
    const Key* b = g.scratch.p;
    const uint32_t nb = g.scratch.n;
    if (!reserve(g.candFlat, (na + nb) * 16u + 16u)) { ++g.refusals; return 0; }
    uint32_t k = 0, i = 0, j = 0;
    if (skipLane) {                         // kept  union  fp
        while (i < na || j < nb) {
            Key x;
            if (j >= nb || (i < na && keyLess(a[i], b[j]))) x = a[i++];
            else if (i >= na || keyLess(b[j], a[i])) x = b[j++];
            else { x = a[i++]; ++j; }
            putKey(g.candFlat.p + (size_t)k * 16u, x);
            ++k;
        }
    } else {                                // fp \ kept
        while (j < nb) {
            const Key x = b[j++];
            while (i < na && keyLess(a[i], x)) ++i;
            if (i < na && keyEq(a[i], x)) continue;
            putKey(g.candFlat.p + (size_t)k * 16u, x);
            ++k;
        }
    }
    g.candFlat.n = k * 16u;
    if (outCand) *outCand = g.candFlat.p;
    return k;
}

FCST_API uint32_t fcst_kept_warm_core(const uint8_t* fp, uint32_t fpN, uint32_t skipLane,
                                      FcstWarmFilter filt, void* ctx, uint8_t* out, uint32_t cap,
                                      uint32_t* outCandN) {
    const uint8_t* cand = nullptr;
    const uint32_t nc = fcst_kept_cand(fp, fpN, skipLane, &cand);
    if (outCandN) *outCandN = nc;
    if (!nc || !cand || !filt) return 0;
    FCST_TIME;
    if (!reserve(g.warmFlag, nc + 1u) || !reserve(g.warmFlat, nc * 16u + 16u)) { ++g.refusals; return 0; }
    filt(cand, nc, g.warmFlag.p, ctx);
    uint32_t nw = 0;
    for (uint32_t i = 0; i < nc; ++i)
        if (g.warmFlag.p[i]) { memcpy(g.warmFlat.p + (size_t)nw * 16u, cand + (size_t)i * 16u, 16); ++nw; }
    const uint8_t* w = g.warmFlat.p;
    if ((g.negctl & FCST_NEG_WARM) && nw) { w += 16; --nw; }   // NEGCTL: lose the first WARM member everywhere
    if (nw) {
        noteFamily(FCST_TOUCH | (FCST_FAM_WARM << FCST_FAM_SHIFT), nw);
        for (uint32_t i = 0; i < nw; ++i) stampKey(keyOf(w + (size_t)i * 16u), FCST_TOUCH);
    }
    const uint32_t m = nw < cap ? nw : cap;
    if (out && m) memcpy(out, w, (size_t)m * 16u);
    return nw;
}

FCST_API void fcst_negctl_set(uint32_t mask) {
    if (mask != g.negctl) g.visValid = false;
    g.negctl = mask;
}
FCST_API uint32_t fcst_negctl_get(void) { return g.negctl; }

FCST_API uint32_t fcst_stats(uint64_t* out, uint32_t cap) {
    const uint64_t v[22] = {
        g.stampCalls, g.uuidsIn, g.fam[1], g.fam[2], g.fam[3], g.fam[4],
        g.newVis, g.newPending, g.advances, g.flushes, g.flushedN, g.mats,
        g.occ, g.cap, g.rehashes, g.keptSets, g.keptUnique,
        g.P, g.grows, g.ns, g.lastMat, g.refusals };
    const uint32_t n = cap < 22u ? cap : 22u;
    for (uint32_t i = 0; i < n; ++i) out[i] = v[i];
    return n;
}

FCST_API void fcst_reset_all(void) {
    free(g.tab);
    freeVec(g.pending); freeVec(g.kept); freeVec(g.vis); freeVec(g.scratch);
    freeVec(g.visFlat); freeVec(g.candFlat); freeVec(g.outFlat); freeVec(g.warmFlag); freeVec(g.warmFlat);
    g = State{};
}

} // extern "C"
