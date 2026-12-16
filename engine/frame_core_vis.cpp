/* frame_core_vis.cpp -- VISCORE (CPU arc lane B, rung 1). See frame_core_vis.h for the contract.
 *
 * Every set is a strictly ascending uint32 vector; every operation is a linear merge. Buffers belong to the
 * module and only grow (g.grows counts it; steady state must read 0 growth). No engine headers, no C++ runtime:
 * the same file is compiled standalone into the Haskell QuickCheck selftest (FCVIS_STANDALONE).
 */
#include "frame_core_vis.h"

#include <stddef.h>
#include <stdlib.h>
#include <string.h>

// The Haskell side (src/Viewer/Frame/VisCore.hs) peeks this struct at fixed offsets.
static_assert(sizeof(FcVisOut) == 88, "FcVisOut layout is pinned by VisCore.hs");
static_assert(offsetof(FcVisOut, flags) == 36, "FcVisOut.flags @36");
static_assert(offsetof(FcVisOut, visFP) == 40, "FcVisOut.visFP @40");
static_assert(offsetof(FcVisOut, committedHash) == 56, "FcVisOut.committedHash @56");
static_assert(offsetof(FcVisOut, held) == 64, "FcVisOut.held @64");
static_assert(offsetof(FcVisOut, departed) == 80, "FcVisOut.departed @80");

#if !defined(FCVIS_STANDALONE) && defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>
#  define FCVIS_TIMED 1
#endif

namespace {

struct U32Vec {
    uint32_t* p;
    uint32_t n;
    uint32_t cap;
};

struct State {
    U32Vec final_;      // last frame's final set == this frame's prevFinal (ascending)
    U32Vec absentLid;   // held lids of the last frame, ascending
    U32Vec absentCnt;   // their consecutive-absence counts, parallel to absentLid
    U32Vec committed;   // mirror of the caller's committed (last visible) set
    // scratch / outputs of the current frame
    U32Vec nextFinal, held, newAbsLid, newAbsCnt, entered, departed, negOut;
    bool committedValid;
    int32_t negctl;
    uint64_t frames, commits, seeds, resets, grows, prevCleared, needSeed, refusals, ns;
};

State g = {};

bool reserve(U32Vec& v, uint32_t need) {
    if (need <= v.cap) return true;
    uint32_t c = v.cap ? v.cap : 4096u;
    while (c < need) {
        if (c > 0x7fffffffu) return false;
        c *= 2u;
    }
    void* q = realloc(v.p, (size_t)c * sizeof(uint32_t));
    if (!q) return false;
    v.p = (uint32_t*)q;
    v.cap = c;
    ++g.grows;
    return true;
}

inline void swapVec(U32Vec& a, U32Vec& b) {
    U32Vec t = a;
    a = b;
    b = t;
}

inline uint64_t hashLids(const uint32_t* p, uint32_t n) {
    uint64_t h = 14695981039346656037ull;
    for (uint32_t i = 0; i < n; ++i) {
        h ^= (uint64_t)p[i];
        h *= 1099511628211ull;
    }
    return h;
}

// out = a \ b (both ascending). Returns false on OOM.
bool diffInto(U32Vec& out, const uint32_t* a, uint32_t na, const uint32_t* b, uint32_t nb) {
    if (!reserve(out, na ? na : 1u)) return false;
    uint32_t i = 0, j = 0, k = 0;
    while (i < na) {
        const uint32_t x = a[i];
        while (j < nb && b[j] < x) ++j;
        if (j < nb && b[j] == x) { ++i; ++j; continue; }
        out.p[k++] = x;
        ++i;
    }
    out.n = k;
    return true;
}

} // namespace

extern "C" {

FCVIS_API uint64_t fcvis_hash(const uint32_t* lids, uint32_t n) {
    return hashLids(lids, n);
}

FCVIS_API int32_t fcvis_frame(const uint32_t* raw, uint32_t nRaw, int32_t effK,
                              int32_t callerPrevEmpty, FcVisOut* out) {
#ifdef FCVIS_TIMED
    LARGE_INTEGER t0;
    QueryPerformanceCounter(&t0);
#endif
    memset(out, 0, sizeof(*out));
    out->nRaw = nRaw;
    ++g.frames;
    // Precondition: strictly ascending raw (a recycled localId duplicated would break every merge below).
    for (uint32_t i = 1; i < nRaw; ++i) {
        if (raw[i - 1] >= raw[i]) {
            out->flags |= FCVIS_F_RAW_UNSORTED;
            ++g.refusals;
            return -1;
        }
    }
    if (!reserve(g.nextFinal, nRaw + g.final_.n + 1u) || !reserve(g.held, g.final_.n + 1u) ||
        !reserve(g.newAbsLid, g.final_.n + 1u) || !reserve(g.newAbsCnt, g.final_.n + 1u)) {
        out->flags |= FCVIS_F_OOM;
        ++g.refusals;
        return -2;
    }

    // ---- hysteresis: departed_h = prevFinal \ raw, walked ascending with the absent map ----
    const uint32_t* pf = g.final_.p;
    const uint32_t npf = g.final_.n;
    const uint32_t* al = g.absentLid.p;
    const uint32_t* ac = g.absentCnt.p;
    const uint32_t nal = g.absentLid.n;
    uint32_t nHeld = 0, nNew = 0, nSticky = 0, nDepH = 0;
    {
        uint32_t i = 0, j = 0, a = 0;
        while (i < npf) {
            const uint32_t x = pf[i++];
            while (j < nRaw && raw[j] < x) ++j;
            if (j < nRaw && raw[j] == x) continue;   // still visible: not departed
            ++nDepH;
            while (a < nal && al[a] < x) ++a;
            const uint32_t cnt = (a < nal && al[a] == x) ? ac[a] + 1u : 1u;
            if (effK > 0 && cnt <= (uint32_t)effK) {
                g.held.p[nHeld++] = x;
                g.newAbsLid.p[nNew] = x;
                g.newAbsCnt.p[nNew] = cnt;
                ++nNew;
                ++nSticky;
            }
        }
    }
    g.held.n = nHeld;
    g.newAbsLid.n = nNew;
    g.newAbsCnt.n = nNew;
    // nAbsorbed = |raw  intersect  keys(previous absent)|
    uint32_t nAbsorbed = 0;
    {
        uint32_t i = 0, a = 0;
        while (i < nRaw && a < nal) {
            if (raw[i] < al[a]) ++i;
            else if (al[a] < raw[i]) ++a;
            else { ++nAbsorbed; ++i; ++a; }
        }
    }
    swapVec(g.absentLid, g.newAbsLid);
    swapVec(g.absentCnt, g.newAbsCnt);

    // ---- final = raw  union  held (disjoint by construction), and visFP over it ----
    uint64_t fp = 0;
    uint32_t nF = 0;
    {
        uint32_t i = 0, h = 0;
        uint32_t* F = g.nextFinal.p;
        const uint32_t* H = g.held.p;
        while (i < nRaw || h < nHeld) {
            uint32_t x;
            if (h >= nHeld || (i < nRaw && raw[i] < H[h])) x = raw[i++];
            else x = H[h++];
            F[nF++] = x;
            fp ^= (uint64_t)x * 2654435761ull;
        }
    }
    g.nextFinal.n = nF;
    fp ^= (uint64_t)nF;
    swapVec(g.final_, g.nextFinal);   // g.final_ is now THIS frame's final; nextFinal holds last frame's

    // ---- committed mirror + diff ----
    if (callerPrevEmpty) {
        if (g.committed.n != 0 || !g.committedValid) { out->flags |= FCVIS_F_PREV_CLEARED; ++g.prevCleared; }
        g.committed.n = 0;
        g.committedValid = true;
    } else if (!g.committedValid || g.committed.n == 0) {
        // caller has a non-empty set we never saw: its diff must come from the caller this frame
        out->flags |= FCVIS_F_NEED_SEED;
        ++g.needSeed;
    }
    out->nCommittedPrev = g.committed.n;
    out->committedHash = hashLids(g.committed.p, g.committed.n);
    if (!(out->flags & FCVIS_F_NEED_SEED)) {
        if (!diffInto(g.entered, g.final_.p, nF, g.committed.p, g.committed.n) ||
            !diffInto(g.departed, g.committed.p, g.committed.n, g.final_.p, nF)) {
            out->flags |= FCVIS_F_OOM;
            ++g.refusals;
            return -2;
        }
        out->flags |= FCVIS_F_DIFF_VALID;
    } else {
        g.entered.n = 0;
        g.departed.n = 0;
    }

    out->nHeld = nHeld;
    out->nFinal = nF;
    out->nSticky = nSticky;
    out->nAbsorbed = nAbsorbed;
    out->nDepartedHyst = nDepH;
    out->nEntered = g.entered.n;
    out->nDeparted = g.departed.n;
    out->visFP = fp;
    out->finalHash = hashLids(g.final_.p, nF);
    out->held = g.held.p;
    out->entered = g.entered.p;
    out->departed = g.departed.p;

    // ---- diagnostic negative control: perturb the OUTPUT only, never the state ----
    if (g.negctl == 1 && out->nHeld > 0) { out->held = g.held.p + 1; out->nHeld -= 1; }
    if (g.negctl == 2 && out->nEntered > 0) { out->entered = g.entered.p + 1; out->nEntered -= 1; }

#ifdef FCVIS_TIMED
    LARGE_INTEGER t1, f;
    QueryPerformanceCounter(&t1);
    QueryPerformanceFrequency(&f);
    if (f.QuadPart > 0) g.ns += (uint64_t)((t1.QuadPart - t0.QuadPart) * 1000000000.0 / (double)f.QuadPart);
#endif
    return 0;
}

FCVIS_API void fcvis_commit(int32_t commit) {
    if (!commit) return;
    if (!reserve(g.committed, g.final_.n + 1u)) { g.committedValid = false; ++g.refusals; return; }
    memcpy(g.committed.p, g.final_.p, (size_t)g.final_.n * sizeof(uint32_t));
    g.committed.n = g.final_.n;
    g.committedValid = true;
    ++g.commits;
}

FCVIS_API int32_t fcvis_seed_committed(const uint32_t* lids, uint32_t n) {
    for (uint32_t i = 1; i < n; ++i) {
        if (lids[i - 1] >= lids[i]) { g.committedValid = false; ++g.refusals; return -1; }
    }
    if (!reserve(g.committed, n + 1u)) { g.committedValid = false; ++g.refusals; return -2; }
    if (n) memcpy(g.committed.p, lids, (size_t)n * sizeof(uint32_t));
    g.committed.n = n;
    g.committedValid = true;
    ++g.seeds;
    return 0;
}

FCVIS_API void fcvis_reset_hyst(void) {
    g.final_.n = 0;
    g.absentLid.n = 0;
    g.absentCnt.n = 0;
    ++g.resets;
}

FCVIS_API uint32_t fcvis_get_absent(uint32_t* lids, uint32_t* cnts, uint32_t cap) {
    const uint32_t n = g.absentLid.n;
    const uint32_t m = n < cap ? n : cap;
    if (m) {
        memcpy(lids, g.absentLid.p, (size_t)m * sizeof(uint32_t));
        memcpy(cnts, g.absentCnt.p, (size_t)m * sizeof(uint32_t));
    }
    return n;
}

FCVIS_API int32_t fcvis_seed_hyst(const uint32_t* fl, uint32_t nF,
                                  const uint32_t* al, const uint32_t* ac, uint32_t nA) {
    for (uint32_t i = 1; i < nF; ++i) if (fl[i - 1] >= fl[i]) { ++g.refusals; fcvis_reset_hyst(); return -1; }
    for (uint32_t i = 1; i < nA; ++i) if (al[i - 1] >= al[i]) { ++g.refusals; fcvis_reset_hyst(); return -1; }
    if (!reserve(g.final_, nF + 1u) || !reserve(g.absentLid, nA + 1u) || !reserve(g.absentCnt, nA + 1u)) {
        ++g.refusals;
        fcvis_reset_hyst();
        return -2;
    }
    if (nF) memcpy(g.final_.p, fl, (size_t)nF * sizeof(uint32_t));
    g.final_.n = nF;
    if (nA) {
        memcpy(g.absentLid.p, al, (size_t)nA * sizeof(uint32_t));
        memcpy(g.absentCnt.p, ac, (size_t)nA * sizeof(uint32_t));
    }
    g.absentLid.n = nA;
    g.absentCnt.n = nA;
    ++g.seeds;
    return 0;
}

FCVIS_API void fcvis_set_negctl(int32_t mode) {
    g.negctl = mode;
}

FCVIS_API uint32_t fcvis_stats(uint64_t* out, uint32_t cap) {
    const uint64_t v[9] = { g.frames, g.commits, g.seeds, g.resets, g.grows,
                            g.prevCleared, g.needSeed, g.refusals, g.ns };
    uint32_t n = cap < 9u ? cap : 9u;
    for (uint32_t i = 0; i < n; ++i) out[i] = v[i];
    return n;
}

} // extern "C"
