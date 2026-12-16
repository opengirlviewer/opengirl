#pragma once
/* avatar_wait_stall.h -- lane M 10-20: load-window close Rev 3 term A, the STALLED avatar (design E6E2C743, Envy's code
 * conditions 1-2), as a pure tracker the QC selftest (tests/avatar_wait_stall_test.cpp) runs exactly as avatar_wait.cpp does.
 * A waiting avatar is STALLED when, at two consecutive censuses (120 frames apart), nothing of it is in flight and nothing of
 * it arrived. Only ONE-WAY progress signals reset the clock:
 *   - an asset leaving the avatar's missing set (mesh, texture or bake) for the FIRST time: a RECEIVED counter. The set of
 *     assets that ever left only grows, so an asset that flickers missing / present resets the clock once, never again;
 *   - the body count going above its high-water mark;
 *   - anything in flight (texture fetch, mesh fetch, mesh staged for decode): condition (i);
 *   - [REV3b] FT-AVATAR (Envy's ruling 10-20): the census-wide one-way count of FIRST-TIME leaves from notreq (FirstLeaves
 *     below) advanced since the last census: our pipeline is still taking up avatar assets, so no avatar is stalled yet.
 * A count going UP (a newly found need) is not progress and does not reset it. Two-way counts (notreq, queue sizes) are not
 * inputs at all. The first census an avatar is seen is its baseline: nothing can be said to have arrived, so the earliest
 * stall is its third census (240 frames after the first; frame-based: ~4 s at 60 fps, longer on a slow box).
 * FALSE-STALL witness (Envy 10-20, reading (3)): an avatar once marked stalled that LATER receives (first departure) an
 * asset that was missing when it was first marked stalled. Detected at most once per track. */
#include <algorithm>
#include <set>
#include <utility>

namespace avwait_stall {
constexpr unsigned kQuietCensuses = 2;   /* the window's settle unit: two consecutive censuses */

template <class K>
struct Track {
    std::set<K> prev;       /* missing at the last census */
    std::set<K> left;       /* every asset that ever left the missing set (one-way: only grows) */
    std::set<K> stallMiss;  /* missing when first marked stalled (the false-stall witness) */
    unsigned hiBody = 0;    /* body high-water mark */
    unsigned quiet = 0;     /* consecutive censuses with nothing in flight and nothing received (saturates) */
    bool init = false;
    bool everStalled = false, falseStall = false;
};

/* One census for one waiting avatar. missing: its missing assets now; body: its resident rigged parts; active: anything of
 * it in flight or staged; eligible: the caller may count it stalled (not budget-deferred, not complete by exclusion).
 * Returns true when STALLED (and eligible). unstall (optional): set true at the census a false stall is first detected.
 * notreqProgress: [REV3b] FirstLeaves advanced at this census (ft_advance() below; the same value for every avatar). */
template <class K>
inline bool step(Track<K>& t, const std::set<K>& missing, unsigned body, bool active, bool eligible = true,
                 bool* unstall = nullptr, bool notreqProgress = false) {
    bool received = false, falseNow = false;
    if (t.init)
        for (const K& k : t.prev)
            if (!missing.count(k) && t.left.insert(k).second) {
                received = true;
                if (t.everStalled && t.stallMiss.count(k)) falseNow = true;
            }
    const bool bodyUp = t.init && body > t.hiBody;
    const bool reset = !t.init || active || received || bodyUp || notreqProgress;
    t.prev = missing;
    t.hiBody = t.init ? std::max(t.hiBody, body) : body;
    t.init = true;
    t.quiet = reset ? 0u : std::min(t.quiet + 1u, kQuietCensuses);
    const bool stalled = t.quiet >= kQuietCensuses && eligible;
    if (stalled && !t.everStalled) { t.everStalled = true; t.stallMiss = missing; }
    const bool unstallNew = falseNow && !t.falseStall;
    if (unstallNew) t.falseStall = true;
    if (unstall) *unstall = unstallNew;
    return stalled;
}

/* The avatar completed (still in the scene, nothing missing): every asset of its stall snapshot left. A false stall when one
 * of them had never left before. Returns true at most once per track. */
template <class K>
inline bool complete(Track<K>& t) {
    if (!t.everStalled || t.falseStall) return false;
    for (const K& k : t.stallMiss) if (!t.left.count(k)) { t.falseStall = true; return true; }
    return false;
}

/* [REV3b lane M 10-20] FT-AVATAR, the stall's NOTREQ progress form (Envy's ruling on table 0385F14F: LW out, FT-global not
 * taken). One census-wide set over the assets in SOME waiting avatar's missing set: an asset that was notreq (missing and in
 * no pipeline stage) at the last census and is not notreq now LEFT notreq; its FIRST leave adds it to `left` (one-way, never
 * removed), so `left.size()` is a counter that never goes down. A flicker (requested / dropped, then notreq again, then
 * leaving again) counts once. An asset whose avatar left the scene is still notreq to the caller's predicate, so it is not
 * counted: leaving the scene is not progress. BOUNDED (Envy 10-20): `left` keeps only assets still in some waiting avatar's
 * missing set (ft_close), so it never outgrows that union; an asset that left every missing set and later goes missing and
 * is requested again counts again (real pipeline work). An asset that stays missing (G2A1's flickering meshes) is kept. */
template <class K>
struct FirstLeaves {
    std::set<K> prev;   /* notreq in some waiting avatar's missing set at the last census */
    std::set<K> left;   /* assets that left notreq at least once while staying in some missing set (one-way while kept) */
};
/* Census start, before any avatar is stepped: stillNotreq(k) = k is notreq NOW, the same predicate that built prev.
 * Returns true when the counter advanced (some asset of prev left notreq for the first time). */
template <class K, class F>
inline bool ft_advance(FirstLeaves<K>& f, F stillNotreq) {
    bool adv = false;
    for (const K& k : f.prev) if (!stillNotreq(k) && f.left.insert(k).second) adv = true;
    return adv;
}
/* Census end: the notreq assets of this census's waiting avatars become prev; `left` is pruned to missingUnion, every
 * asset in some waiting avatar's missing set at this census (now is a subset of it). */
template <class K>
inline void ft_close(FirstLeaves<K>& f, std::set<K> now, const std::set<K>& missingUnion) {
    f.prev = std::move(now);
    for (auto it = f.left.begin(); it != f.left.end(); ) {
        if (missingUnion.count(*it)) ++it; else it = f.left.erase(it);
    }
}
}  // namespace avwait_stall
