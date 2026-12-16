// avatar_wait_stall_test.cpp -- QC / NEGCTL of load-window close Rev 3 term A (engine/avatar_wait_stall.h), lane M 10-20
// (design E6E2C743, Envy's code condition 1). Rev 3b (Envy's ruling 10-20): FT-AVATAR notreq progress + capture-exclusion
// inheritance (engine/avatar_wait_w2c.h), five fixtures + NEGCTLs. Prints PASS ... and exits 0, else exits nonzero.
#include "avatar_wait_stall.h"
#include "avatar_wait_w2c.h"
#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <map>
#include <random>
#include <set>
#include <vector>
#undef NDEBUG
using avwait_stall::Track;
using avwait_stall::step;
using avwait_stall::FirstLeaves;
using S = std::set<int>;

namespace {
S range(int a, int b) { S s; for (int i = a; i < b; ++i) s.insert(i); return s; }
S unite(S a, const S& b) { a.insert(b.begin(), b.end()); return a; }

/* Reference, written from the history rather than the running state: stalled at census n iff n >= 2 and, at censuses n-1
 * and n, nothing was active, no asset left the missing set for the first time, body did not top every earlier body, and
 * [REV3b] the census-wide notreq counter did not advance. */
struct Obs { S missing; unsigned body; bool active; bool np; };
bool refStalled(const std::vector<Obs>& h) {
    const size_t n = h.size() - 1;
    if (n < 2) return false;
    for (size_t j = n - 1; j <= n; ++j) {
        if (h[j].active || h[j].np) return false;
        S everLeft;
        for (size_t i = 1; i < j; ++i) for (int k : h[i - 1].missing) if (!h[i].missing.count(k)) everLeft.insert(k);
        for (int k : h[j - 1].missing) if (!h[j].missing.count(k) && !everLeft.count(k)) return false;
        unsigned hi = 0;
        for (size_t i = 0; i < j; ++i) hi = std::max(hi, h[i].body);
        if (h[j].body > hi) return false;
    }
    return true;
}

/* The window's census term (ladder_pool.cpp loadWindowStep, after-load mode): a load-gate hold since the open AND two
 * consecutive tight-0 censuses, at least two of them since the open (note_avatar_census's streak). The static term is
 * taken as held (G2A1 read #2: it held on long stretches inside the window). Returns the census frame it closes at, or 0. */
struct Census { S missing; unsigned body; bool active; unsigned notreq; };
unsigned long long windowCloseFrame(const std::vector<Census>& cs, unsigned long long f0, unsigned long long openF,
                                    bool stallOn, bool naiveCounts) {
    Track<int> t;
    unsigned long long streak = 0, since = 0, gateSince = 0;
    const Census* prev = nullptr; unsigned naiveQuiet = 0;
    for (size_t i = 0; i < cs.size(); ++i) {
        const unsigned long long f = f0 + 120ull * i;
        bool stalled = step(t, cs[i].missing, cs[i].body, cs[i].active);
        if (naiveCounts) {   /* NEGCTL: "counts unchanged", notreq included (the draft rule) */
            const bool same = prev && prev->missing.size() == cs[i].missing.size() && prev->body == cs[i].body
                              && prev->notreq == cs[i].notreq && !cs[i].active;
            naiveQuiet = same ? std::min(naiveQuiet + 1u, 2u) : 0u;
            stalled = naiveQuiet >= 2;
        }
        prev = &cs[i];
        const bool complete = stallOn && stalled;            /* waiting = 1: the only avatar */
        const unsigned v2 = complete ? 0u : 1u, otherAv = complete ? 0u : 1u;
        streak = v2 == 0 ? streak + 1 : 0;
        if (f > openF) { ++since; if (otherAv == 0) ++gateSince; }   /* holds: pending 0, decode queues 0, otherAv 0 */
        if (f > openF && gateSince > 0 && std::min(streak, since) >= 2) return f;
    }
    return 0;
}

/* [REV3b] census-level model of avatar_wait.cpp's stall path over several waiting avatars, one World per census. notreq is
 * the pipeline's per-asset state: an asset of a missing set is notreq iff it is in World::notreq. The order is the cpp's:
 * ft_advance before any avatar, one step() per avatar (a track survives only while its avatar waits), ft_close() with
 * the census's notreq assets. Forms: kFT = as built; NEGCTLs: kOff = 422a1c07 (no notreq input), kAnyLeave = every
 * leave counts, not only the first, kDrop = Envy's first candidate as worded (the census notreq total dropped), kLW = per-
 * track low-water mark of that total, set at the track's last reset (the form ruled out on the crowded arrival). */
struct Av { int id; S missing; unsigned body; bool active; };
struct World { std::vector<Av> avs; S notreq; };
enum Form { kFT, kOff, kAnyLeave, kDrop, kLW };
using Stalled = std::vector<S>;   /* per census: the stalled avatar ids */
Stalled runForm(const std::vector<World>& ws, Form form, std::vector<bool>* advOut = nullptr) {
    std::map<int, Track<int>> tracks; std::map<int, unsigned> lwMark; FirstLeaves<int> ft; S anyPrev;
    Stalled out; unsigned prevTotal = 0; bool havePrev = false;
    for (const World& w : ws) {
        const auto notreqNow = [&](int k) { return w.notreq.count(k) != 0; };
        const bool adv = avwait_stall::ft_advance(ft, notreqNow);
        bool anyLeave = false;
        for (int k : anyPrev) if (!notreqNow(k)) anyLeave = true;
        S now, uni; unsigned total = 0;   /* total = notreqSum: per avatar, as [AVWAIT-SUM] notreqAll; uni = the prune set */
        for (const Av& a : w.avs) for (int k : a.missing) { uni.insert(k); if (notreqNow(k)) { now.insert(k); ++total; } }
        std::map<int, Track<int>> next; std::map<int, unsigned> lwNext; S st;
        for (const Av& a : w.avs) {
            Track<int>& t = next[a.id];
            const auto old = tracks.find(a.id); if (old != tracks.end()) t = old->second;
            const auto mk = lwMark.find(a.id);
            const bool np = form == kFT ? adv : form == kAnyLeave ? anyLeave : form == kDrop ? (havePrev && total < prevTotal)
                          : form == kLW ? (mk != lwMark.end() && total < mk->second) : false;
            if (step(t, a.missing, a.body, a.active, true, nullptr, np)) st.insert(a.id);
            lwNext[a.id] = (t.quiet == 0 || mk == lwMark.end()) ? total : mk->second;   /* kLW: the mark moves at a reset */
        }
        tracks.swap(next); lwMark.swap(lwNext);
        anyPrev = now; avwait_stall::ft_close(ft, std::move(now), uni);
        if (ft.left.size() > uni.size()) { std::printf("FAIL left %zu > union %zu\n", ft.left.size(), uni.size()); std::exit(83); }
        prevTotal = total; havePrev = true;
        out.push_back(st);
        if (advOut) advOut->push_back(adv);
    }
    return out;
}
bool noneStalled(const Stalled& s) { for (const S& c : s) if (!c.empty()) return false; return true; }
long firstStall(const Stalled& s, int id) { for (size_t i = 0; i < s.size(); ++i) if (s[i].count(id)) return (long)i; return -1; }

/* [REV3b] avatar_wait.cpp's per-avatar capture-exclusion count on int ids: its part loop (texOnLoaded / texMeshes), the
 * [M6k-W2b] direct exclusions, the [REV3b] inheritance (avwait_w2c::inherits_capture_exclusion) and cap_complete. Every
 * texture here is missing (none resident); every loaded mesh is rigged. */
struct Part { int mesh; std::vector<int> tex; };
bool capCompleteOf(const std::vector<Part>& parts, const S& loaded, const S& capMiss, bool inherit, unsigned* exInhOut = nullptr) {
    S missM, missT, texOnLoaded; std::map<int, std::vector<int>> texMeshes;
    for (const Part& p : parts) {
        const bool l = loaded.count(p.mesh) != 0;
        if (!l) missM.insert(p.mesh);
        for (int t : p.tex) { missT.insert(t); if (l) texOnLoaded.insert(t); else texMeshes[t].push_back(p.mesh); }
    }
    unsigned exM = 0, exT = 0, exInh = 0;
    for (int m : missM) if (capMiss.count(m)) ++exM;
    for (int t : missT) {
        if (capMiss.count(t)) { ++exT; continue; }
        if (!inherit) continue;
        std::vector<bool> capx;
        for (int m : texMeshes[t]) capx.push_back(capMiss.count(m) != 0);
        if (avwait_w2c::inherits_capture_exclusion(texOnLoaded.count(t) != 0, capx)) { ++exT; ++exInh; }
    }
    if (exInhOut) *exInhOut = exInh;
    return avwait_w2c::cap_complete(missM.size(), missT.size(), 0, exM, exT, 0);
}
/* Its reference, from the rule's words: a missing texture is excluded iff it is capture-limited, or (inheritance on) EVERY
 * part using it has a missing, capture-limited mesh; complete iff something is excluded and every missing asset is. */
bool capCompleteRef(const std::vector<Part>& parts, const S& loaded, const S& capMiss, bool inherit) {
    S missM, missT;
    for (const Part& p : parts) { if (!loaded.count(p.mesh)) missM.insert(p.mesh); for (int t : p.tex) missT.insert(t); }
    unsigned ex = 0;
    for (int m : missM) { if (!capMiss.count(m)) return false; ++ex; }
    for (int t : missT) {
        bool x = capMiss.count(t) != 0;
        if (!x && inherit) {
            x = true;
            for (const Part& p : parts)
                if (std::find(p.tex.begin(), p.tex.end(), t) != p.tex.end() && (loaded.count(p.mesh) || !capMiss.count(p.mesh))) x = false;
        }
        if (!x) return false;
        ++ex;
    }
    return ex > 0;
}
}  // namespace

int main() {
    // 1. constant, nothing in flight: baseline at census 0, stalled at census 2 (240 f), not before
    { Track<int> t; const S m = range(0, 13);
      if (step(t, m, 111, false)) return 1;
      if (step(t, m, 111, false)) return 2;
      if (!step(t, m, 111, false)) return 3; }
    // 2. anything in flight resets; stalled two censuses after the last active one
    { Track<int> t; const S m = range(0, 5);
      step(t, m, 1, false); step(t, m, 1, false);
      if (step(t, m, 1, true)) return 4;
      if (step(t, m, 1, false)) return 5;
      if (!step(t, m, 1, false)) return 6; }
    // 3. an arrival (first departure) resets; the same asset flickering back and away again does not
    { Track<int> t;
      step(t, range(0, 15), 0, false);
      if (step(t, range(0, 13), 0, false)) return 7;    // 13, 14 left: received
      if (step(t, range(0, 15), 0, false)) return 8;    // back: a newly found need, quiet 1
      if (!step(t, range(0, 13), 0, false)) return 9;   // left again: a repeat, quiet 2 -> stalled
      if (!step(t, range(0, 15), 0, false)) return 10; }
    // 4. a count going UP (never in flight) is not progress
    { Track<int> t;
      step(t, range(0, 26), 0, false);
      if (step(t, range(0, 40), 0, false)) return 11;
      if (!step(t, range(0, 52), 0, false)) return 12; }
    // 5. body: above its high-water resets; a dip and a return to it does not
    { Track<int> t; const S m = range(0, 3);
      step(t, m, 10, false); step(t, m, 10, false);
      if (step(t, m, 11, false)) return 13;
      if (step(t, m, 10, false)) return 14;
      if (!step(t, m, 11, false)) return 15; }
    // 6. leaving the class: stalled, then something arrives -> not stalled at once
    { Track<int> t;
      step(t, range(0, 4), 0, false); step(t, range(0, 4), 0, false);
      if (!step(t, range(0, 4), 0, false)) return 16;
      if (step(t, range(1, 4), 0, false)) return 17; }
    // W. the false-stall witness (Envy reading (3)): stalled, then an asset missing at the stall arrives -> flagged once
    { Track<int> t; bool u = false;
      step(t, range(0, 5), 0, false, true, &u); step(t, range(0, 5), 0, false, true, &u);
      if (!step(t, range(0, 5), 0, false, true, &u) || u) return 40;
      step(t, range(1, 5), 0, false, true, &u); if (!u) return 41;         // asset 0 landed: a false stall
      step(t, range(2, 5), 0, false, true, &u); if (u) return 42;          // flagged at most once per track
      if (avwait_stall::complete(t)) return 43; }
    { Track<int> t; bool u = false;                                         // a flicker repeat is not a receipt
      step(t, range(0, 15), 0, false); step(t, range(0, 13), 0, false); step(t, range(0, 15), 0, false);
      if (!step(t, range(0, 15), 0, false, true, &u)) return 44;           // stalled with 13, 14 missing
      step(t, range(0, 13), 0, false, true, &u); if (u) return 45; }       // 13, 14 left before: repeat
    { Track<int> t; bool u = false;                                         // a need found AFTER the stall is not in it
      step(t, range(0, 3), 0, false); step(t, range(0, 3), 0, false); step(t, range(0, 3), 0, false);
      step(t, range(0, 5), 0, false); step(t, range(0, 3), 0, false, true, &u); if (u) return 46; }
    { Track<int> t;                                                         // completed after a stall -> flagged once
      step(t, range(0, 2), 0, false); step(t, range(0, 2), 0, false); step(t, range(0, 2), 0, false);
      if (!avwait_stall::complete(t) || avwait_stall::complete(t)) return 47; }
    { Track<int> t;                                                         // never stalled, or not eligible -> never
      step(t, range(0, 2), 0, false); if (avwait_stall::complete(t)) return 48;
      Track<int> e; bool u = false;
      for (int i = 0; i < 4; ++i) if (step(e, range(0, 2), 0, false, false, &u)) return 49;
      step(e, range(1, 2), 0, false, false, &u); if (u || avwait_stall::complete(e)) return 50; }

    // 7. Envy's selftest (code condition 1): waiting = 1, a 15/13 notreq flicker every census, nothing in flight, nothing
    //    arriving (G2A1's b4e6f187 shape: stuck since before the window). The window opens at f1111 (G2A1) and must close
    //    by census at the second census after the open (240 f of censuses), f1320.
    unsigned long long closeOn = 0, closeOff = 0, closeNaive = 0;
    {
        std::vector<Census> cs;
        for (int i = 0; i < 20; ++i) cs.push_back({range(0, 39), 111, false, (i % 2) ? 13u : 15u});
        closeOn = windowCloseFrame(cs, 960, 1111, true, false);
        closeOff = windowCloseFrame(cs, 960, 1111, false, false);     // NEGCTL: opt-out arm, cap close only
        closeNaive = windowCloseFrame(cs, 960, 1111, true, true);     // NEGCTL: the draft's "counts unchanged" rule
        if (closeOn != 1320) return 18;
        if (closeOff != 0) return 19;
        if (closeNaive != 0) return 20;
    }
    // 7b. the same with the flicker in the avatar's own texture set (two textures present / missing every census), running
    //     since f720: its first departure (f840) is the one reset, the repeats never reset -> stalled from f1080, close f1320
    unsigned long long closeTexFlk = 0;
    {
        std::vector<Census> cs;
        for (int i = 0; i < 20; ++i) cs.push_back({(i % 2) ? range(0, 37) : range(0, 39), 111, false, (i % 2) ? 13u : 15u});
        closeTexFlk = windowCloseFrame(cs, 720, 1111, true, false);
        if (closeTexFlk != 1320) return 21;
    }
    // 7c. a real arrival inside the window (f1320) leaves the class at once: stalled again at f1560, close at f1680
    {
        std::vector<Census> cs;
        for (int i = 0; i < 20; ++i) cs.push_back({i < 3 ? range(0, 40) : range(0, 39), 111, false, 13u});
        if (windowCloseFrame(cs, 960, 1111, true, false) != 1680) return 22;
    }

    // ---- [REV3b] Envy's five fixtures (ruling 10-20, table 0385F14F) + NEGCTLs ----
    // R1. W1 (rgAc_r1 f120-f600): 3 texture-only notreq avatars (seen from f240, nothing of theirs requested until after f480)
    //     while the rest of the scene's notreq drains 1685 / 1091 / 860 / 334 / 0. FT: no stall. NEGCTL 422a1c07: false stall f480.
    unsigned w1Off = 0;
    {
        std::vector<World> ws;
        const S a1 = range(0, 5), a2 = range(5, 10), a3 = range(10, 15);
        const int bLeft[4] = {1685, 1076, 845, 319};   /* the rest of the scene; + 15 of the three = notreqAll */
        for (int c = 0; c < 4; ++c) {
            World w; const S b = range(1000, 1000 + bLeft[c]);
            w.avs.push_back({100, b, 40, false});
            if (c >= 1) { w.avs.push_back({1, a1, 9, false}); w.avs.push_back({2, a2, 9, false}); w.avs.push_back({3, a3, 9, false}); }
            w.notreq = c >= 1 ? unite(unite(unite(b, a1), a2), a3) : b;
            ws.push_back(w);
        }
        ws.push_back(World{});                                   /* f600: everything complete (notreqAll 0) */
        const Stalled ft = runForm(ws, kFT), off = runForm(ws, kOff);
        if (!noneStalled(ft)) return 60;
        if (off[3] != S({1, 2, 3})) return 61;                  // NEGCTL: the f480 false stall, reproduced
        w1Off = 480;
    }
    // R2. G2A1 b4e6f187 flicker (f960-f2160, waiting = 1, inheritance OFF): 26 missing meshes + 13 notreq textures, body 111,
    //     nothing in flight. Dropped meshes: 18 (f960), 24 (f1080: 6 first leaves), 22, 24 (repeats), 26 (f1440: the last 2
    //     leave for the first time), then 24 <-> 26 every census (notreq 15 / 13). FT: stalled f1320, not f1440-f1560 (the
    //     f1440 first leaves), stalled again f1680 onward; first stall before NEG's cap close f1891. NEGCTLs: the as-worded
    //     drop form and the any-leave form never stall (reset every other census); LW = the table's cells (f1320, f1680).
    long g2First = -1;
    {
        const S tex = range(100, 113), meshes = range(0, 26), miss = unite(meshes, tex);
        std::vector<S> drop = {range(0, 18), range(0, 24), range(0, 22), range(0, 24), range(0, 26)};
        while (drop.size() < 11) drop.push_back(drop.size() % 2 ? range(0, 24) : range(0, 26));
        std::vector<World> ws;
        for (const S& d : drop) {
            World w; w.avs.push_back({7, miss, 111, false});
            w.notreq = tex; for (int m : meshes) if (!d.count(m)) w.notreq.insert(m);
            ws.push_back(w);
        }
        std::vector<bool> adv;
        const Stalled ft = runForm(ws, kFT, &adv);
        const bool want[11] = {false, false, false, true, false, false, true, true, true, true, true};
        for (int c = 0; c < 11; ++c) if ((ft[c].count(7) != 0) != want[c]) return 62;
        if (!adv[1] || adv[2] || adv[3] || !adv[4] || adv[5] || adv[6]) return 63;   // first leaves at f1080 and f1440 only
        g2First = 960 + 120 * firstStall(ft, 7);
        if (g2First >= 1891) return 64;
        if (!noneStalled(runForm(ws, kDrop))) return 65;        // NEGCTL: Envy's candidate as worded (desk (i))
        if (!noneStalled(runForm(ws, kAnyLeave))) return 66;    // NEGCTL: a two-way leave count
        const Stalled lw = runForm(ws, kLW);
        if (firstStall(lw, 7) != 3 || lw[4].count(7) || !lw[6].count(7)) return 67;
    }
    // R3. 0d848763 (rgAc_r1 f2520): empty missing set, body 0 (a cloud), alone: no notreq asset anywhere -> stalled at its
    //     third census (f+240), every form alike. Scope (FT is census-wide, errs safe): beside an avatar whose notreq assets
    //     are being taken up it does not stall.
    {
        std::vector<World> ws(5);
        for (World& w : ws) w.avs.push_back({9, S{}, 0, false});
        for (Form fm : {kFT, kOff, kDrop, kLW}) {
            const Stalled s = runForm(ws, fm);
            if (firstStall(s, 9) != 2) return 68;
        }
        std::vector<World> ws2(5);
        for (int c = 0; c < 5; ++c) {
            const S b = range(1000, 1100 - 20 * c);
            ws2[c].avs.push_back({9, S{}, 0, false}); ws2[c].avs.push_back({100, b, 40, false}); ws2[c].notreq = b;
        }
        if (firstStall(runForm(ws2, kFT), 9) != -1) return 69;
    }
    // R4. crowded arrival (Envy's LW counter-case): A (10 notreq, never requested) first seen at notreqAll 300; 20 avatars
    //     arrive (1500); the queue drains 1200 / 900 / 600 / 300; then only A is left (10). FT: no stall while the queue
    //     moves; stalled two censuses after the last first leave (f+960). NEGCTLs: 422a1c07 and LW false-stall at f+240.
    long crowdFirst = -1;
    {
        const S a = range(0, 10);
        S pool = unite(range(1000, 1290), range(2000, 3200));   /* B0's 290, then 20 x 60 */
        std::vector<World> ws;
        const int drained[9] = {0, 0, 300, 600, 900, 1200, 1490, 1490, 1490};
        for (int c = 0; c < 9; ++c) {
            S left; int skip = drained[c];
            for (int k : pool) { if (skip > 0) { --skip; continue; } left.insert(k); }
            World w; w.avs.push_back({1, a, 0, false});
            S b0, rest;
            for (int k : left) (k < 2000 ? b0 : rest).insert(k);
            if (!b0.empty()) w.avs.push_back({2, b0, 5, false});
            if (c >= 1) for (int j = 0; j < 20; ++j) {
                S m; for (int k : rest) if ((k - 2000) / 60 == j) m.insert(k);
                if (!m.empty()) w.avs.push_back({20 + j, m, 5, false});
            }
            w.notreq = unite(a, c >= 1 ? left : b0);
            ws.push_back(w);
        }
        const Stalled ft = runForm(ws, kFT), off = runForm(ws, kOff), lw = runForm(ws, kLW);
        crowdFirst = firstStall(ft, 1);
        if (crowdFirst != 8) return 70;                          // c6 = the last first leaves; quiet at c7, c8
        if (firstStall(off, 1) != 2) return 71;                  // NEGCTL: 422a1c07 false stall
        if (firstStall(lw, 1) != 2) return 72;                   // NEGCTL: LW unsafe (never below its mark 300)
    }
    // R5. inheritance: the b4e6f187 shape (26 parts, every mesh missing AND capture-limited, 13 textures, 2 parts each) is
    //     complete by exclusion with inheritance ON, and waiting with it OFF (NEGCTL, the NEG arm). The rule's own NEGCTLs:
    //     one owner part loaded, or one owner mesh the capture HAS, keeps that texture (and the avatar) waiting.
    unsigned inhN = 0;
    {
        std::vector<Part> parts; S capMiss;
        for (int i = 0; i < 26; ++i) { parts.push_back({i, {100 + i % 13}}); capMiss.insert(i); }
        if (!capCompleteOf(parts, S{}, capMiss, true, &inhN) || inhN != 13) return 73;
        if (capCompleteOf(parts, S{}, capMiss, false)) return 74;           // NEGCTL: inheritance off
        std::vector<Part> p2 = parts; p2.push_back({50, {100}});            // texture 100 also on a LOADED part
        if (capCompleteOf(p2, S{50}, capMiss, true)) return 75;
        S cm3 = capMiss; cm3.erase(0);                                      // mesh 0 is in the capture (still missing):
        unsigned i3 = 0; if (capCompleteOf(parts, S{}, cm3, true, &i3) || i3 != 12) return 76;   // texture 100 keeps waiting
        S cm4 = capMiss; cm4.insert(100);                                   // a capture-limited texture: direct, not inherited
        unsigned i4 = 0; if (!capCompleteOf(parts, S{}, cm4, true, &i4) || i4 != 12) return 77;
    }

    // randomized: the running tracker equals the history reference (small id universe so flicker and repeats are common)
    //   and the false-stall flag equals its history reference: s = the first stalled census; the flag fires at the first
    //   census j > s where an asset missing at s leaves the missing set for the first time.
    std::mt19937 rng(20261020); unsigned long long checks = 0, stalls = 0, unstalls = 0;
    for (int t = 0; t < 20000; ++t) {
        Track<int> tr; std::vector<Obs> h; std::vector<bool> rs; S cur = range(0, 1 + rng() % 8); unsigned body = rng() % 4;
        const int len = 1 + rng() % 14;
        for (int i = 0; i < len; ++i) {
            if (i) {
                for (int k = 0; k < 10; ++k) if (rng() % 6 == 0) { if (cur.count(k)) cur.erase(k); else cur.insert(k); }
                if (rng() % 5 == 0) body = rng() % 4;
            }
            const bool active = rng() % 7 == 0, np = rng() % 9 == 0;
            h.push_back({cur, body, active, np});
            bool u = false;
            const bool got = step(tr, cur, body, active, true, &u, np);
            const bool want = refStalled(h); rs.push_back(want);
            if (got != want) return 30;
            bool wantU = false;
            const size_t j = h.size() - 1, none = static_cast<size_t>(-1);
            size_t s = none;
            for (size_t q = 0; q < rs.size(); ++q) if (rs[q]) { s = q; break; }
            if (s != none && j > s) {
                size_t first = none;
                for (int k : h[s].missing)
                    for (size_t q = 1; q < h.size(); ++q)
                        if (h[q - 1].missing.count(k) && !h[q].missing.count(k)) { if (q > s) first = std::min(first, q); break; }
                wantU = first == j;
            }
            if (u != wantU) return 31;
            ++checks; stalls += got; unstalls += u;
        }
    }
    // [REV3b] randomized FirstLeaves vs its history reference (u = the union of missing sets, n = the notreq state): at census
    //   j it advanced iff some asset notreq and in u at j-1 is not notreq at j, and it did not make that move at an earlier
    //   census q after which it stayed in u at every census q..j-1 (Envy's bound: leaving every missing set forgets it).
    //   left never outgrows u, and an asset kept in left is never removed while it stays in u.
    unsigned long long ftChecks = 0, ftAdvs = 0;
    for (int t = 0; t < 20000; ++t) {
        FirstLeaves<int> f; std::vector<S> uni, nrq;
        const int len = 1 + rng() % 12;
        for (int i = 0; i < len; ++i) {
            S u, n;
            for (int k = 0; k < 8; ++k) { if (rng() % 4) u.insert(k); if (rng() % 2) n.insert(k); }
            uni.push_back(u); nrq.push_back(n);
            const S leftBefore = f.left;
            const bool got = avwait_stall::ft_advance(f, [&](int k) { return n.count(k) != 0; });
            bool want = false;
            if (i > 0)
                for (int k : uni[i - 1]) {
                    if (!nrq[i - 1].count(k) || n.count(k)) continue;
                    bool kept = false;
                    for (int q = 1; q < i && !kept; ++q) {
                        if (!(uni[q - 1].count(k) && nrq[q - 1].count(k) && !nrq[q].count(k))) continue;
                        bool stayed = true;
                        for (int c = q; c < i; ++c) if (!uni[c].count(k)) stayed = false;
                        kept = stayed;
                    }
                    if (!kept) want = true;
                }
            if (got != want) return 80;
            for (int k : leftBefore) if (!f.left.count(k)) return 81;   // one-way within the census
            S now; for (int k : u) if (n.count(k)) now.insert(k);
            avwait_stall::ft_close(f, now, u);
            if (f.left.size() > u.size()) return 84;
            for (int k : f.left) if (!u.count(k)) return 85;
            for (int k : leftBefore) if (u.count(k) && !f.left.count(k)) return 86;   // kept while it stays missing
            ++ftChecks; ftAdvs += got;
        }
    }
    // [REV3b] randomized inheritance: the cpp-shaped count equals the rule's words, both arms.
    unsigned long long capChecks = 0, capCompletes = 0;
    for (int t = 0; t < 20000; ++t) {
        std::vector<Part> parts; S loaded, capMiss;
        const int np = 1 + rng() % 6;
        for (int i = 0; i < np; ++i) {
            Part p{static_cast<int>(rng() % 5), {}};
            const int nt = rng() % 3; for (int k = 0; k < nt; ++k) p.tex.push_back(100 + static_cast<int>(rng() % 4));
            parts.push_back(p);
        }
        for (int m = 0; m < 5; ++m) { if (rng() % 4 == 0) loaded.insert(m); if (rng() % 3) capMiss.insert(m); }
        for (int k = 100; k < 104; ++k) if (rng() % 6 == 0) capMiss.insert(k);
        for (bool inh : {true, false}) {
            const bool got = capCompleteOf(parts, loaded, capMiss, inh), want = capCompleteRef(parts, loaded, capMiss, inh);
            if (got != want) return 82;
            ++capChecks; capCompletes += got;
        }
    }
    std::printf("PASS cases=6+5w envySelftest=close@%llu (open f1111) texFlicker=close@%llu negctl(optOut)=%s negctl(countsUnchanged)=%s"
                " randomized=%llu stalled=%llu unstall=%llu\n", closeOn, closeTexFlk, closeOff ? "FAIL" : "cap",
                closeNaive ? "FAIL" : "cap", checks, stalls, unstalls);
    std::printf("PASS rev3b R1 W1=no-stall negctl(422a1c07)=stall@f%u | R2 G2A1flicker=stall@f%ld (<NEG cap f1891) negctl(drop,anyLeave)=never"
                " LW=f1320/f1680 | R3 0d848763=stall@f+%ld streamingNeighbour=no-stall | R4 crowded=stall@f+%ld negctl(422a1c07,LW)=stall@f+240"
                " | R5 inherit=capComplete(13 inherited) negctl(off,onLoaded,meshInCapture)=waiting | ftRandom=%llu adv=%llu capRandom=%llu"
                " complete=%llu\n", w1Off, g2First, 240L, crowdFirst * 120, ftChecks, ftAdvs, capChecks, capCompletes);
    return 0;
}
