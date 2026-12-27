/* head_guard_locality_selftest.cpp — is the head-guard plan avatar-local? No viewer, no GPU, no recordings.
 *
 * Runs the plan the viewer runs (engine/head_guard_plan.h: hgp::buildPlan, hgp::readyDowngrade, hgp::beardStates)
 * over constructed crowds through a synthetic environment in which every live read of a record comes from that
 * record alone (as the viewer's reads do: its own scene object and parent chain, its own mesh, its own palette).
 * For every avatar A it checks:  plan(whole crowd) restricted to A  ==  plan(A's records alone)
 *   on: action (after the graph-ready downgrade), RETAIN fallback material, the pair (mapped back to A's records),
 *   the system-bake candidate flag, the early-ON list (A's subsequence, in order), the mesh-head notes, the beard
 *   state. And for random unions D of avatars: plan(D's records) restricted to each A in D == the same.
 * An avatar with no contributor must come out all RAW / fallback 0 / unpaired.
 *
 * Crowds: random; CLONES (every avatar an identical copy: equal deltas everywhere, cross-avatar slots identical);
 * SHARED-OBJ (the same objectLIDs reused in different avatars, which the viewer cannot produce: ties across
 * avatars); BIG (60 avatars x 10 head records, thousands of edges: std::sort's introsort path); DUP-OBJ (two head
 * records of ONE avatar share an objectLID: the stated precondition is violated; these crowds are reported, and the
 * checker must say which ones broke locality).
 * Arms: POS (must hold on every precondition-satisfying crowd, with pairs / SUPPRESS / SYSTEM_SUPPRESS / early-ON /
 * notes all > 0 as the witness); MOCK-crowdread (a describe that reads another record's transform) and
 * MOCK-crowdshelter (a shelter verdict that reads the whole input): each must make the check FAIL.
 *
 * Build: g++ -std=c++17 -O2 -Wall -Wextra -I engine engine/tests/head_guard_locality_selftest.cpp -o hg_locality
 */
#include "head_guard_plan.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <random>
#include <set>
#include <string>
#include <vector>

namespace {

struct TRec {
    uint32_t avatarLID = 0, objectLID = 0;
    uint8_t headPredicateHidden = 0, headClass = 0;
    /* what the live environment reads for this record (its own object, mesh, palette, graph range) */
    bool describable = false;
    uint32_t rootLID = 0, parentLID = 0, lodFaces = 0;
    float pos[3] = {}, rot[4] = {0, 0, 0, 1}, scale[3] = {1, 1, 1};
    bool visible = false, ready = false, graphReady = false;
    bool sysCand = false, meshHead = false;
    uint64_t fallback = 0;
};

enum class Mock { NONE, CROWDREAD, CROWDSHELTER };

struct TEnv {
    Mock mock = Mock::NONE;
    const std::set<uint32_t>* sheltered = nullptr;   /* avatars whose shelter holds a mesh head (live, per avatar) */
    std::vector<std::pair<uint32_t, uint32_t>> notes;
    const TRec* base = nullptr; size_t baseN = 0;
    bool guardOn() const { return true; }
    bool systemOn() const { return true; }
    bool pair2On() const { return true; }
    bool meshHeadPresent(const TRec& r) const { return r.meshHead; }
    void noteMeshHead(const TRec& r) { notes.emplace_back(r.avatarLID, r.objectLID); }
    bool systemBakeCandidate(const TRec& r) const { return r.sysCand; }
    uint64_t fallbackFor(const TRec& r) const { return r.fallback; }
    bool shelteredMeshHead(uint32_t av) const {
        if (mock == Mock::CROWDSHELTER) {   /* broken: the verdict reads the whole input, not this avatar */
            for (size_t i = 0; i < baseN; ++i) if (base[i].meshHead) return true;
            return false;
        }
        return sheltered && sheltered->count(av) != 0;
    }
    void describe(const TRec* in, const std::vector<size_t>& cands, std::vector<HeadGuardNode>& nodes) {
        for (size_t i : cands) {
            const TRec& r = in[i];
            if (r.objectLID == 0 || !r.headClass || !r.describable) continue;
            HeadGuardNode nd;
            nd.inputIndex = i; nd.avatarLID = r.avatarLID; nd.rootLID = r.rootLID; nd.parentLID = r.parentLID;
            nd.lodFaces = r.lodFaces;
            const TRec& src = (mock == Mock::CROWDREAD) ? in[(i + 1) % baseN] : r;   /* broken: the next record's transform */
            std::memcpy(nd.pos, src.pos, sizeof nd.pos); std::memcpy(nd.rot, src.rot, sizeof nd.rot);
            std::memcpy(nd.scale, src.scale, sizeof nd.scale);
            nd.hidden = r.headPredicateHidden != 0;
            nd.visible = !nd.hidden && r.visible;
            nd.ready = nd.visible && r.ready;
            nodes.push_back(nd);
        }
    }
    void phase(int, size_t) {}
};

struct Result {
    HeadGuardPlan plan;
    std::vector<std::pair<uint32_t, uint32_t>> notes;
    std::unordered_map<uint32_t, uint32_t> beard;
};

static Result runPlan(const std::vector<TRec>& v, Mock mock, const std::set<uint32_t>& sheltered) {
    TEnv env; env.mock = mock; env.sheltered = &sheltered; env.base = v.data(); env.baseN = v.size();
    Result r;
    r.plan = hgp::buildPlan(v.data(), v.size(), env);
    r.notes = env.notes;
    if (r.plan.active) {
        hgp::readyDowngrade(r.plan, v.data(), v.size(), [](const TRec& on) { return on.graphReady; });
        hgp::beardStates(r.plan, v.data(), v.size(), r.beard);
    }
    return r;
}

struct Stats {
    uint64_t crowds = 0, avatarsChecked = 0, subsetChecks = 0, mism = 0, precondSkipped = 0;
    uint64_t suppress = 0, retain = 0, sysSuppress = 0, pairs = 0, earlyOn = 0, notes = 0, beard = 0, quietAv = 0;
    uint64_t dupCrowds = 0, dupBroken = 0, crossOrderDiff = 0;
    std::string firstWhat;
};

/* compare plan(sub) with plan(full) on the records of avatar av. idxFull / idxSub: the av records' positions. */
static bool sameOnAvatar(const std::vector<TRec>& full, const Result& F, const std::vector<size_t>& idxFull,
                         const std::vector<TRec>& sub, const Result& S, const std::vector<size_t>& idxSub,
                         uint32_t av, std::string& what) {
    (void)full; (void)sub;
    std::map<size_t, size_t> f2l, s2l;
    for (size_t k = 0; k < idxFull.size(); ++k) f2l[idxFull[k]] = k;
    for (size_t k = 0; k < idxSub.size(); ++k) s2l[idxSub[k]] = k;
    auto act = [](const Result& R, size_t i) { return R.plan.active ? R.plan.action[i] : (uint8_t)HEADGUARD_RAW; };
    auto fb = [](const Result& R, size_t i) { return R.plan.active ? R.plan.fallbackMaterial[i] : (uint64_t)0; };
    auto sc = [](const Result& R, size_t i) { return R.plan.active ? R.plan.systemBakeCandidate[i] : (uint8_t)0; };
    auto pair = [](const Result& R, size_t i, const std::map<size_t, size_t>& m) -> int64_t {
        if (!R.plan.active || R.plan.pairInput[i] < 0) return -1;
        auto it = m.find((size_t)R.plan.pairInput[i]);
        return it == m.end() ? -2 : (int64_t)it->second;   /* -2: paired with another avatar's record */
    };
    for (size_t k = 0; k < idxFull.size(); ++k) {
        const size_t i = idxFull[k], j = idxSub[k];
        if (act(F, i) != act(S, j)) { what = "action"; return false; }
        if (fb(F, i) != fb(S, j)) { what = "fallback"; return false; }
        if (sc(F, i) != sc(S, j)) { what = "sysCand"; return false; }
        if (pair(F, i, f2l) != pair(S, j, s2l)) { what = "pair"; return false; }
        if (pair(F, i, f2l) == -2) { what = "cross-avatar pair"; return false; }
    }
    std::vector<size_t> eF, eS;
    for (size_t i : F.plan.earlyOn) { auto it = f2l.find(i); if (it != f2l.end()) eF.push_back(it->second); }
    for (size_t i : S.plan.earlyOn) { auto it = s2l.find(i); if (it != s2l.end()) eS.push_back(it->second); }
    if (eF != eS) { what = "earlyOn"; return false; }
    std::vector<std::pair<uint32_t, uint32_t>> nF, nS;
    for (auto& n : F.notes) if (n.first == av) nF.push_back(n);
    for (auto& n : S.notes) if (n.first == av) nS.push_back(n);
    if (nF != nS) { what = "notes"; return false; }
    auto bF = F.beard.find(av), bS = S.beard.find(av);
    const uint32_t vF = bF == F.beard.end() ? 0 : bF->second, vS = bS == S.beard.end() ? 0 : bS->second;
    if (vF != vS) { what = "beard"; return false; }
    return true;
}

enum Kind { K_RANDOM, K_CLONES, K_SHARED, K_BIG, K_DUP, K_N };
static const char* kindName(int k) { static const char* n[] = { "random", "clones", "shared-obj", "big", "dup-obj" }; return n[k]; }

struct Gen {
    std::mt19937_64 rng;
    explicit Gen(uint64_t s) : rng(s) {}
    uint32_t rnd(uint32_t n) { return (uint32_t)(rng() % n); }
    bool chance(double p) { return std::uniform_real_distribution<double>(0, 1)(rng) < p; }
    float jit() { return (float)((int)rnd(5) - 2) * 0.002f; }

    /* one avatar's records. slots: a few (root, parent, lodFaces) triples so hidden / visible twins line up. */
    void avatar(std::vector<TRec>& out, uint32_t av, uint32_t& nextObj, int nRec, bool cloneShape, uint64_t cloneSeed) {
        std::mt19937_64 save = rng;
        if (cloneShape) rng.seed(cloneSeed);
        for (int k = 0; k < nRec; ++k) {
            TRec r;
            r.avatarLID = av; r.objectLID = nextObj++;
            r.headClass = chance(0.75) ? 1 : 0;
            r.headPredicateHidden = chance(0.3) ? 1 : 0;
            r.describable = chance(0.9);
            const uint32_t slot = rnd(3);
            r.rootLID = 500 + slot; r.parentLID = 900 + slot; r.lodFaces = 4 + slot;
            const float b = (float)slot;
            r.pos[0] = b + jit(); r.pos[1] = 1 + jit(); r.pos[2] = 2;
            if (chance(0.2)) { r.rot[0] = 0.05f; r.rot[3] = 0.9987f; }   /* a rotated twin: only pass 2 can pair it */
            r.visible = !r.headPredicateHidden && chance(0.85);
            r.ready = chance(0.75);
            r.graphReady = chance(0.8);
            r.sysCand = !r.headPredicateHidden && chance(0.12);
            r.meshHead = !r.headPredicateHidden && chance(0.2);
            r.fallback = chance(0.15) ? 0 : 0xFA000 + rnd(4);
            out.push_back(r);
        }
        if (cloneShape) rng = save;
    }
    std::vector<TRec> crowd(int kind, std::set<uint32_t>& sheltered) {
        std::vector<TRec> v;
        uint32_t nextObj = 1u << 20;
        const int nAv = kind == K_BIG ? 60 : 1 + (int)rnd(30);
        const uint64_t cloneSeed = rng();
        for (int a = 0; a < nAv; ++a) {
            const uint32_t av = 1000 + (uint32_t)a * 7;
            const int nRec = kind == K_BIG ? 10 : (int)rnd(13);
            if (kind == K_SHARED) { uint32_t shared = 1u << 20; avatar(v, av, shared, nRec, false, 0); }
            else avatar(v, av, nextObj, nRec, kind == K_CLONES || kind == K_BIG, cloneSeed);
            if (chance(0.2)) sheltered.insert(av);
        }
        if (kind == K_BIG)   /* identical transforms everywhere: every delta 0, thousands of tied deltas */
            for (TRec& r : v) { r.pos[0] = (float)(r.rootLID - 500); r.pos[1] = 1; r.rot[0] = 0; r.rot[3] = 1; }
        if (kind == K_DUP && !v.empty()) {
            /* one avatar gets two hidden and two visible head records that share objectLIDs pairwise, all tied */
            const uint32_t av = v[rnd((uint32_t)v.size())].avatarLID;
            const uint32_t oOff = nextObj++, oOn = nextObj++;
            for (int k = 0; k < 4; ++k) {
                TRec r; r.avatarLID = av; r.headClass = 1; r.describable = true;
                r.rootLID = 777; r.parentLID = 778; r.lodFaces = 9;
                r.headPredicateHidden = k < 2 ? 1 : 0; r.visible = k >= 2; r.ready = (k == 3); r.graphReady = true;
                r.objectLID = k < 2 ? oOff : oOn; r.fallback = 0xFB0 + k;
                v.insert(v.begin() + rnd((uint32_t)v.size() + 1), r);
            }
            /* plenty of other zero-delta edges so the sort takes its introsort path */
            for (int a = 0; a < 20; ++a)
                for (int k = 0; k < 2; ++k) {
                    TRec r; r.avatarLID = 50000 + a; r.objectLID = nextObj++; r.headClass = 1; r.describable = true;
                    r.rootLID = 1; r.parentLID = 2; r.lodFaces = 3; r.headPredicateHidden = k == 0; r.visible = k == 1;
                    r.ready = true; r.graphReady = true;
                    v.insert(v.begin() + rnd((uint32_t)v.size() + 1), r);
                }
        }
        return v;
    }
};

static void checkCrowd(const std::vector<TRec>& v, const std::set<uint32_t>& sheltered, Mock mock, Gen& g,
                       int kind, Stats& st) {
    ++st.crowds;
    const bool precond = hgp::headObjectsUnique(v.data(), v.size());
    if (kind == K_DUP) ++st.dupCrowds;
    const Result F = runPlan(v, mock, sheltered);
    if (F.plan.active)
        for (size_t i = 0; i < v.size(); ++i) {
            const uint8_t a = F.plan.action[i];
            st.suppress += a == HEADGUARD_SUPPRESS; st.retain += a == HEADGUARD_RETAIN;
            st.sysSuppress += a == HEADGUARD_SYSTEM_SUPPRESS; st.pairs += F.plan.pairInput[i] >= 0;
        }
    st.earlyOn += F.plan.earlyOn.size(); st.notes += F.notes.size(); st.beard += F.beard.size();
    std::map<uint32_t, std::vector<size_t>> byAv;
    for (size_t i = 0; i < v.size(); ++i) byAv[v[i].avatarLID].push_back(i);
    bool crowdBroken = false;
    /* every avatar alone */
    for (const auto& kv : byAv) {
        std::vector<TRec> alone; std::vector<size_t> idxAlone;
        for (size_t i : kv.second) { idxAlone.push_back(alone.size()); alone.push_back(v[i]); }
        const Result A = runPlan(alone, mock, sheltered);
        ++st.avatarsChecked;
        bool contrib = false;
        for (const TRec& r : alone) contrib |= r.headPredicateHidden || r.sysCand;
        std::string what;
        bool ok = sameOnAvatar(v, F, kv.second, alone, A, idxAlone, kv.first, what);
        if (ok && !contrib) {   /* no contributor: all RAW / 0 / unpaired in the crowd plan */
            ++st.quietAv;
            for (size_t i : kv.second)
                if (F.plan.active && (F.plan.action[i] != HEADGUARD_RAW || F.plan.fallbackMaterial[i] != 0
                                      || F.plan.pairInput[i] != -1)) { ok = false; what = "quiet avatar not RAW"; }
        }
        if (!ok) {
            crowdBroken = true;
            if (!precond) continue;   /* reported below; the precondition excludes it */
            ++st.mism;
            if (st.firstWhat.empty()) st.firstWhat = std::string(kindName(kind)) + ": " + what;
        }
    }
    /* random unions D of avatars (what the per-avatar patch plans over) */
    for (int t = 0; t < 3 && byAv.size() > 1; ++t) {
        std::set<uint32_t> D;
        for (const auto& kv : byAv) if (g.chance(0.4)) D.insert(kv.first);
        std::vector<TRec> sub; std::map<uint32_t, std::vector<size_t>> subIdx;
        for (size_t i = 0; i < v.size(); ++i)
            if (D.count(v[i].avatarLID)) { subIdx[v[i].avatarLID].push_back(sub.size()); sub.push_back(v[i]); }
        const Result S = runPlan(sub, mock, sheltered);
        for (uint32_t av : D) {
            ++st.subsetChecks;
            std::string what;
            if (!sameOnAvatar(v, F, byAv[av], sub, S, subIdx[av], av, what)) {
                crowdBroken = true;
                if (!precond) continue;
                ++st.mism;
                if (st.firstWhat.empty()) st.firstWhat = std::string(kindName(kind)) + ": subset " + what;
            }
        }
        /* cross-avatar order of the early-ON list (informational: units of different avatars commute) */
        std::vector<std::pair<uint32_t, uint32_t>> oF, oS;
        for (size_t i : F.plan.earlyOn) if (D.count(v[i].avatarLID)) oF.emplace_back(v[i].avatarLID, v[i].objectLID);
        for (size_t i : S.plan.earlyOn) oS.emplace_back(sub[i].avatarLID, sub[i].objectLID);
        if (oF != oS) ++st.crossOrderDiff;
    }
    if (!precond) { ++st.precondSkipped; if (crowdBroken) ++st.dupBroken; }
}

static bool runArm(Mock mock, int crowdsPerKind, Stats& st) {
    for (int kind = 0; kind < K_N; ++kind)
        for (int c = 0; c < crowdsPerKind; ++c) {
            Gen g(0x4847ull * 1000003ull + (uint64_t)c * 7919ull + (uint64_t)kind * 104729ull);
            std::set<uint32_t> sheltered;
            const std::vector<TRec> v = g.crowd(kind, sheltered);
            checkCrowd(v, sheltered, mock, g, kind, st);
        }
    return st.mism == 0;
}

/* bench (not a check): the plan over a whole crowd vs per-avatar plans over the contributor avatars only, each on a
 * copy of that avatar's relevant records padded to the viewer's record size. Synthetic, this box only. */
struct BigRec : TRec { uint8_t payload[1400]; };
static void bench() {
    for (int nAv : { 30, 70, 120 }) {
        for (double contribFrac : { 0.1, 0.3, 0.6 }) {
            Gen g(0xBE7Cull + (uint64_t)nAv);
            std::vector<BigRec> crowd;
            std::set<uint32_t> sheltered;
            std::vector<uint32_t> contribAv;
            uint32_t nextObj = 1u << 20;
            for (int a = 0; a < nAv; ++a) {
                const uint32_t av = 1000 + (uint32_t)a;
                std::vector<TRec> v;
                g.avatar(v, av, nextObj, 100, false, 0);   /* ~100 units per avatar, as the viewer's crowds */
                const bool contrib = g.chance(contribFrac);
                for (TRec& r : v) {
                    if (!contrib) { r.headPredicateHidden = 0; r.sysCand = 0; r.visible = true; }
                    if (!r.headClass && !r.headPredicateHidden && !r.sysCand && !r.meshHead) r.describable = false;
                    BigRec b; static_cast<TRec&>(b) = r; std::memset(b.payload, 0, sizeof b.payload);
                    crowd.push_back(b);
                }
                if (contrib) contribAv.push_back(av);
            }
            const int reps = 30;
            TEnv env; env.sheltered = &sheltered;
            auto t0 = std::chrono::steady_clock::now();
            size_t sink = 0;
            for (int k = 0; k < reps; ++k) {
                env.notes.clear();
                HeadGuardPlan p = hgp::buildPlan(crowd.data(), crowd.size(), env);
                sink += p.earlyOn.size();
            }
            auto t1 = std::chrono::steady_clock::now();
            /* the viewer has each kept avatar's units at hand (grouped once from the kept list): pre-group here too */
            std::map<uint32_t, std::vector<size_t>> rel;
            for (size_t i = 0; i < crowd.size(); ++i) {
                const BigRec& r = crowd[i];
                if (r.headClass || r.headPredicateHidden || r.sysCand || r.meshHead) rel[r.avatarLID].push_back(i);
            }
            std::vector<BigRec> scratch;
            auto t2 = std::chrono::steady_clock::now();
            for (int k = 0; k < reps; ++k) {
                for (uint32_t av : contribAv) {
                    scratch.clear();
                    for (size_t i : rel[av]) scratch.push_back(crowd[i]);
                    env.notes.clear();
                    HeadGuardPlan p = hgp::buildPlan(scratch.data(), scratch.size(), env);
                    sink += p.earlyOn.size();
                }
            }
            auto t3 = std::chrono::steady_clock::now();
            const double crowdMs = std::chrono::duration<double, std::milli>(t1 - t0).count() / reps;
            const double perAvMs = std::chrono::duration<double, std::milli>(t3 - t2).count() / reps;
            std::printf("[HG-BENCH] synthetic, this Linux box: avatars=%d units=%zu contribAv=%zu | crowd plan %.3f ms | "
                        "per-avatar re-checks (copy + plan) %.3f ms total, %.4f ms per contributor avatar (sink %zu)\n",
                        nAv, crowd.size(), contribAv.size(), crowdMs, perAvMs,
                        contribAv.empty() ? 0.0 : perAvMs / (double)contribAv.size(), sink % 7);
        }
    }
}

}   /* namespace */

int main(int argc, char** argv) {
    const int n = argc > 1 ? std::atoi(argv[1]) : 400;
    if (argc > 1 && std::strcmp(argv[1], "bench") == 0) { bench(); return 0; }
    int failures = 0;
    /* unit checks of the precondition helper */
    {
        std::vector<TRec> v(3);
        v[0].avatarLID = 1; v[0].objectLID = 5; v[0].headClass = 1;
        v[1].avatarLID = 2; v[1].objectLID = 5; v[1].headClass = 1;   /* same obj, other avatar: allowed */
        v[2].avatarLID = 1; v[2].objectLID = 6; v[2].headClass = 1;
        const bool okA = hgp::headObjectsUnique(v.data(), v.size());
        v[2].objectLID = 5;
        const bool okB = !hgp::headObjectsUnique(v.data(), v.size());
        v[2].headClass = 0;   /* not a head record: cannot become a node */
        const bool okC = hgp::headObjectsUnique(v.data(), v.size());
        std::printf("[HG-LOCALITY] unit precondition checks: %s\n", (okA && okB && okC) ? "PASS" : "FAIL");
        if (!(okA && okB && okC)) ++failures;
    }
    struct ArmDef { const char* name; Mock mock; };
    const ArmDef arms[] = { { "POS", Mock::NONE }, { "MOCK-crowdread", Mock::CROWDREAD }, { "MOCK-crowdshelter", Mock::CROWDSHELTER } };
    for (const ArmDef& a : arms) {
        Stats st;
        const bool held = runArm(a.mock, n, st);
        const bool witness = st.suppress > 0 && st.sysSuppress > 0 && st.pairs > 0 && st.earlyOn > 0 && st.notes > 0
                          && st.beard > 0 && st.retain > 0 && st.quietAv > 0;
        bool pass;
        if (a.mock == Mock::NONE) pass = held && witness;
        else pass = !held;
        std::printf("[HG-LOCALITY] arm=%-17s crowds=%llu avatars=%llu subsetChecks=%llu mism=%llu | suppress=%llu retain=%llu "
                    "sysSuppress=%llu pairs=%llu earlyOn=%llu notes=%llu beard=%llu quietAv=%llu | precondViolated=%llu "
                    "(of which broke locality: %llu) crossAvatarEarlyOnOrderDiff=%llu -> %s%s%s\n",
                    a.name, (unsigned long long)st.crowds, (unsigned long long)st.avatarsChecked,
                    (unsigned long long)st.subsetChecks, (unsigned long long)st.mism, (unsigned long long)st.suppress,
                    (unsigned long long)st.retain, (unsigned long long)st.sysSuppress, (unsigned long long)st.pairs,
                    (unsigned long long)st.earlyOn, (unsigned long long)st.notes, (unsigned long long)st.beard,
                    (unsigned long long)st.quietAv, (unsigned long long)st.precondSkipped, (unsigned long long)st.dupBroken,
                    (unsigned long long)st.crossOrderDiff,
                    a.mock == Mock::NONE ? (pass ? "PASS (avatar-local)" : "FAIL") : (pass ? "CAUGHT (expected)" : "NOT CAUGHT (selftest FAIL)"),
                    st.firstWhat.empty() ? "" : " | first: ", st.firstWhat.c_str());
        if (!pass) ++failures;
    }
    std::printf("[HG-LOCALITY] %s\n", failures ? "FAIL" : "PASS");
    return failures ? 1 : 0;
}
