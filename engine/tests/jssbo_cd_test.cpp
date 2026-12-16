// jssbo_cd_test.cpp - lane-LB 2026-10-13 (claude-opus-5-5): selftest for engine/jssbo_cd.h ([JSSBO-CD] v1a).
// Header-only, no Vulkan. Exit 0 = every check PASS. PURE ASCII.
//   1. structKeys / laneKey: which fields move which key (firstInstance moves neither).
//   2. LaneCache replay == a fresh full build at a different arena start with shifted firstInstance values
//      (commands byte-equal, groups field-equal), over 200 random batch lists.
//   3. Every refusal (key, layout generation, config, arena cap, spoiled capture, out-of-range template) writes
//      NOTHING and returns false.
//   4. NEGs: wrong-rebase / stale-groups change exactly one command, so a byte compare fires; rot schedule.
#include "../jssbo_cd.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>

namespace {
int g_fail = 0, g_pass = 0;
void check(bool ok, const char* what) {
    if (ok) { ++g_pass; } else { ++g_fail; std::printf("FAIL %s\n", what); }
}

struct Batch {   // the SkinnedDrawBatch fields jssbo_cd.h reads
    uint64_t vertexBuffer = 0, indexBuffer = 0, material = 0;
    uint32_t firstIndex = 0, indexCount = 0;
    int32_t  vertexOffset = 0;
    uint32_t firstInstance = 0, feedIndex = 0;
    bool index32 = false, headClass = false, xmatNotReady = false, xmatOverflow = false;
};
struct Cmd { uint32_t indexCount, instanceCount, firstIndex; int32_t vertexOffset; uint32_t firstInstance; };
struct Group {
    uint64_t vertexBuffer = 0, indexBuffer = 0, material = 0;
    uint32_t firstCommand = 0, commandCount = 0;
    bool index32 = false;
};

uint32_t rnd(uint32_t n) { return static_cast<uint32_t>(std::rand()) % n; }

// Reference full build: the grouping rule of buildIndirectGroupsImpl reduced to what this header replays
// (same buffers + material + index32, command-contiguous). instanceCount 0 for xmatNotReady, overflow skipped.
uint32_t fullBuild(const std::vector<Batch>& b, Cmd* arena, uint32_t start, uint32_t maxCmds,
                   std::vector<Group>& out, jcd::LaneCache<Group>* cap) {
    out.clear();
    uint32_t cur = start;
    for (size_t i = 0; i < b.size(); ++i) {
        if (b[i].xmatOverflow) continue;
        if (cur >= maxCmds) { if (cap) cap->spoil(); break; }
        Cmd c{b[i].indexCount, b[i].xmatNotReady ? 0u : 1u, b[i].firstIndex, b[i].vertexOffset + 7, b[i].firstInstance};
        arena[cur] = c;
        if (cap) cap->captureCmd(c.indexCount, c.instanceCount, c.firstIndex, c.vertexOffset, i);
        if (!out.empty()) {
            Group& p = out.back();
            if (p.vertexBuffer == b[i].vertexBuffer && p.indexBuffer == b[i].indexBuffer &&
                p.material == b[i].material && p.index32 == b[i].index32 && p.firstCommand + p.commandCount == cur) {
                p.commandCount++; cur++; continue;
            }
        }
        Group g; g.vertexBuffer = b[i].vertexBuffer; g.indexBuffer = b[i].indexBuffer; g.material = b[i].material;
        g.firstCommand = cur; g.commandCount = 1; g.index32 = b[i].index32;
        out.push_back(g); cur++;
    }
    return cur - start;
}

std::vector<Batch> randomBatches(size_t n) {
    std::vector<Batch> v(n);
    for (size_t i = 0; i < n; ++i) {
        Batch& b = v[i];
        b.vertexBuffer = 1 + rnd(6); b.indexBuffer = 100 + rnd(6); b.material = 1000 + rnd(4);
        b.firstIndex = rnd(5000); b.indexCount = 3 * (1 + rnd(400)); b.vertexOffset = static_cast<int32_t>(rnd(9000));
        b.firstInstance = 500 + static_cast<uint32_t>(i); b.feedIndex = static_cast<uint32_t>(i);
        b.index32 = rnd(2) != 0; b.headClass = rnd(10) == 0; b.xmatNotReady = rnd(15) == 0; b.xmatOverflow = rnd(20) == 0;
    }
    return v;
}

bool sameGroups(const std::vector<Group>& a, const std::vector<Group>& b) {
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); ++i)
        if (a[i].vertexBuffer != b[i].vertexBuffer || a[i].indexBuffer != b[i].indexBuffer ||
            a[i].material != b[i].material || a[i].firstCommand != b[i].firstCommand ||
            a[i].commandCount != b[i].commandCount || a[i].index32 != b[i].index32) return false;
    return true;
}
}  // namespace

int main() {
    std::srand(20261013);

    // ---- 1. keys
    {
        std::vector<Batch> a = randomBatches(300);
        uint64_t s0, g0, s1, g1;
        jcd::structKeys(a, 400, s0, g0);
        std::vector<Batch> b = a;
        for (auto& x : b) x.firstInstance += 37;   // the static prefix moved
        jcd::structKeys(b, 400, s1, g1);
        check(s0 == s1 && g0 == g1, "keys: firstInstance shift moves neither key");
        jcd::structKeys(a, 401, s1, g1);
        check(s0 != s1 && g0 != g1, "keys: draw-list size moves both");
        struct FieldCase { const char* name; void (*mut)(Batch&); bool sortMoves; };
        const FieldCase cases[] = {
            {"vb",           [](Batch& x) { x.vertexBuffer += 1; }, true},
            {"ib",           [](Batch& x) { x.indexBuffer += 1; }, true},
            {"material",     [](Batch& x) { x.material += 1; }, true},
            {"firstIndex",   [](Batch& x) { x.firstIndex += 3; }, true},
            {"index32",      [](Batch& x) { x.index32 = !x.index32; }, true},
            {"headClass",    [](Batch& x) { x.headClass = !x.headClass; }, true},
            {"feedIndex",    [](Batch& x) { x.feedIndex += 1000; }, true},
            {"indexCount",   [](Batch& x) { x.indexCount += 3; }, false},
            {"vertexOffset", [](Batch& x) { x.vertexOffset += 1; }, false},
            {"xmatNotReady", [](Batch& x) { x.xmatNotReady = !x.xmatNotReady; }, false},
            {"xmatOverflow", [](Batch& x) { x.xmatOverflow = !x.xmatOverflow; }, false},
        };
        for (const FieldCase& fc : cases) {
            std::vector<Batch> m = a; fc.mut(m[rnd(static_cast<uint32_t>(m.size()))]);
            jcd::structKeys(m, 400, s1, g1);
            char msg[96];
            std::snprintf(msg, sizeof msg, "keys: %s moves grpKey", fc.name);           check(g1 != g0, msg);
            std::snprintf(msg, sizeof msg, "keys: %s %s sortKey", fc.name, fc.sortMoves ? "moves" : "keeps");
            check((s1 != s0) == fc.sortMoves, msg);
            check(jcd::laneKey(m) != jcd::laneKey(a), "laneKey moves with the field");
        }
        check(jcd::laneKey(b) == jcd::laneKey(a), "laneKey: firstInstance shift keeps it");
    }

    // ---- 2. replay == fresh full build, 200 random lists
    {
        const uint32_t kMax = 40000;
        std::vector<Cmd> arenaA(kMax), arenaB(kMax), scratch;
        int okCmds = 0, okGroups = 0, okReplay = 0;
        for (int t = 0; t < 200; ++t) {
            std::vector<Batch> b = randomBatches(1 + rnd(900));
            jcd::LaneCache<Group> lc;
            std::vector<Group> g0;
            const uint32_t s0 = rnd(5000);
            lc.beginCapture();
            fullBuild(b, arenaA.data(), s0, kMax, g0, &lc);
            lc.endCapture(g0, s0, 11, 22, 33);
            // next frame: same structure, the prefix moved by d, the arena start moved too
            const uint32_t d = rnd(300);
            for (auto& x : b) x.firstInstance += d;
            const uint32_t s1 = rnd(5000);
            std::vector<Group> gFull, gRep;
            const uint32_t n = fullBuild(b, arenaB.data(), s1, kMax, gFull, nullptr);
            scratch.assign(lc.size(), Cmd{});
            const bool r = lc.replay(11, 22, 33, s1, kMax, b, scratch.data(), gRep);
            okReplay += r ? 1 : 0;
            okCmds   += (r && n == scratch.size() &&
                         (n == 0 || std::memcmp(arenaB.data() + s1, scratch.data(), n * sizeof(Cmd)) == 0)) ? 1 : 0;
            okGroups += (r && sameGroups(gFull, gRep)) ? 1 : 0;
        }
        check(okReplay == 200, "replay: accepted on 200/200 unchanged structures");
        check(okCmds == 200,   "replay: commands byte-equal to a fresh full build (200/200)");
        check(okGroups == 200, "replay: groups field-equal, firstCommand rebased (200/200)");
    }

    // ---- 3. refusals write nothing
    {
        std::vector<Batch> b = randomBatches(500);
        std::vector<Cmd> arena(20000);
        jcd::LaneCache<Group> lc;
        std::vector<Group> g;
        lc.beginCapture(); fullBuild(b, arena.data(), 100, 20000, g, &lc); lc.endCapture(g, 100, 1, 2, 3);
        std::vector<Cmd> dst(lc.size() + 4);
        auto untouched = [&]() {
            for (const Cmd& c : dst) if (c.indexCount != 0xDEADBEEFu) return false;
            return true;
        };
        auto reset = [&]() { for (Cmd& c : dst) c = Cmd{0xDEADBEEFu, 0xDEADBEEFu, 0xDEADBEEFu, 0, 0}; };
        std::vector<Group> out;
        reset(); check(!lc.replay(9, 2, 3, 100, 20000, b, dst.data(), out) && untouched(), "refuse: key");
        reset(); check(!lc.replay(1, 9, 3, 100, 20000, b, dst.data(), out) && untouched(), "refuse: layout generation");
        reset(); check(!lc.replay(1, 2, 9, 100, 20000, b, dst.data(), out) && untouched(), "refuse: lane config");
        reset(); check(!lc.replay(1, 2, 3, 20000 - static_cast<uint32_t>(lc.size()), 20000, b, dst.data(), out) && untouched(),
                       "refuse: start + n reaches the arena cap");
        std::vector<Batch> shortList(b.begin(), b.begin() + 10);
        reset(); check(!lc.replay(1, 2, 3, 100, 20000, shortList, dst.data(), out) && untouched(), "refuse: template outside the list");
        jcd::LaneCache<Group> sp;
        sp.beginCapture(); fullBuild(b, arena.data(), 19900, 20000, g, &sp); sp.endCapture(g, 19900, 1, 2, 3);
        check(!sp.valid, "refuse: a truncated build is never cached");
        reset(); check(!sp.replay(1, 2, 3, 100, 20000, b, dst.data(), out) && untouched(), "refuse: spoiled cache");
        jcd::LaneCache<Group> inv = lc; inv.invalidate();
        reset(); check(!inv.replay(1, 2, 3, 100, 20000, b, dst.data(), out) && untouched(), "refuse: invalidated");
        reset(); check(lc.replay(1, 2, 3, 100, 20000, b, dst.data(), out), "accept: control");
    }

    // ---- 4. NEGs fire on a byte compare; schedule
    {
        std::vector<Batch> b = randomBatches(400);
        std::vector<Cmd> arena(10000);
        jcd::LaneCache<Group> lc;
        std::vector<Group> g, o1, o2;
        lc.beginCapture(); fullBuild(b, arena.data(), 0, 10000, g, &lc); lc.endCapture(g, 0, 1, 2, 3);
        std::vector<Cmd> clean(lc.size()), negR(lc.size()), negI(lc.size());
        lc.replay(1, 2, 3, 0, 10000, b, clean.data(), o1);
        lc.replay(1, 2, 3, 0, 10000, b, negR.data(), o2, 1, 0);
        int diffs = 0;
        for (size_t j = 0; j < clean.size(); ++j) diffs += std::memcmp(&clean[j], &negR[j], sizeof(Cmd)) != 0;
        check(diffs == 1, "NEG wrong-rebase: exactly one command differs");
        lc.replay(1, 2, 3, 0, 10000, b, negI.data(), o2, 0, 1);
        diffs = 0;
        for (size_t j = 0; j < clean.size(); ++j) diffs += std::memcmp(&clean[j], &negI[j], sizeof(Cmd)) != 0;
        check(diffs == 1, "NEG stale-groups: exactly one command differs");
        check(jcd::parseNeg("rot") == -1 && jcd::parseNeg("layout-bump") == jcd::kNegLayoutBump &&
              jcd::parseNeg("stale-perm") == jcd::kNegStalePerm && jcd::parseNeg("bogus") == jcd::kNegNone, "NEG parse");
        int seen[jcd::kNegCount] = {0};
        for (uint64_t f = 0; f < 800; ++f) {
            const int k = jcd::negForFrame(-1, f);
            if (k) seen[k]++;
            if (k && f % 8 != 3) { check(false, "NEG rot: armed off-schedule"); break; }
        }
        check(seen[1] + seen[2] + seen[4] == 100 && seen[1] >= 33 && seen[2] >= 33 && seen[4] >= 33 &&
              seen[3] == 0 && seen[5] == 0, "NEG rot: stale-groups / wrong-rebase / layout-bump scheduled, stale-perm never");
        check(jcd::negForFrame(jcd::kNegWrongRebase, 5) == jcd::kNegWrongRebase, "NEG fixed kind: every frame");
        check(jcd::negForFrame(jcd::kNegStalePerm, 5) == jcd::kNegNone && jcd::stalePermOn(jcd::kNegStalePerm) &&
              jcd::stalePermOn(-1) && !jcd::stalePermOn(jcd::kNegWrongRebase), "NEG stale-perm: eligibility-armed, never scheduled");
    }

    // ---- 5. wouldReplay == replay's own acceptance (NEG layout-bump asks it with the pre-bump generation)
    {
        std::vector<Batch> b = randomBatches(300);
        std::vector<Cmd> arena(8000), dst(8000);
        jcd::LaneCache<Group> lc;
        std::vector<Group> g, out;
        lc.beginCapture(); fullBuild(b, arena.data(), 50, 8000, g, &lc); lc.endCapture(g, 50, 7, 70, 700);
        int agree = 0, total = 0;
        const uint64_t ks[2] = {7, 8}, lgs[2] = {70, 71}, cs[2] = {700, 701};
        const uint32_t starts[3] = {0, 3000, 8000 - static_cast<uint32_t>(lc.size())};
        for (uint64_t k : ks) for (uint64_t l : lgs) for (uint64_t c : cs) for (uint32_t s : starts) {
            const bool w = lc.wouldReplay(k, l, c, s, 8000, b.size());
            const bool r = lc.replay(k, l, c, s, 8000, b, dst.data(), out);
            agree += (w == r) ? 1 : 0; ++total;
        }
        check(agree == total, "wouldReplay agrees with replay on every key / generation / config / start combination");
    }

    std::printf("[JSSBO-CD-SELFTEST] %s pass=%d fail=%d\n", g_fail ? "FAIL" : "PASS", g_pass, g_fail);
    return g_fail ? 1 : 0;
}
