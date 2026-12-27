// invbind-refill-selftest: when the pool of inverse bind matrices is emptied (engine/invbind_refill.h).
// Plays whole evenings with a small model of the pool: places are handed out once per mesh and only an emptying gives
// them back, as in VulkanEngine::updateJointSSBO. No Vulkan.
#include "invbind_refill.h"
#include <cstdio>
#include <unordered_set>

static int g_fail = 0;
static void row(const char* name, bool ok) {
    printf("[INVBIND-REFILL] %s: %s\n", ok ? "ok" : "FAIL", name);
    if (!ok) ++g_fail;
}

struct Pool {
    uint32_t cap;
    bool refills;                      // false = the old behaviour
    InvBindRefill rule{};
    std::unordered_set<uint32_t> resident{};
    bool skippedLast = false;
    double now = 0.0;
    uint32_t emptied = 0, skippedFrames = 0, longestSkipRun = 0, skipRun = 0;

    // One frame that draws the meshes [first, first + n).
    void frame(uint32_t first, uint32_t n, bool teleported = false) {
        now += 0.05;
        if (refills && rule.decide(now, (uint32_t)resident.size(), cap, skippedLast, teleported) != InvBindRefill::Why::No) {
            resident.clear();
            ++emptied;
        }
        skippedLast = false;
        for (uint32_t m = first; m < first + n; ++m) {
            if (resident.count(m)) continue;
            if (resident.size() < cap) resident.insert(m); else skippedLast = true;
        }
        skipRun = skippedLast ? skipRun + 1 : 0;
        skippedFrames += skippedLast;
        if (skipRun > longestSkipRun) longestSkipRun = skipRun;
    }
};

int main() {
    // One club all evening: 4,500 meshes in view, one new one per frame.
    {
        Pool old{13189, false}, now{13189, true};
        for (uint32_t f = 0; f < 40000; ++f) { old.frame(f, 4500); now.frame(f, 4500); }
        row("witness: without the rule the pool stays full and every later mesh is skipped", old.skippedFrames > 30000 && old.skippedLast);
        row("one club all evening: a mesh is missing for one frame at most", now.longestSkipRun == 1);
        row("one club all evening: emptied once per 8,689 new meshes, not more", now.emptied == 4);
    }
    // Ten clubs, 4,500 meshes each: emptied at the teleports, nobody is ever skipped.
    {
        Pool p{13189, true};
        for (uint32_t club = 0; club < 10; ++club)
            for (uint32_t f = 0; f < 200; ++f) p.frame(club * 100000, 4500, f == 0 && club > 0);
        row("ten clubs: nothing is ever skipped", p.skippedFrames == 0);
        row("ten clubs: emptied at a teleport only when more than half is used", p.emptied == 4);
    }
    // The view alone nearly fills the pool: no wait per frame.
    {
        Pool p{13189, true};
        for (uint32_t f = 0; f < 12000; ++f) p.frame(f, 12500);       // ten minutes at 20 frames per second
        row("a view of 12,500 meshes: at most one emptying per minute after the first two", p.emptied >= 2 && p.emptied <= 12);
    }
    // The view alone does not fit at all.
    {
        Pool p{13189, true};
        for (uint32_t f = 0; f < 12000; ++f) p.frame(0, 14000);
        row("a view of 14,000 meshes: no refill loop, at most one emptying per minute", p.emptied >= 1 && p.emptied <= 11);
        for (uint32_t f = 0; f < 3; ++f) p.frame(500000, 3000, f == 0);
        row("after that, a teleport to a small place: nothing is skipped", !p.skippedLast);
    }
    // Not full, no teleport: nothing happens.
    {
        InvBindRefill r;
        bool quiet = true;
        for (uint32_t f = 0; f < 1000; ++f) quiet = quiet && r.decide(f * 0.05, 13000, 13189, false, false) == InvBindRefill::Why::No;
        row("not full: never emptied", quiet && r.count == 0);
        row("teleport with half the pool used: left alone", r.decide(60, 6594, 13189, false, true) == InvBindRefill::Why::No);
        r.tight = true; r.lastAt = 60;   // in the middle of a pause
        row("full during the pause: waits", r.decide(61, 13189, 13189, true, false) == InvBindRefill::Why::No);
        row("a frame that never reached the card: emptied at once, also during the pause",
            r.decide(62, 200, 13189, false, false, true) == InvBindRefill::Why::Lost && r.count == 1 && r.measure);
    }
    printf(g_fail ? "INVBIND-REFILL-SELFTEST FAIL (%d)\n" : "INVBIND-REFILL-SELFTEST PASS\n", g_fail);
    return g_fail ? 1 : 0;
}
