// [ATLAS-VA-SHIPPED] selftest (lane-PUMP 2026-10-17). Pure: no device, no ResourceManager.
// Drives engine/atlas_va_policy.h -- the SAME functions growAtlasIfNeeded and initAtlasBuffers
// call -- through a simulated load on the 4 GB AMD iGPU that sticks at TestVenue (BoxName, master
// 376d316bf; numbers from memory/lanes/MESHPUMP_EVICT_DESK_2026-10-17.md, logs F4F9A0D8 /
// E9144C78 / 26A210EF / 0225C073):
//   derived atlases 896 / 149 MB, shipped 2048 / 341 MB, budget 3648 MB,
//   device use at the stuck state ~57 % (2079 MB) with the 1.2x atlases (1254 MB) resident,
//   so non-atlas use ~825 MB; working set (atlas override, all loaded) ~1373 MB vertex, ~273 MB index.
// The loop below mirrors growAtlasIfNeeded's grow branch (arm at >= 80 % bound pressure, burst
// until under 80 %, at the maximum, or refused). No quarantine/recommit: that branch is unchanged.
// Section 5 (lane-PUMP 2026-10-19, [ATLAS-SMALL]): the small-card class per card class, the H / V rules, their
// opt-outs, and the packet (H 384 + V 640) through the same simulation, with a planted NEG.
//
// Build (BoxName or any box with clang):  clang++ -std=c++17 -O1 -I engine engine/tests/atlas_va_policy_test.cpp -o atlas_va_policy_test.exe
#include "atlas_va_policy.h"
#include "tex_band_policy.h"   // [AVDEMAND] F2 section at the end of main
#include "vram_governor.h"
#include <cmath>
#include <cstdio>
#include <cstring>
#include <stdexcept>
#include <string>
#include <vector>

static void require(bool b, const char* why) { if (!b) throw std::runtime_error(why); }

static constexpr uint64_t MB = 1024ull * 1024ull;
static constexpr uint64_t PAGE = 64ull * 1024ull;   // sparse page on both fixture cards

struct Pool {
    const char* name; bool index;
    uint64_t initial, shipped, demand;   // bytes
    uint64_t committed = 0, maximum = 0;
    uint64_t binds = 0;
};

struct Outcome {
    Pool v, i;
    uint64_t occupiedMax = 0, refusals = 0, binds = 0;
    std::string firstWhy = "none";
    bool invariantOk = true;            // occupied + headroom <= budget and <= gov target after every bind
};

// `derived` false = an explicit size dial / the synthetic test knob (no shipped floor).
// `indexFloor` != 0 = the index atlas's VA floor comes from the [ATLAS-SMALL] V rule instead.
static Outcome simulate(bool featureOn, bool derived, uint64_t budget, uint64_t nonAtlas,
                        uint64_t headroom, uint64_t demandV, uint64_t demandI, int ticks = 400,
                        uint64_t indexFloor = 0) {
    Outcome o{{"Vertex", false, 896 * MB, 2048 * MB, demandV}, {"Index", true, 149 * MB, 341 * MB, demandI}};
    for (Pool* p : {&o.v, &o.i}) {
        p->committed = p->initial;
        const uint64_t vm = atlaspolicy::virtualMaxBytes(p->initial,
            (p->index && indexFloor) ? indexFloor : atlaspolicy::shippedFloorBytes(derived, featureOn, p->shipped));
        p->maximum = (vm / PAGE) * PAGE;                 // SparseAtlasStorage::init rounding
    }
    uint64_t occupied = nonAtlas + o.v.committed + o.i.committed;
    const double target = vramGovTargetPct();
    for (int t = 1; t <= ticks; ++t) {
        // Load ramp: demand arrives over the first half of the run, then holds (a busy place).
        const double ramp = t >= ticks / 2 ? 1.0 : double(t) / double(ticks / 2);
        for (Pool* p : {&o.v, &o.i}) {
            for (;;) {
                const uint64_t want = static_cast<uint64_t>(double(p->demand) * ramp);
                const uint64_t used = want < p->committed ? want : p->committed;   // allocator can't exceed capacity
                if (used * 100 < p->committed * 80) break;
                const uint64_t next = atlaspolicy::growNext(p->committed, p->maximum, PAGE, p->index);
                if (next <= p->committed) break;                                      // at the VA maximum
                const char* why = "ok";
                if (!atlaspolicy::bindWithinBudget(budget, occupied, next - p->committed, headroom, target, &why)) {
                    if (!o.refusals) o.firstWhy = why;
                    ++o.refusals;
                    break;
                }
                occupied += next - p->committed;
                p->committed = next; ++p->binds; ++o.binds;
                if (occupied + headroom > budget ||
                    occupied > static_cast<uint64_t>(double(budget) * target)) o.invariantOk = false;
                if (occupied > o.occupiedMax) o.occupiedMax = occupied;
            }
        }
    }
    return o;
}

static double pressure(const Pool& p) {
    const uint64_t used = p.demand < p.committed ? p.demand : p.committed;
    return double(used) / double(p.committed);
}

static void report(const char* tag, const Outcome& o) {
    std::printf("  %-34s Vertex %4llu->%4llu MB (max %4llu) | Index %3llu->%6.2f MB (max %6.2f) | binds=%llu refusals=%llu first=%s"
                " | pumpP=%.3f (v %.3f i %.3f)\n",
        tag, (unsigned long long)(o.v.initial / MB), (unsigned long long)(o.v.committed / MB),
        (unsigned long long)(o.v.maximum / MB), (unsigned long long)(o.i.initial / MB),
        o.i.committed / double(MB), o.i.maximum / double(MB),
        (unsigned long long)o.binds, (unsigned long long)o.refusals, o.firstWhy.c_str(),
        pressure(o.v) > pressure(o.i) ? pressure(o.v) : pressure(o.i), pressure(o.v), pressure(o.i));
}

int main() {
    try {
        // ---- 1. the VA reserve itself -------------------------------------------------------
        using atlaspolicy::virtualMaxBytes; using atlaspolicy::shippedFloorBytes;
        require(virtualMaxBytes(149 * MB, 0) == 149 * MB + (149 * MB) / 5, "1.2x reserve changed");
        require(((virtualMaxBytes(149 * MB, 0) / PAGE) * PAGE) / double(MB) > 178.7 &&
                ((virtualMaxBytes(149 * MB, 0) / PAGE) * PAGE) / double(MB) < 178.8, "1.2x != the logged 178.75 MB maximum");
        require(virtualMaxBytes(149 * MB, shippedFloorBytes(true, true, 341 * MB)) == 341 * MB, "derived index not raised to shipped");
        require(virtualMaxBytes(896 * MB, shippedFloorBytes(true, true, 2048 * MB)) == 2048 * MB, "derived vertex not raised to shipped");
        require(shippedFloorBytes(true, false, 341 * MB) == 0, "opt-out still floors");
        require(shippedFloorBytes(false, true, 341 * MB) == 0, "explicit dial / test knob floored");
        // 6 GB / 8 GB cards: derived above shipped, so the reserve is exactly the old formula
        // (resource_manager.cpp:2042-2043 @376d316bf: min(UINT32_MAX-65535, size + size/5)).
        const auto oldReserve = [](uint64_t s) { return std::min<uint64_t>(0xFFFFFFFFull - 65535ull, s + s / 5ull); };
        require(virtualMaxBytes(2304 * MB, shippedFloorBytes(true, true, 2048 * MB)) == oldReserve(2304 * MB), "6 GB vertex changed");
        require(virtualMaxBytes(384 * MB, shippedFloorBytes(true, true, 341 * MB)) == oldReserve(384 * MB), "6 GB index changed");
        require(virtualMaxBytes(3648 * MB, shippedFloorBytes(true, true, 2048 * MB)) == oldReserve(3648 * MB), "8 GB vertex changed");
        require(virtualMaxBytes(608 * MB, shippedFloorBytes(true, true, 341 * MB)) == oldReserve(608 * MB), "8 GB index changed");
        // Every size the engine accepts (1..4095 MB): with no floor the new function IS the old formula.
        for (uint64_t s = 1; s <= 4095; ++s) require(virtualMaxBytes(s * MB, 0) == oldReserve(s * MB), "no-floor reserve != old formula");
        // uint32 offset guard holds at the largest size the engine accepts.
        require(virtualMaxBytes(4095 * MB, 0) == atlaspolicy::kVaCapBytes, "uint32 VA guard lost");
        require(virtualMaxBytes(4095 * MB, 8192 * MB) == atlaspolicy::kVaCapBytes, "floor escaped the uint32 VA guard");
        std::puts("ATLAS-VA reserve PASS: 1.2x = 178.75 MB (logged max), derived -> shipped 2048/341, opt-out/dial/test-knob keep 1.2x, 6/8 GB unchanged, uint32 guard");

        // ---- 2. growth under the simulated BoxName TestVenue budget --------------------------------
        const uint64_t budget = 3648 * MB, nonAtlas = 825 * MB;
        const uint64_t headroom = std::max<uint64_t>(512 * MB, budget / 4);    // growAtlasIfNeeded's default
        const uint64_t dV = 1373 * MB, dI = 273 * MB;
        std::puts("ATLAS-VA growth simulation (BoxName 4 GB iGPU, budget 3648 MB, texture headroom 912 MB):");
        const Outcome fix = simulate(true, true, budget, nonAtlas, headroom, dV, dI);
        const Outcome off = simulate(false, true, budget, nonAtlas, headroom, dV, dI);
        report("fix (derived max = shipped)", fix);
        report("opt-out (=0, 1.2x)", off);
        // The opt-out reproduces the logged stuck shape: both pools at the 1.2x maximum, 0 refusals.
        require(off.i.committed == off.i.maximum && off.v.committed == off.v.maximum, "opt-out did not stop at the 1.2x maximum");
        require(off.refusals == 0, "opt-out stopped on budget, not on VA (the logs show 0 refusals)");
        require(pressure(off.i) >= 0.93, "opt-out does not reproduce the paused index atlas");
        // The fix: the index atlas grows past the logged 178.75 MB maximum, through the budget gate.
        require(fix.i.committed / double(MB) > 178.75, "fix: index did not grow past 178.75 MB");
        require(fix.v.committed > off.v.committed, "fix: vertex did not grow past 1.2x");
        require(fix.invariantOk && off.invariantOk, "a bind crossed the texture headroom or the governor target");
        require(fix.occupiedMax + headroom <= budget, "fix: texture headroom not preserved");
        std::printf("  fix: occupiedMax=%llu MB <= budget-headroom=%llu MB; refusals name %s\n",
            (unsigned long long)(fix.occupiedMax / MB), (unsigned long long)((budget - headroom) / MB), fix.firstWhy.c_str());
        require(fix.refusals == 0 || std::strcmp(fix.firstWhy.c_str(), "tex_headroom") == 0, "fix: a refusal that is not tex_headroom");

        // ---- 3. planted NEG: OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB=3000 -----------------------
        const Outcome neg = simulate(true, true, budget, nonAtlas, 3000 * MB, dV, dI);
        report("NEG fix + TEX_HEADROOM_MB=3000", neg);
        require(neg.binds == 0, "NEG: growth bound despite 3000 MB headroom");
        require(neg.refusals > 0 && std::strcmp(neg.firstWhy.c_str(), "tex_headroom") == 0, "NEG: refusal missing or not tex_headroom");
        require(neg.i.committed == 149 * MB && neg.v.committed == 896 * MB, "NEG: an atlas moved off its initial size");
        require(pressure(neg.i) >= 0.93, "NEG: index not paused");
        // Anti-vacuity: the gate the NEG trips is the one the fix arm passed through.
        require(fix.binds > off.binds, "fix arm bound no more than the opt-out (vacuous)");
        std::puts("ATLAS-VA NEG PASS: 3000 MB headroom refuses every bind (tex_headroom), index stays 149 MB and paused");

        // ---- 4. budget sweep: where FIX-1 stops being enough (reported, not asserted) ----------
        std::puts("ATLAS-VA sweep (fix arm; pumpP < 0.930 = the pump reopens; >= 0.930 = still paused, needs the decimator):");
        // 825 = the stuck state (vramP 57 %); 964 = non-atlas use in the A2 C1' override legs once
        // everything had loaded (used 3268 MB minus the 1856+448 MB atlas commit); 1231 = 964 + the
        // ladder GPU arena at its BoxName peak (266.8 MB, lane-QD pix6dm) if the GPU builder were ON.
        for (uint64_t na : {700ull, 825ull, 964ull, 1100ull, 1231ull}) {
            const Outcome s = simulate(true, true, budget, na * MB, headroom, dV, dI);
            char tag[64]; std::snprintf(tag, sizeof tag, "nonAtlas=%4llu MB (vramP0 %2.0f%%)",
                (unsigned long long)na, 100.0 * double(na * MB + 1045 * MB) / double(budget));
            report(tag, s);
            require(s.invariantOk, "sweep: a bind crossed the texture headroom or the governor target");
        }

        // ---- 5. [ATLAS-SMALL] the class, the H / V rules and their opt-outs (PKT prereg 9DCE340C sec 2) ----------
        using atlaspolicy::isSmall;
        const uint32_t SHIP_V = 2048;
        require(isSmall(true, true, 896, SHIP_V), "class: 4 GB (derived 896) not SMALL");
        require(!isSmall(true, true, 2304, SHIP_V), "class: 6 GB (derived 2,304) SMALL");
        require(!isSmall(true, true, 3648, SHIP_V), "class: 8 GB (derived 3,648) SMALL");
        require(!isSmall(true, true, 2048, SHIP_V), "class: derived == shipped (autoscale off) SMALL");
        require(!isSmall(false, true, 896, SHIP_V), "class: a size dial / the test knob left SMALL on");
        require(!isSmall(true, false, 896, SHIP_V), "class: DERIVED_MAX_SHIPPED=0 left SMALL on");
        std::puts("ATLAS-SMALL class PASS: 896 -> SMALL; 2,304 / 3,648 / 2,048 -> not; dial, test knob, DERIVED_MAX_SHIPPED=0 -> not");

        using atlaspolicy::growTexHeadroomMB; using atlaspolicy::TexRule;
        TexRule tr = TexRule::Default;
        const uint64_t govFloor = static_cast<uint64_t>(vramGovTexFloorMB());
        require(govFloor == 384, "H: the governor's texture floor default is not 384 (OPENGIRL_VRAM_TEX_FLOOR_MB set?)");
        require(growTexHeadroomMB(false, 0, true, true, govFloor, &tr) == 384 && tr == TexRule::GovFloor, "H: SMALL headroom != 384");
        require(growTexHeadroomMB(false, 0, true, false, govFloor, &tr) == 0 && tr == TexRule::OptOut, "H: opt-out kept the SMALL rule");
        require(growTexHeadroomMB(false, 0, false, true, govFloor, &tr) == 0 && tr == TexRule::Default, "H: a non-SMALL card changed");
        require(growTexHeadroomMB(true, 3000, true, true, govFloor, &tr) == 3000 && tr == TexRule::Env, "H: explicit env lost to the SMALL rule");
        require(growTexHeadroomMB(true, 0, true, true, govFloor, &tr) == 0 && tr == TexRule::Env, "H: explicit =0 no longer means the default");
        // The 0 sentinel resolves to growAtlasIfNeeded's default: max(512 MB, budget/4) = 912 MB on the BoxName budget.
        require(std::max<uint64_t>(512 * MB, budget / 4) == 912 * MB, "H: the default headroom on 3,648 MB != 912 MB");
        std::puts("ATLAS-SMALL H PASS: SMALL = 384 (gov floor); opt-out / non-SMALL = max(512, budget/4) = 912; explicit env wins (=0 too)");

        using atlaspolicy::indexVaFloorBytes; using atlaspolicy::smallIndexVaFloorBytes; using atlaspolicy::IndexRule;
        IndexRule ir = IndexRule::Shipped;
        const uint64_t vVa4 = virtualMaxBytes(896 * MB, shippedFloorBytes(true, true, 2048 * MB));
        require(vVa4 == 2048 * MB, "V: the 4 GB vertex VA reserve != 2,048");
        require(smallIndexVaFloorBytes(vVa4) == 640 * MB, "V: ceil32(0.3125 x 2,048) != 640");
        require(smallIndexVaFloorBytes(2100 * MB) == 672 * MB, "V: ceil32 did not round 656.25 up to 672");
        require(smallIndexVaFloorBytes(2048 * MB + 1) == 672 * MB, "V: one byte over 2,048 MB did not round up");
        const uint64_t idxFloor = indexVaFloorBytes(true, true, 341 * MB, vVa4, &ir);
        require(idxFloor == 640 * MB && ir == IndexRule::V3125, "V: SMALL index floor != 640");
        require(virtualMaxBytes(149 * MB, idxFloor) == 640 * MB, "V: SMALL index VA reserve != 640");
        const uint64_t idxOff = indexVaFloorBytes(true, false, 341 * MB, vVa4, &ir);
        require(idxOff == 341 * MB && ir == IndexRule::OptOut, "V: opt-out did not restore 341");
        require(virtualMaxBytes(149 * MB, idxOff) == 341 * MB, "V: opt-out index VA reserve != 341 (FIX-1's 2,048 / 341)");
        // Not SMALL: exactly shippedFloorBytes, so 6 GB / 8 GB keep the old reserve and a dial keeps 1.2x.
        require(indexVaFloorBytes(false, true, 341 * MB, virtualMaxBytes(2304 * MB, 2048 * MB), &ir) == 341 * MB &&
                ir == IndexRule::Shipped, "V: a non-SMALL card's floor changed");
        require(virtualMaxBytes(384 * MB, indexVaFloorBytes(false, true, 341 * MB, 2764 * MB, &ir)) == oldReserve(384 * MB), "V: 6 GB index changed");
        require(virtualMaxBytes(608 * MB, indexVaFloorBytes(false, true, 341 * MB, 4377 * MB, &ir)) == oldReserve(608 * MB), "V: 8 GB index changed");
        require(indexVaFloorBytes(false, true, 0, vVa4, &ir) == 0, "V: a dial (no shipped floor) got a floor");
        std::puts("ATLAS-SMALL V PASS: SMALL index VA 640 = ceil32(0.3125 x 2,048); opt-out 341; 6 / 8 GB and dials unchanged");

        // The packet on the simulated BoxName TestVenue load: H + V move the vertex wall FIX-1 stops at, inside every bar.
        const Outcome pkt = simulate(true, true, budget, nonAtlas, 384 * MB, dV, dI, 400, idxFloor);
        report("packet (H 384 + V 640)", pkt);
        require(pkt.invariantOk, "packet: a bind crossed the texture headroom or the governor target");
        require(pkt.i.maximum == 640 * MB, "packet: index VA maximum != 640");
        require(pkt.v.committed > fix.v.committed, "packet: vertex did not grow past FIX-1's stop");
        require(pressure(pkt.v) < 0.93 && pressure(pkt.i) < 0.93, "packet: an atlas still at the pump's 0.93 stop");
        require(pkt.occupiedMax <= static_cast<uint64_t>(double(budget) * vramGovTargetPct()), "packet: over the governor target");
        // Planted NEG: the packet under P1's 3000 MB headroom still refuses every bind.
        const Outcome pktNeg = simulate(true, true, budget, nonAtlas, 3000 * MB, dV, dI, 400, idxFloor);
        require(pktNeg.binds == 0 && std::strcmp(pktNeg.firstWhy.c_str(), "tex_headroom") == 0, "packet NEG: a bind passed 3000 MB headroom");
        std::printf("ATLAS-SMALL packet PASS: vertex %llu -> %llu MB (FIX-1 alone %llu), pumpP %.3f, occupiedMax %llu MB <= target %llu MB; NEG 0 binds\n",
            (unsigned long long)(pkt.v.initial / MB), (unsigned long long)(pkt.v.committed / MB), (unsigned long long)(fix.v.committed / MB),
            pressure(pkt.v) > pressure(pkt.i) ? pressure(pkt.v) : pressure(pkt.i), (unsigned long long)(pkt.occupiedMax / MB),
            (unsigned long long)(static_cast<uint64_t>(double(budget) * vramGovTargetPct()) / MB));

        // ---- [AVDEMAND] F2 (Muddy's fix, lane-GUI 2026-12-20): engine/tex_band_policy.h -------------------------------
        {
            using namespace texband;
            require(bandOf(48.0f * 48.0f) == kB1Far && bandOf(47.9f * 47.9f) == kB2Medium, "F2: the 48 m edge");
            require(bandOf(24.0f * 24.0f) == kB2Medium && bandOf(23.9f * 23.9f) == kB3MedClose, "F2: the 24 m edge");
            require(bandOf(8.0f * 8.0f) == kB3MedClose && bandOf(7.99f * 7.99f) == kNever, "F2: the 8 m edge");
            require(bandOf(1.0e12f) == kNever && bandOf(std::nanf("")) == kNever && bandOf(-1.0f) == kNever,
                    "F2: a texture with no distance key must be NEVER, not FAR");
            require(canDrop(kB1Far, 128, 8) && !canDrop(kB1Far, 64, 7) && !canDrop(kB1Far, 96, 7), "F2: the B1 floor (64)");
            require(canDrop(kB2Medium, 512, 10) && !canDrop(kB2Medium, 256, 9), "F2: the B2 floor (256)");
            require(canDrop(kB3MedClose, 1024, 11) && !canDrop(kB3MedClose, 512, 10), "F2: the B3 floor (512)");
            require(!canDrop(kB1Far, 4096, 1), "F2: a single-mip texture dropped");
            require(!canDrop(kB0, 4096, 13) && !canDrop(kNever, 4096, 13) && !canDrop(kExhausted, 4096, 13),
                    "F2: the banded stage dropped in B0 / NEVER / exhausted");
            require(nextBand(kB0) == kB1Far && nextBand(kB1Far) == kB2Medium && nextBand(kB2Medium) == kB3MedClose &&
                    nextBand(kB3MedClose) == kExhausted && nextBand(kExhausted) == kExhausted, "F2: the band order");
            require(avDemandNow(1, 1) && !avDemandNow(0, 5) && !avDemandNow(3, 0), "F2: the trigger needs BOTH halves");
            Latch l; bool armE = false, relE = false;
            latchStep(l, true, armE, relE);  require(l.armed && armE && !relE, "F2: the latch did not arm");
            latchStep(l, false, armE, relE); latchStep(l, false, armE, relE);
            require(l.armed && !relE, "F2: the latch released before 3 readings");
            latchStep(l, true, armE, relE);  require(l.armed && !armE && l.falseRun == 0, "F2: a demand reading did not reset the run");
            latchStep(l, false, armE, relE); latchStep(l, false, armE, relE); latchStep(l, false, armE, relE);
            require(!l.armed && relE, "F2: the latch did not release after 3 readings");
            require(aimMB(5000.0f, 4800.0f) == 264.0f && aimMB(4000.0f, 4800.0f) == 64.0f && aimMB(4000.0f, 0.0f) == 64.0f,
                    "F2: the aim");

            // One simulated episode, avDemand true on every reading, no op cap / cooling: the drops must come strictly in
            // band order, never below a floor, and never touch NEVER (< 8 m, or no distance key).
            struct T { float dsq; uint32_t dim, mips; };
            auto episode = [](Band (*bo)(float), std::vector<T>& ts, std::vector<uint8_t>& order) {
                BandState s;
                for (int reading = 0; reading < 32 && s.band != kExhausted; ++reading) {
                    uint32_t left = 0;
                    if (s.band >= kB1Far && s.band <= kB3MedClose) {
                        for (auto& t : ts) if (bo(t.dsq) == s.band && canDrop(s.band, t.dim, t.mips)) { t.dim >>= 1; --t.mips; order.push_back(s.band); }
                        for (auto& t : ts) if (bo(t.dsq) == s.band && canDrop(s.band, t.dim, t.mips)) ++left;
                    }
                    afterReading(s, left);
                }
                return s.band;
            };
            auto scene = [] { return std::vector<T>{{5.0f * 5.0f, 2048, 12}, {1.0e12f, 2048, 12}, {16.0f * 16.0f, 2048, 12},
                                                    {30.0f * 30.0f, 1024, 11}, {100.0f * 100.0f, 1024, 11}}; };
            std::vector<T> ts = scene(); std::vector<uint8_t> order;
            require(episode(&bandOf, ts, order) == kExhausted, "F2 sim: the bands never ran out");
            for (size_t k = 1; k < order.size(); ++k) require(order[k - 1] <= order[k], "F2 sim: a band shed out of order");
            require(order.size() == 6 && order.front() == kB1Far && order.back() == kB3MedClose, "F2 sim: unexpected drop sequence");
            require(ts[0].dim == 2048 && ts[1].dim == 2048, "F2 sim: NEVER (< 8 m / no distance key) was dropped");
            require(ts[2].dim >= 512 && ts[3].dim >= 256 && ts[4].dim >= 64, "F2 sim: a texture went below its band floor");
            // Planted NEG: a bandOf that files a no-key texture as FAR must be caught by the same NEVER check.
            std::vector<T> tn = scene(); std::vector<uint8_t> on;
            episode(+[](float d) -> Band { return d >= kNoDistSq ? kB1Far : bandOf(d); }, tn, on);
            require(tn[1].dim != 2048, "F2 NEG: the broken bandOf did not touch the no-key texture (the NEVER check is blind)");
            std::printf("AVDEMAND F2 PASS: edges 8/24/48 m, floors 64/256/512, no key = NEVER, latch 3, %zu drops in band order;"
                        " NEG (no key as FAR) caught\n", order.size());
        }
        std::puts("ATLAS-VA-POLICY TEST PASS");
        return 0;
    } catch (const std::exception& e) {
        std::fprintf(stderr, "ATLAS-VA-POLICY TEST FAIL: %s\n", e.what());
        return 1;
    }
}
