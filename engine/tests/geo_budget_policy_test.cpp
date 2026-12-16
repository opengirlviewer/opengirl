// [GEOBUDGET] selftest (Duet item 68, 2026-12-12; Rule 1 split 2026-12-13). Pure: no device, no ResourceManager.
// Drives engine/geo_budget_policy.h (the same functions initAtlasBuffers calls) together with atlas_va_policy.h's
// unchanged reserve math: the VA rule on the card classes in the repo's own fixtures (4 GB BoxName 896/149, budget 3648;
// BoxName 2304/384, heap 5955; an 8 GB card 3648/608, heap 8036), its opt-out, the dial case, the address-space
// fallback test, and a sweep (never below master, never above the cap).
// Rule 2 (the index borrow) is PARKED and not in this land, so its decision pieces and tick model are not here
// (they stay on duet/geo-atlas-budget-2026-12-12, 3458e095c).
// It does NOT run the resource_manager.cpp wiring; only legs prove that.
// Build: clang++ -std=c++17 -O1 -I engine engine/tests/geo_budget_policy_test.cpp
#include "atlas_va_policy.h"
#include "geo_budget_policy.h"
#include <cstdio>
#include <random>
#include <stdexcept>
#include <string>
#include <algorithm>

static int g_pass = 0;
static void require(bool b, const std::string& why) {
    if (!b) throw std::runtime_error(why);
    ++g_pass;
}
static constexpr uint64_t MB = 1024ull * 1024ull;
static constexpr uint64_t PAGE = 64ull * 1024ull;
static constexpr double TARGET = 0.90;

static void testVa() {
    using namespace geobudget;
    // repro budget = heap x 900 per mille; target 0.9; masters as atlas_va_policy computes them.
    const uint64_t cap = atlaspolicy::kVaCapBytes;
    auto masterV = [&](uint64_t init, uint64_t floor) { return atlaspolicy::virtualMaxBytes(init, floor); };
    // 4 GB BoxName: heap 4053 -> repro 3647 (the live 3648 within a MB). SMALL: vertex floor 2048, index V rule 640.
    {
        const uint64_t heap = 4053, repro = heap * 900 / 1000 * MB;
        const uint64_t vI = 896 * MB, iI = 149 * MB;
        const uint64_t vM = masterV(vI, 2048 * MB), iM = masterV(iI, atlaspolicy::smallIndexVaFloorBytes(vM));
        require(vM == 2048 * MB && iM == 640 * MB, "4GB masters 2048 / 640");
        VaRule rv, ri;
        const uint64_t v = vaFromBudget(true, true, vM, budgetVaCeilBytes(repro, TARGET, iI), cap, PAGE, &rv);
        const uint64_t i = vaFromBudget(true, true, iM, budgetVaCeilBytes(repro, TARGET, vI), cap, PAGE, &ri);
        std::printf("  4GB  : vertex VA %llu -> %llu MB (%s), index VA %llu -> %llu MB (%s)\n",
            (unsigned long long)(vM / MB), (unsigned long long)(v / MB), vaRuleName(rv),
            (unsigned long long)(iM / MB), (unsigned long long)(i / MB), vaRuleName(ri));
        require(rv == VaRule::Budget && ri == VaRule::Budget, "4GB both raised");
        require(v / MB == 3133 && i / MB == 2386, "4GB vertex 3133 / index 2386 MB (target x 3647 minus the other initial)");
        require(v % PAGE == 0 && i % PAGE == 0, "page-rounded");
        // NEG: opt-out and dial keep master exactly.
        require(vaFromBudget(true, false, vM, 9999 * MB, cap, PAGE, &rv) == vM && rv == VaRule::OptOut, "opt-out = master");
        require(vaFromBudget(false, true, iM, 9999 * MB, cap, PAGE, &ri) == iM && ri == VaRule::Master, "dial = master");
        // address space: a 4 GiB space cannot hold 3133 + 2386 -> caller falls back.
        require(!fitsAddressSpace(v, i, 4096 * MB), "4 GiB sparse space refuses the pair");
        require(fitsAddressSpace(v, i, 1ull << 40), "a 1 TiB space fits");
        require(fitsAddressSpace(v, i, 0), "unknown space (0) = trusted, as master");
    }
    // BoxName 6 GB: heap 5955, derived 2304 / 384, not SMALL -> masters 1.2x.
    {
        const uint64_t repro = 5955ull * 900 / 1000 * MB, vI = 2304 * MB, iI = 384 * MB;
        const uint64_t vM = masterV(vI, 2048 * MB), iM = masterV(iI, 341 * MB);
        VaRule rv, ri;
        const uint64_t v = vaFromBudget(true, true, vM, budgetVaCeilBytes(repro, TARGET, iI), cap, PAGE, &rv);
        const uint64_t i = vaFromBudget(true, true, iM, budgetVaCeilBytes(repro, TARGET, vI), cap, PAGE, &ri);
        std::printf("  6GB  : vertex VA %llu -> %llu MB (%s), index VA %llu -> %llu MB (%s)\n",
            (unsigned long long)(vM / MB), (unsigned long long)(v / MB), vaRuleName(rv),
            (unsigned long long)(iM / MB), (unsigned long long)(i / MB), vaRuleName(ri));
        require(v <= cap && v > vM, "6GB vertex raised, capped");
        require(i / MB == 2519 && i > iM, "6GB index 460 -> 2519 MB");
    }
    // 8 GB: heap 8036, derived 3648 / 608.
    {
        const uint64_t repro = 8036ull * 900 / 1000 * MB, vI = 3648 * MB, iI = 608 * MB;
        const uint64_t vM = masterV(vI, 2048 * MB), iM = masterV(iI, 341 * MB);
        VaRule rv, ri;
        const uint64_t v = vaFromBudget(true, true, vM, budgetVaCeilBytes(repro, TARGET, iI), cap, PAGE, &rv);
        const uint64_t i = vaFromBudget(true, true, iM, budgetVaCeilBytes(repro, TARGET, vI), cap, PAGE, &ri);
        std::printf("  8GB  : vertex VA %llu -> %llu MB (%s), index VA %llu -> %llu MB (%s)\n",
            (unsigned long long)(vM / MB), (unsigned long long)(v / MB), vaRuleName(rv),
            (unsigned long long)(iM / MB), (unsigned long long)(i / MB), vaRuleName(ri));
        require(v == vM && rv == VaRule::Master, "8GB vertex already at the uint32 cap: unchanged");
        require(i > iM, "8GB index raised");
    }
    // Never below master, whatever the ceiling.
    std::mt19937_64 rng(68);
    for (int k = 0; k < 200000; ++k) {
        const uint64_t m = (rng() % 4000 + 1) * MB, c = (rng() % 5000) * MB;
        VaRule r;
        const uint64_t v = vaFromBudget(true, true, m, c, cap, PAGE, &r);
        require(v >= m && v <= std::max<uint64_t>(m, cap), "VA never below master, never above the cap");
        g_pass--;   // count the sweep once below
    }
    ++g_pass;
}

int main() {
    try {
        std::printf("[GEOBUDGET] selftest (Rule 1, VA reserve)\n");
        testVa();
        std::printf("[GEOBUDGET] selftest PASS (%d checks)\n", g_pass);
        return 0;
    } catch (const std::exception& e) {
        std::printf("[GEOBUDGET] selftest FAIL: %s\n", e.what());
        return 1;
    }
}
