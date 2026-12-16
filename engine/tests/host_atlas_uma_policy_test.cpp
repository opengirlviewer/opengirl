// [UMA-DEVTYPE] selftest (lane-ALPHA 2026-10-29). Pure: no device, no Vulkan headers.
// Drives engine/host_atlas_uma_policy.h -- the SAME decide() hostAtlasDetectUmaMemoryType calls -- over:
//   1 BoxName RTX 2060 shape, MEASURED: heaps + all 6 types from the master leg stdout
//     C:\LocalDir\lanealpha_e1nv3\E1nv3\_leg_E1nv3.stdout.txt:191-202 (pin bcae68f8, 10-28), whose class line
//     reads "NO eligible ... Path=DISCRETE_SEPARATE". Master: DISCRETE. Must stay DISCRETE.
//   2 resizable-BAR discrete card (8 GB VRAM heap is DEVICE_LOCAL+HOST_VISIBLE). Master: UMA (the bug).
//     New: DISCRETE, devTypeRefused.
//   3 BoxName Radeon 680M shape, MEASURED (memory/session_42_s4_amd_p2_memorytype_enumeration.md:27-47):
//     integrated, the only DL+HV types on a 0.25 GB heap. Master: DISCRETE. Must stay DISCRETE.
//   4 integrated GPU whose DL+HV type sits on a large shared heap. Master: UMA. Must stay UMA.
//   5 non-integrated, non-discrete types (virtual = 3, CPU = 4, other = 0) with an eligible heap: DISCRETE.
// Then a randomized sweep (own SplitMix64) checking the properties below, and two MUTANTS that the case table
// must reject (the NEGCTL: proof that the cases discriminate):
//   M1 "integrated only, no size test" (the first-draft rule; it picks BoxName's 0.25 GB heap -> case 3 fails);
//   M2 master's size-only rule (case 2 / case 5 fail).
// Properties: P1 devTypeOn=false == master exactly; P2 integrated devices == master exactly; P3 new UMA implies
// master UMA (the rule only ever NARROWS); P4 a UMA answer names a DL+HV type on a heap >= 2 GB of the reported
// size; P5 non-integrated devices are never UMA.
//
// Build (BoxName or any box with clang):
//   clang++ -std=c++17 -O1 -I engine engine/tests/host_atlas_uma_policy_test.cpp -o host_atlas_uma_policy_test.exe
#include "host_atlas_uma_policy.h"
#include <cstdio>
#include <vector>

using umapolicy::MemType;
using umapolicy::Decision;

static constexpr uint64_t GB = 1024ull * 1024ull * 1024ull;
static constexpr uint32_t DL = umapolicy::kDeviceLocalBit, HV = umapolicy::kHostVisibleBit;
static constexpr uint32_t HC = 0x4u, HCACHED = 0x8u, AMDX = 0xc0u;   // HOST_COHERENT, HOST_CACHED, AMD extension bits
static constexpr uint32_t T_OTHER = 0, T_INTEGRATED = 1, T_DISCRETE = 2, T_VIRTUAL = 3, T_CPU = 4;

struct Card {
    const char* name;
    std::vector<MemType> types;
    std::vector<uint64_t> heaps;
    uint32_t deviceType;
    bool masterUma, newUma;   // expected answers
};

static uint64_t gbf(double g) { return static_cast<uint64_t>(g * static_cast<double>(GB)); }

static std::vector<Card> cards() {
    std::vector<Card> c;
    c.push_back({"1 BoxName RTX 2060 (measured)",
                 {{0u, 1}, {DL, 0}, {DL, 0}, {HV | HC, 1}, {HV | HC | HCACHED, 1}, {DL | HV | HC, 2}},
                 {gbf(5.82), gbf(15.93), gbf(0.21)}, T_DISCRETE, false, false});
    c.push_back({"2 resizable-BAR discrete 8 GB",
                 {{DL, 0}, {DL | HV | HC, 0}, {HV | HC, 1}, {HV | HC | HCACHED, 1}},
                 {gbf(7.84), gbf(31.9)}, T_DISCRETE, true, false});
    // The 680M's 16 types VERBATIM (flags, heap) from memory/session_42_s4_amd_p2_memorytype_enumeration.md:30-45;
    // heaps :27-29 (22.08 GB DEVICE_LOCAL, 11.04 GB host, 0.25 GB DEVICE_LOCAL). The AMD extension bits are 0xc0.
    const std::vector<MemType> amd = {
        {0x01u, 0}, {0x06u, 1}, {0x07u, 2}, {0x0eu, 1},    // type[0..3]
        {0xc1u, 0}, {0xc6u, 1}, {0xc7u, 2}, {0xceu, 1},    // type[4..7]
        {0x01u, 0}, {0x06u, 1}, {0x07u, 2}, {0x0eu, 1},    // type[8..11]
        {0xc1u, 0}, {0xc6u, 1}, {0xc7u, 2}, {0xceu, 1},    // type[12..15]
    };
    c.push_back({"3 BoxName 680M (measured)", amd, {gbf(22.08), gbf(11.04), gbf(0.25)}, T_INTEGRATED, false, false});
    c.push_back({"4 integrated, large shared DL+HV heap",
                 {{DL, 0}, {DL | HV | HC, 0}, {HV | HC | HCACHED, 1}},
                 {gbf(16.0), gbf(15.5)}, T_INTEGRATED, true, true});
    for (uint32_t t : {T_VIRTUAL, T_CPU, T_OTHER})
        c.push_back({t == T_VIRTUAL ? "5 virtual GPU, eligible heap" : t == T_CPU ? "5 CPU device, eligible heap"
                                                                        : "5 other device, eligible heap",
                     {{DL | HV | HC, 0}, {HV | HC, 1}}, {gbf(8.0), gbf(8.0)}, t, true, false});
    return c;
}

static Decision run(const Card& k, bool devTypeOn) {
    return umapolicy::decide(k.types.data(), (uint32_t)k.types.size(), k.heaps.data(), (uint32_t)k.heaps.size(),
                             k.deviceType, devTypeOn);
}

// The two mutants (never in engine code). Each returns only "uma?".
static bool mutantIntegratedOnly(const Card& k) {   // M1: first-draft rule, size test dropped
    if (k.deviceType != T_INTEGRATED) return false;
    for (const MemType& t : k.types) if ((t.propertyFlags & (DL | HV)) == (DL | HV) && t.heapIndex < k.heaps.size()) return true;
    return false;
}
static bool mutantMaster(const Card& k) { return run(k, false).uma; }   // M2: size-only

static int g_fail = 0;
static void check(bool ok, const char* what, const char* card) {
    if (!ok) { ++g_fail; std::printf("FAIL %s [%s]\n", what, card); }
}

// The case table as a predicate over any rule, so the mutants run against the SAME expectations.
static int tableFailures(bool (*rule)(const Card&), const std::vector<Card>& cs) {
    int f = 0;
    for (const Card& k : cs) if (rule(k) != k.newUma) ++f;
    return f;
}
static bool realRule(const Card& k) { return run(k, true).uma; }

struct SplitMix64 { uint64_t s; uint64_t next() { uint64_t z = (s += 0x9E3779B97F4A7C15ull);
    z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ull; z = (z ^ (z >> 27)) * 0x94D049BB133111EBull; return z ^ (z >> 31); } };

int main() {
    const std::vector<Card> cs = cards();

    // ---- case table ----
    for (const Card& k : cs) {
        const Decision m = run(k, false), n = run(k, true);
        check(m.uma == k.masterUma, "master answer", k.name);
        check(n.uma == k.newUma, "new answer", k.name);
        check(n.devTypeRefused == (k.masterUma && !k.newUma), "devTypeRefused flag", k.name);
        std::printf("case %-40s master=%s new=%s sizeEligible=%d refused=%d typeIdx=%d\n", k.name,
                    m.uma ? "UMA" : "DISCRETE", n.uma ? "UMA" : "DISCRETE", n.sizeEligible ? 1 : 0,
                    n.devTypeRefused ? 1 : 0, n.uma ? (int)n.typeIdx : -1);
    }

    // ---- mutants: each must fail at least one row ----
    const int fReal = tableFailures(realRule, cs);
    const int fM1 = tableFailures(mutantIntegratedOnly, cs);
    const int fM2 = tableFailures(mutantMaster, cs);
    std::printf("table failures: real=%d M1(integrated-only)=%d M2(size-only=master)=%d\n", fReal, fM1, fM2);
    check(fReal == 0, "real rule passes the table", "-");
    check(fM1 > 0, "NEGCTL M1 must fail the table", "-");
    check(fM2 > 0, "NEGCTL M2 must fail the table", "-");

    // ---- randomized sweep ----
    SplitMix64 rng{0x5EED0A1FA2026ull};
    const uint32_t flagPool[] = {DL, HV | HC, DL | HV | HC, HV | HC | HCACHED, DL | AMDX, DL | HV | HC | AMDX, 0u, HV};
    const uint64_t heapPool[] = {gbf(0.25), gbf(0.21), gbf(1.99), 2 * GB, gbf(2.01), gbf(3.8), gbf(5.82), gbf(8.0),
                                 gbf(11.04), gbf(15.93), gbf(22.08), gbf(24.0)};
    const uint32_t typePool[] = {T_OTHER, T_INTEGRATED, T_DISCRETE, T_VIRTUAL, T_CPU};
    long n = 0, umaNew = 0, umaMaster = 0, narrowed = 0;
    for (int it = 0; it < 200000; ++it) {
        Card k{"rand", {}, {}, typePool[rng.next() % 5], false, false};
        const uint32_t nh = 1 + (uint32_t)(rng.next() % 4), nt = 1 + (uint32_t)(rng.next() % 16);
        for (uint32_t h = 0; h < nh; ++h) k.heaps.push_back(heapPool[rng.next() % 12]);
        for (uint32_t t = 0; t < nt; ++t)   // heapIndex may be out of range on purpose (1 in 8)
            k.types.push_back({flagPool[rng.next() % 8], (uint32_t)(rng.next() % (nh + (rng.next() % 8 == 0 ? 2 : 0)))});
        const Decision m = run(k, false), d = run(k, true);
        ++n; umaNew += d.uma; umaMaster += m.uma; narrowed += (m.uma && !d.uma);
        // P1 is the identity of the off arm with master: decide(.., false) IS master's loop, checked against an
        // independent restatement here.
        bool restated = false; uint64_t best = 0;
        for (const MemType& t : k.types)
            if ((t.propertyFlags & (DL | HV)) == (DL | HV) && t.heapIndex < k.heaps.size() &&
                k.heaps[t.heapIndex] >= umapolicy::kMinHeapBytes && k.heaps[t.heapIndex] > best) { best = k.heaps[t.heapIndex]; restated = true; }
        if (m.uma != restated || (restated && m.heapBytes != best)) { check(false, "P1 off arm == master (restated)", "rand"); break; }
        if (k.deviceType == T_INTEGRATED && (d.uma != m.uma || d.typeIdx != m.typeIdx)) { check(false, "P2 integrated == master", "rand"); break; }
        if (d.uma && !m.uma) { check(false, "P3 new UMA implies master UMA", "rand"); break; }
        if (d.uma) {
            const MemType& t = k.types[d.typeIdx];
            const bool ok = (t.propertyFlags & (DL | HV)) == (DL | HV) && t.heapIndex < k.heaps.size() &&
                            k.heaps[t.heapIndex] >= umapolicy::kMinHeapBytes && k.heaps[t.heapIndex] == d.heapBytes;
            if (!ok) { check(false, "P4 UMA names an eligible type", "rand"); break; }
        }
        if (k.deviceType != T_INTEGRATED && d.uma) { check(false, "P5 non-integrated never UMA", "rand"); break; }
    }
    std::printf("sweep n=%ld umaMaster=%ld umaNew=%ld narrowed=%ld\n", n, umaMaster, umaNew, narrowed);
    check(narrowed > 0 && umaNew > 0, "sweep exercised both answers and the narrowing", "-");

    std::printf("%s (%d failures)\n", g_fail == 0 ? "UMA-DEVTYPE SELFTEST PASS" : "UMA-DEVTYPE SELFTEST FAIL", g_fail);
    return g_fail == 0 ? 0 : 1;
}
