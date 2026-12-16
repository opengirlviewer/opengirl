/* Standalone contract tests; no viewer or graphics initialization.
 * Build/run commands are in _COLLECT_P99_RUNG_DESIGN_2026-09-05.md.
 * These test bounds, row order, exact bytes and scratch reuse; the live
 * Haskell same-capture oracle is the independent legacy-equivalence gate.
 */
#include "../collect_infr.h"
#include <array>
#include <cstdio>
#include <cstring>
#include <vector>
#include <map>
#include <set>

using U = std::array<uint8_t, 16>;
U uuid(uint32_t v) {
    U u{}; u[12] = uint8_t(v >> 24); u[13] = uint8_t(v >> 16);
    u[14] = uint8_t(v >> 8); u[15] = uint8_t(v); return u;
}
int failures = 0;
#define CHECK(x) do { if (!(x)) { ++failures; std::printf("FAIL line %d: %s\n", __LINE__, #x); } } while (0)
struct Output {
    const uint8_t* dict = nullptr;
    const uint32_t *refs = nullptr, *offsets = nullptr, *indices = nullptr;
    uint32_t stats[4]{};
};
bool run(const std::vector<U>& tex, const std::vector<uint16_t>& tc,
         const std::vector<U>& mat, const std::vector<uint16_t>& mc,
         const std::vector<uint8_t>& materials, Output& o) {
    return collect_infr_build(reinterpret_cast<const uint8_t*>(tex.data()), uint32_t(tex.size()), tc.data(),
        reinterpret_cast<const uint8_t*>(mat.data()), uint32_t(mat.size()), mc.data(), uint32_t(tc.size()),
        materials.data(), uint32_t(materials.size() / 176), &o.dict, &o.refs, &o.offsets, &o.indices, o.stats) == 1;
}
std::vector<U> row(const Output& o, size_t r) {
    std::vector<U> result;
    for (uint32_t i = o.offsets[r]; i < o.offsets[r + 1]; ++i) {
        U u; std::memcpy(u.data(), o.dict + size_t(o.indices[i]) * 16, 16); result.push_back(u);
    }
    return result;
}
int main(int argc, char** argv) {
    if(argc==2 && std::strcmp(argv[1],"--old-refusal")==0) {
        CHECK(collect_infr_abi() == ((1u << 16) | 96));
        Output old;CHECK(!run(std::vector<U>(93,uuid(1)),{93},{},{0},{},old));
        CHECK(old.dict==nullptr && old.stats[0]==0);
        std::printf("COLLECT-INFR OLD_CAPACITY_REFUSAL: %d failed\n",failures);
        return failures ? 1 : 0;
    }
    CHECK(collect_infr_abi() == ((2u << 16) | 176));
    Output o;
    CHECK(run({}, {}, {}, {}, {}, o));
    CHECK(o.stats[0] == 0 && o.stats[1] == 0 && o.offsets[0] == 0);
    // Source UUIDs with zero leading bytes remain valid here. Only ALL-zero
    // UUIDs are filtered; other collect admission filters must not leak in.
    const U a = uuid(1), b = uuid(2), c = uuid(3), m = uuid(99);
    std::vector<uint8_t> materials(176, 0);
    std::memcpy(materials.data(), m.data(), 16);
    std::memcpy(materials.data() + 16, b.data(), 16);
    std::memcpy(materials.data() + 32, c.data(), 16);
    std::memcpy(materials.data() + 48, c.data(), 16); // slot alias
    CHECK(run({b, a, a, uuid(0), b}, {4, 1, 0xffff, 0},
              {m, m, uuid(100)}, {2, 1, 0xffff, 0}, materials, o));
    CHECK(row(o, 0) == std::vector<U>({a, b, c}));
    CHECK(row(o, 1) == std::vector<U>({b})); // unresolved material adds nothing
    CHECK(row(o, 2).empty() && row(o, 3).empty());
    CHECK(o.stats[0] == 3 && o.stats[1] == 4);
    CHECK(o.refs[0] == 1 && o.refs[1] == 2 && o.refs[2] == 1);
    // Aggregate clipping: row 1 consumes the last actual byte; row 2 sees
    // empty. A truncated prefix must never spill into another allocation.
    CHECK(run({c, b, a}, {2, 2, 1}, {m}, {1, 1, 0}, materials, o));
    CHECK(row(o, 0) == std::vector<U>({b, c}));
    CHECK(row(o, 1) == std::vector<U>({a}));
    CHECK(row(o, 2).empty());
    // Independent absent sentinels, as in the Haskell decoder.
    CHECK(run({a}, {0xffff, 1}, {m}, {1, 0xffff}, materials, o));
    CHECK(row(o, 0) == std::vector<U>({b, c}));
    CHECK(row(o, 1) == std::vector<U>({a}));
    // Snapshot changes across calls cannot retain previous contributions.
    CHECK(run({c}, {1}, {}, {0}, {}, o));
    CHECK(row(o, 0) == std::vector<U>({c}) && o.refs[0] == 1);
    CHECK(run({}, {0}, {}, {0}, {}, o));
    CHECK(row(o, 0).empty() && o.stats[0] == 0);
    // Full row bound, duplicate-heavy data and exact refcount accumulation.
    std::vector<U> dense(20011 * 93, a);
    std::vector<uint16_t> tc(20011, 93), mc(20011, 0);
    CHECK(run(dense, tc, {}, mc, {}, o));
    CHECK(o.stats[0] == 1 && o.stats[1] == 20011 && o.refs[0] == 20011);
    CHECK(row(o, 20010) == std::vector<U>({a}));
    CHECK(run(dense, tc, {}, mc, {}, o));
    CHECK(o.stats[2] == 0); // no native allocation on repeated equal-size bursts
    // Saturate all source fields, including every tenth material texture slot.
    std::vector<U> wideTex, wideMat;
    std::vector<uint8_t> wideMaterials(16 * 176, 0);
    for (uint32_t i = 1; i <= 93; ++i) wideTex.push_back(uuid(i));
    for (uint32_t i = 0; i < 16; ++i) {
        U mid = uuid(1000 + i); wideMat.push_back(mid);
        std::memcpy(wideMaterials.data() + i * 176, mid.data(), 16);
        for (uint32_t j = 0; j < 10; ++j) {
            U t = uuid(2000 + i * 10 + j);
            std::memcpy(wideMaterials.data() + i * 176 + 16 + j * 16, t.data(), 16);
        }
    }
    CHECK(run(wideTex, {93}, wideMat, {16}, wideMaterials, o));
    CHECK(o.stats[0] == 253 && o.stats[1] == 253);
    CHECK(row(o, 0).front() == uuid(1) && row(o, 0).back() == uuid(2159));
    for (uint32_t i = 0; i < o.stats[0]; ++i) CHECK(o.refs[i] == 1);
    CHECK(!run(std::vector<U>(94, a), {94}, {}, {0}, {}, o));
    CHECK(o.dict == nullptr); // refused results must never be consumed
    std::vector<uint8_t> unsorted(352, 0);
    std::memcpy(unsorted.data(), b.data(), 16);
    std::memcpy(unsorted.data() + 176, a.data(), 16);
    CHECK(!run({a}, {1}, {}, {0}, unsorted, o));
    // Independent exact set/count oracle over deterministic mixed rows.
    uint32_t seed=4336;auto rnd=[&](){seed=seed*1664525u+1013904223u;return seed;};
    for(uint32_t trial=0;trial<300;++trial) {
        const uint32_t n=1+rnd()%20;std::vector<U> tx,ma;
        std::vector<uint16_t> tcnt,mcnt;std::vector<std::vector<U>> expected;
        std::map<U,uint32_t> expectedRefs;
        for(uint32_t r=0;r<n;++r){
            uint32_t nt=rnd()%94,nm=rnd()%17;tcnt.push_back(uint16_t(nt));mcnt.push_back(uint16_t(nm));
            std::set<U> set;
            for(uint32_t j=0;j<nt;++j){U u=uuid(rnd()%300);tx.push_back(u);if(u!=U{})set.insert(u);}
            for(uint32_t j=0;j<nm;++j){uint32_t mi=rnd()%18;ma.push_back(uuid(1000+mi));
                if(mi<16)for(uint32_t k=0;k<10;++k)set.insert(uuid(2000+mi*10+k));}
            expected.emplace_back(set.begin(),set.end());for(const U& u:set)++expectedRefs[u];
        }
        CHECK(run(tx,tcnt,ma,mcnt,wideMaterials,o));
        if(!o.offsets)continue;
        for(uint32_t r=0;r<n;++r)CHECK(row(o,r)==expected[r]);
        CHECK(o.stats[0]==expectedRefs.size());
        uint32_t k=0;for(const auto& pair:expectedRefs){U u;std::memcpy(u.data(),o.dict+size_t(k)*16,16);CHECK(u==pair.first && o.refs[k]==pair.second);++k;}
    }
    std::printf("COLLECT-INFR: %d failed\n", failures);
    return failures ? 1 : 0;
}
