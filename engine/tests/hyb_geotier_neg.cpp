/* hyb_geotier_neg.cpp -- (b1) NEG unit for the geo tier record (lane-QD geocert review 8227ef03; Envy 10-17: an ASSERT, not a
 * note). [lane-OP 2026-10-17]
 *
 * ladder_geocert THRESH is verdict-exact only at the walk tier (PoolHybCheck: tierMask = 1 << walkTier), while MeshRows::geo is
 * cached per level. MeshRows::geoTiers records the tiers each cached geo is exact for; ladder_hyb REFUSES a judge at any other
 * tier (counted: geo_tier_refused) and asks HybCheck::geoAll (full geo, every tier); none = geo FAIL. Through the PRODUCT
 * wrappers (ladder_hyb_plan / ladder_hyb_walk, mesh_ladder.cpp's hooks adapter), one synthetic mesh, every band routed (no
 * screen), a geo and a confirm that pass at every tier:
 *   POS   walk MEDIUM with a MEDIUM-only geo: 0 refused, the hook once per level, the coarsest level picked in every band.
 *   NEG1  then FAITHFUL on the SAME rows, no geoAll: refused once per (band, level), every band HIGH, although the cached geo
 *         itself would pass FAITHFUL (epsFine 0): the refusal, and nothing else, changed the pick.
 *   NEG2  fresh rows: MEDIUM, then AGGRESSIVE with a geoAll: refused once per level (the full geo replaces it, then is exact
 *         at every tier), geoAll once per level, geoTiers = 7 after, the picks = POS's.
 *   CTRL  an every-tier geo (geoTiers 7, EXACT-like) walked at all 3 tiers on one rows: 0 refused.
 * Exit 0 = all PASS. Build: the hyb-geotier-neg target (engine/CMakeLists.txt). */
#include "mesh_ladder.h"
#include "ladder_hyb.h"

#include <cstdio>
#include <memory>

using namespace ladder_hyb;

namespace {

int g_fail = 0;
void check(bool ok, const char* what) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", what);
    if (!ok) ++g_fail;
}

constexpr int kL = 2;

struct TestCheck final : ladder::HybCheck {
    uint8_t tiers = 2;          /* the tiers geo() claims to be exact for */
    bool    haveAll = false;
    int     geoCalls = 0, allCalls = 0;
    bool screen(const ladder::HybBuild&, MeshRows&) override { return false; }   /* no screen: every band ROUTED */
    bool geo(const ladder::HybBuild&, int, Geo* out) override { ++geoCalls; *out = Geo{}; return true; }   /* passes every tier */
    bool confirm(const ladder::HybBuild&, int, int, Pix* out) override { *out = Pix{}; return true; }      /* passes every tier */
    uint8_t geoTiers() const override { return tiers; }
    bool geoAll(const ladder::HybBuild&, int, Geo* out) override {
        if (!haveAll) return false;
        ++allCalls; *out = Geo{}; return true;
    }
};

std::unique_ptr<ladder::HybBuild> mesh() {
    auto hb = std::make_unique<ladder::HybBuild>();
    MeshRows& m = hb->rows;
    m.key = 0x6e6567ull; m.srcTris = 1000; m.nLevels = kL;
    const double fr[kL] = { 0.5, 0.25 };
    for (int l = 0; l < kL; ++l) { m.frac[l] = fr[l]; m.tris[l] = (uint32_t)(1000 * fr[l]); }
    for (int b = 0; b < kBands; ++b) m.pxMesh[b] = 0.01 * (1 << b);
    return hb;
}

/* plan + walk one tier on hb; the picks (final_, -1 = HIGH) into out */
void run(ladder::HybBuild& hb, TestCheck& c, int tier, int8_t out[kBands]) {
    const Margins mg;
    BandPick p[kBands];
    ladder::ladder_hyb_plan(hb, &c, tier, mg, p);
    ladder::ladder_hyb_walk(hb, &c, tier, mg, p, false);
    for (int b = 0; b < kBands; ++b) out[b] = p[b].done ? p[b].final_ : (int8_t)-99;
}

bool all(const int8_t v[kBands], int x) { for (int b = 0; b < kBands; ++b) if (v[b] != x) return false; return true; }

}  // namespace

int main() {
    int8_t pos[kBands], neg[kBands];
    {   /* POS + NEG1 */
        auto hb = mesh();
        TestCheck c; c.tiers = 1u << 1;
        const uint64_t r0 = geo_tier_refused();
        run(*hb, c, 1, pos);
        check(geo_tier_refused() == r0, "POS same-tier judge: 0 refused");
        check(c.geoCalls == kL, "POS the geo hook once per level (shared by every band)");
        check(all(pos, kL - 1), "POS every band picks the coarsest level");
        const uint64_t r1 = geo_tier_refused();
        run(*hb, c, 0, neg);
        check(geo_tier_refused() - r1 == (uint64_t)(kBands * kL), "NEG1 2nd-tier judge (FAITHFUL on MEDIUM geo): refused per (band, level)");
        check(all(neg, -1), "NEG1 no geoAll: geo FAIL -> every band HIGH");
        bool cachedPass = true;   /* ladder_hyb's geoPass expression at FAITHFUL, every band */
        for (int b = 0; b < kBands; ++b)
            for (int l = 0; l < kL; ++l) {
                const Geo& g = hb->rows.geo[l];
                cachedPass = cachedPass && g.epsFine <= kBar[0].tauPx * hb->rows.pxMesh[b] && g.flips <= g.flipBase && g.cracks == 0;
            }
        check(cachedPass, "NEG1 the cached geo itself passes FAITHFUL (the refusal decided)");
        check(c.geoCalls == kL && c.allCalls == 0, "NEG1 the THRESH hook is not re-asked");
    }
    {   /* NEG2 */
        auto hb = mesh();
        TestCheck c; c.tiers = 1u << 1; c.haveAll = true;
        int8_t med[kBands];
        run(*hb, c, 1, med);
        const uint64_t r1 = geo_tier_refused();
        run(*hb, c, 2, neg);
        check(geo_tier_refused() - r1 == (uint64_t)kL, "NEG2 2nd-tier judge (AGGRESSIVE on MEDIUM geo): refused once per level");
        check(c.allCalls == kL, "NEG2 geoAll once per level");
        bool t7 = true;
        for (int l = 0; l < kL; ++l) t7 = t7 && hb->rows.geoTiers[l] == 7;
        check(t7, "NEG2 geoTiers = 7 after the full geo");
        check(all(neg, kL - 1), "NEG2 picks = POS's (the full geo passes)");
    }
    {   /* CTRL */
        auto hb = mesh();
        TestCheck c; c.tiers = 7;
        const uint64_t r0 = geo_tier_refused();
        for (int t = 0; t < kTiers; ++t) run(*hb, c, t, neg);
        check(geo_tier_refused() == r0 && c.geoCalls == kL, "CTRL every-tier geo at 3 tiers on one rows: 0 refused, hook once per level");
    }
    std::printf("hyb-geotier-neg: %s (%d fail)\n", g_fail ? "FAIL" : "PASS", g_fail);
    return g_fail ? 1 : 0;
}
