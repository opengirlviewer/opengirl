/* ladder_hyb.cpp -- (b1) item 4: the HYB3-HO scheduler. Rules + lazy-geo order: ladder_hyb.h and lane-QD's port spec
 * lanes/lane-QD_HYB3_PORT_SPEC_2026-10-17.md 0fc57e96 s3 (= hyb3.py ff6d487e as code). Term 6b replays qd's rows through
 * plan_band / walk_band and must give hyb3.py's picks bit for bit: keep every comparison in hyb3.py's order and form, no
 * FMA (-ffp-contract=off in CMake, with the other decimator TUs). [lane-OP 2026-10-17] */
#include "ladder_hyb.h"

#include <atomic>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <string>

namespace ladder_hyb {

namespace {

/* Python's max(a, b, c): the first maximal argument by `>`, so a NaN in front sticks and a NaN behind is skipped. */
inline double pyMax3(double a, double b, double c) {
    double m = a;
    if (b > m) m = b;
    if (c > m) m = c;
    return m;
}

/* hyb3.py pix_pass: the margin's denominator is the GPU screen's covH for both prefixes */
inline bool pix(const Row& r, const Pix& p, const Bar& bar, double K) {
    double add = 0.0;
    const double den = r.g.covH;
    if (K > 0 && den > 0) add = 100.0 * K / den;
    return pyMax3(p.b5[0], p.b5[1], p.b5[2]) + add <= bar.shadePct && p.xorPct + add <= bar.xorPct && p.slideP99 <= bar.tauPx;
}

inline bool geoPass(const Geo& g, double pxMesh, const Bar& bar) {
    return g.epsFine <= bar.tauPx * pxMesh && g.flips <= g.flipBase && g.cracks == 0;
}

std::atomic<uint64_t> g_geoTierRefused{ 0 };

struct Ctx {
    MeshRows& m; int band; const Bar& bar; const Hooks& h; int tier;
    bool geo(int l) {   /* lazy: the hook once per level, shared by every band and by the tiers it is verdict-exact for */
        if (!m.geoHave[l]) {
            Geo g;
            if (h.geo && h.geo(h.ctx, l, &g)) m.geo[l] = g;
            else { m.geo[l] = Geo{}; m.geo[l].cracks = 1; }   /* a failed geo is a geo FAIL */
            m.geoTiers[l] = h.geoTiers;
            m.geoHave[l] = 1;
        }
        if (!(m.geoTiers[l] & (1u << tier))) {   /* REFUSED: judged at a tier its producer was not exact for */
            g_geoTierRefused.fetch_add(1, std::memory_order_relaxed);
            Geo g;
            if (!(h.geoAll && h.geoAll(h.ctx, l, &g))) return false;   /* geo FAIL, not cached (a later judge retries) */
            m.geo[l] = g;   /* the full geo replaces it: exact at every tier */
            m.geoTiers[l] = 7;
        }
        return geoPass(m.geo[l], m.pxMesh[band], bar);
    }
    bool cpu(int l) {   /* the CPU verdict at K = 0 (geo already known on every path that asks) */
        Row& r = m.row[band][l];
        if (!(r.have & HAVE_C)) {
            Pix c;
            if (h.confirm && h.confirm(h.ctx, band, l, &c)) { r.c = c; r.have |= HAVE_C; }
            else return false;   /* a failed confirm is a CPU REJECT (not cached: a later tier may retry) */
        }
        return pix(r, r.c, bar, 0.0) && geo(l);
    }
    uint32_t tt(int l) const { return m.frac[l] >= 1.0 ? m.srcTris : m.tris[l]; }
    /* a level row of this band: not refused, and screened unless the device has no screen */
    bool live(int l) const { const Row& r = m.row[band][l]; return !r.atlasRef && (!m.screen || (r.have & HAVE_G)); }
};

std::once_flag g_negOnce;

void label(char* out, size_t n, int l) {
    if (l < 0) std::snprintf(out, n, "HIGH");
    else std::snprintf(out, n, "%s", kGridLabel[l]);
}

}  // namespace

uint64_t geo_tier_refused() { return g_geoTierRefused.load(std::memory_order_relaxed); }

std::atomic<bool> g_negK0{ false };   /* [FF F3] TEST ONLY: set by test_set_neg_k0, never by an env var */
void test_set_neg_k0(bool on) { g_negK0.store(on, std::memory_order_relaxed); }

Margins current_margins() {
    Margins mg;
    if (g_negK0.load(std::memory_order_relaxed)) {
        for (double& k : mg.K) k = 0.0;
        std::call_once(g_negOnce, [] {
            std::fprintf(stdout, "[LADDER-HYB] NEG k0 (test-only: margin K = 0 in every tier, nothing routed)\n");
            std::fflush(stdout);
        });
    }
    return mg;
}

BandPick plan_band(MeshRows& m, int band, int tier, const Margins& mg, const Hooks& h) {
    BandPick p;
    const Bar& bar = kBar[tier];
    const double K = mg.K[tier];
    Ctx c{ m, band, bar, h, tier };
    int nL = 0;
    bool haveDen = false;
    double denmax = 0.0;
    for (int l = 0; l < m.nLevels; ++l) {
        if (!c.live(l)) continue;
        ++nL;
        if (m.frac[l] < 1.0) {   /* hyb3.py: dens = g_covH over the band's rows with frac < 1; Python max order */
            const double d = m.row[band][l].g.covH;
            if (!haveDen) { denmax = d; haveDen = true; } else if (d > denmax) denmax = d;
        }
    }
    if (nL == 0) { p.present = 0; p.done = 1; return p; }
    p.present = 1;
    const double floorT = K > 0 ? 100.0 * K / (bar.shadePct < bar.xorPct ? bar.shadePct : bar.xorPct) : 0.0;
    if (!m.screen) p.routed = 2;
    else if (floorT > 0 && 0 < denmax && denmax < floorT) p.routed = 1;
    if (p.routed) {   /* no preview; the walk = every frac < 1 level finest first, geo read lazily by walk_band */
        p.preview = -1;
        for (int l = 0; l < m.nLevels; ++l)
            if (c.live(l) && m.frac[l] < 1.0) p.walk[p.nWalk++] = (int8_t)l;
        return p;
    }
    /* screened: gi = the first level in (tris asc, index asc) order passing pix(g) then geo (= hyb3.py choose) */
    int order[kGridLevels], n = 0;
    for (int l = 0; l < m.nLevels; ++l) if (c.live(l)) order[n++] = l;
    for (int i = 1; i < n; ++i) {   /* stable insertion sort by tris: equal tris keep index order */
        const int x = order[i]; int j = i - 1;
        while (j >= 0 && c.tt(order[j]) > c.tt(x)) { order[j + 1] = order[j]; --j; }
        order[j + 1] = x;
    }
    int gi = -1;
    for (int i = 0; i < n && gi < 0; ++i) {
        const int l = order[i];
        if (pix(m.row[band][l], m.row[band][l].g, bar, K) && c.geo(l)) gi = l;
    }
    p.preview = -1;
    if (gi < 0 || m.frac[gi] >= 1.0) return p;   /* no candidate: HIGH, empty walk */
    p.walk[p.nWalk++] = (int8_t)gi;
    /* cands[1] = the first finer level passing the screen; the rest are generated by walk_band only if the walk needs them */
    for (int l = gi - 1; l >= 0; --l) {
        if (m.frac[l] >= 1.0) break;
        if (!c.live(l)) continue;
        if (pix(m.row[band][l], m.row[band][l].g, bar, K) && c.geo(l)) { p.walk[p.nWalk++] = (int8_t)l; break; }
    }
    if (p.nWalk > 1) p.preview = p.walk[1];
    return p;
}

void walk_band(MeshRows& m, int band, int tier, const Margins& mg, BandPick& p, const Hooks& h, bool log) {
    if (p.done) return;
    const Bar& bar = kBar[tier];
    const double K = mg.K[tier];
    Ctx c{ m, band, bar, h, tier };
    int hi = -1, rej = 0, chk = 0;
    std::string cpuLog;
    auto note = [&](int l, bool pass) {
        p.cpuChecked |= 1u << l;
        if (pass) p.cpuPassed |= 1u << l;
        if (log) { if (!cpuLog.empty()) cpuLog += ','; cpuLog += kGridLabel[l]; cpuLog += pass ? ":P" : ":F"; }
    };
    if (p.routed) {
        for (int i = 0; i < p.nWalk; ++i) {
            const int l = p.walk[i];
            if (!c.geo(l)) continue;   /* geo-failing levels are skipped, not rejects */
            ++chk;
            const bool ok = c.cpu(l);
            note(l, ok);
            if (ok) hi = l;
            else { rej = 1; break; }
        }
    } else {
        int i = 0;
        for (;;) {
            if (i == p.nWalk) {   /* generate the next finer candidate below the last one, as hyb3.py's cands list */
                if (p.nWalk == 0) break;
                int next = -1;
                for (int l = p.walk[p.nWalk - 1] - 1; l >= 0; --l) {
                    if (m.frac[l] >= 1.0) break;
                    if (!c.live(l)) continue;
                    if (pix(m.row[band][l], m.row[band][l].g, bar, K) && c.geo(l)) { next = l; break; }
                }
                if (next < 0) break;
                p.walk[p.nWalk++] = (int8_t)next;
            }
            const int l = p.walk[i++];
            const bool ok = c.cpu(l);
            note(l, ok);
            if (ok) { hi = l; break; }
            ++rej;
        }
        chk = rej + (hi >= 0 ? 1 : 0);
    }
    p.final_ = (int8_t)hi;
    p.rej = (uint8_t)rej;
    p.chk = (uint8_t)chk;
    p.done = 1;
    if (log) {
        char pv[16], fn[16];
        label(pv, sizeof pv, p.preview); label(fn, sizeof fn, p.final_);
        std::fprintf(stdout, "[LADDER-HYB] key=%016llx band=%d pxMesh=%.6g tier=%c routed=%d K=%g preview=%s final=%s chk=%d rej=%d cpu=%s\n",
                     (unsigned long long)m.key, band, m.pxMesh[band], kTierChar[tier], (int)p.routed, mg.K[tier], pv, fn, chk, rej,
                     cpuLog.empty() ? "-" : cpuLog.c_str());
    }
}

}  // namespace ladder_hyb
