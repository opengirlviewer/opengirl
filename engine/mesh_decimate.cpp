/* mesh_decimate.cpp — R7.1 v1 grid-weld vertex clustering (see mesh_decimate.h). */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decimate.h"

#include <algorithm>
#include <atomic>
#include <cctype>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <unordered_map>

/* RUNTIME override (2026-09-17): the Advanced Graphics "mesh decimator" checkbox
 * flips this live from Haskell via renderer_set_genlod_enabled. Defaults ON so the
 * decimator ships enabled; the env gate below still wins for a bench opt-out. */
static std::atomic<bool> g_genlodRuntime{true};

void r71_genlod_set_runtime(bool on) {
    g_genlodRuntime.store(on, std::memory_order_relaxed);
}

/* ---- [QEM TIERS 2026-09-22] see mesh_decimate.h ---------------------------------------------------- */
static int genlodTierFromString(const char* e) {
    if (!e || !e[0]) return -1;
    std::string s(e);
    for (char& c : s) c = (char)std::tolower((unsigned char)c);
    if (s == "off" || s == "0")        return R71_TIER_OFF;
    if (s == "faithful" || s == "lossless" || s == "1") return R71_TIER_FAITHFUL;   /* "lossless": pre-18:27 name */
    if (s == "lossy" || s == "2")      return R71_TIER_LOSSY;
    if (s == "aggressive" || s == "3") return R71_TIER_AGGRESSIVE;
    return -1;                                     /* unrecognised: not a pin, the default stands */
}
static int genlodTierEnvPin() {
    static const int pin = genlodTierFromString(og_getenv("OPENGIRL_DECIMATOR_TIER"));
    return pin;
}
static std::atomic<int> g_genlodTier{ R71_TIER_FAITHFUL };   /* DEFAULT-ON: FAITHFUL */
int r71_genlod_tier() {
    const int pin = genlodTierEnvPin();
    return (pin >= 0) ? pin : g_genlodTier.load(std::memory_order_relaxed);
}
void r71_genlod_set_tier(int tier) {
    if (tier < R71_TIER_OFF || tier > R71_TIER_AGGRESSIVE) return;
    if (genlodTierEnvPin() >= 0) return;          /* env gate wins, as for every other genlod setter */
    g_genlodTier.store(tier, std::memory_order_relaxed);
}
const char* r71_genlod_tier_name(int tier) {
    switch (tier) {
        case R71_TIER_OFF:        return "off";
        case R71_TIER_FAITHFUL:   return "faithful";
        case R71_TIER_LOSSY:      return "lossy";
        case R71_TIER_AGGRESSIVE: return "aggressive";
        default:                  return "?";
    }
}
/* THE TIER TABLE. Every value here is a measured choice; see memory/_OPUS55_QEM_OPERATOR_RESULT_2026-09-22.md
 * for the probe + gate rows behind each one. FAITHFUL's ceilings are the operator-side PROXY; the gate lane's image
 * arm (dE2000 < 1 at the certified switch distance) is the verdict they are tuned against. */
R71TierParams r71_genlod_tier_params(int tier) {
    R71TierParams p{};
    switch (tier) {
        case R71_TIER_FAITHFUL:
            p.errPx = 0.25f; p.quota = false; p.rimBand1 = false;
            p.skinL1Max = 0.1; p.normalCosMin = 0.0; p.flipCosMin = 0.5; p.normalTol = 0.02;
            break;
        case R71_TIER_LOSSY:
            p.errPx = 1.0f;  p.quota = false; p.rimBand1 = true;
            p.skinL1Max = 0.2; p.normalCosMin = 0.0; p.flipCosMin = 0.3; p.normalTol = 0.1;
            break;
        case R71_TIER_AGGRESSIVE:
            p.errPx = 4.0f;  p.quota = true;  p.rimBand1 = true;
            p.skinL1Max = 0.5; p.normalCosMin = 0.0; p.flipCosMin = 0.3; p.normalTol = 0.0;
            break;
        default:   /* OFF: nothing is built; the values are never read */
            p.errPx = 0.0f;  p.quota = true;  p.rimBand1 = false;
            p.skinL1Max = 0.2; p.normalCosMin = 0.0; p.flipCosMin = 0.3; p.normalTol = 0.0;
            break;
    }
    return p;
}

bool r71_genlod_enabled() {
    static const bool envOn = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    /* [QEM TIERS] OFF is a tier: no band is built (mesh_decode) or selected (draw_builder). */
    return envOn && g_genlodRuntime.load(std::memory_order_relaxed) && r71_genlod_tier() != R71_TIER_OFF;
}

/* R7.1 JOINT-AWARE GRID WELD (2026-09-17): opt-IN, DEFAULT OFF. Enabled ONLY for the exact
 * string "1", so when OPENGIRL_GENLOD_JOINTWELD is unset the shipped code path and the
 * shipped cell key are byte-identical to before. Read once (cached).
 *
 * WHY (owner's live observation): the weld collapses each spatial cell to ONE
 * representative vertex, copying that representative's jointIndices[4]/jointWeights[4]
 * verbatim. Verts belonging to DIFFERENT JOINTS get merged and then follow only the
 * representative's bones, so the span between merged verts TEARS OPEN when a limb bends --
 * pose- and view-angle-dependent, identical on the CPU and GPU welders, worst on long
 * limbs, and the band is welded once per mesh in the REST pose. This gate folds the
 * DOMINANT JOINT INDEX into the cell key so different joints can no longer share a cell.
 *
 * WHAT THE GPU PATH WOULD NEED to become joint-aware later (NOT done here; grid_weld.comp
 * and mesh_decimate_gpu.cpp are untouched): upload a per-vertex joint-signature array as an
 * EXTRA STORAGE BUFFER (a 5th binding alongside Verts/RepTable/Remap) and fold that sig
 * into cellKey() in grid_weld.comp with the IDENTICAL 18/10-bit layout --
 * (sig << 54) | (x << 36) | (y << 18) | z, axes clamped to 0x3FFFF, sig masked to 0x3FF --
 * so the CPU and GPU keys match again and the two welders elect the same representatives.
 * Until then mesh_decode.cpp FORCES the CPU weld whenever this gate is on. */
bool r71_genlod_jointweld() {
    /* 2026-09-18: DEFAULT-ON (was opt-in). Reason, measured on real meshes (same build, same
     * content, three 180 s TestVenue legs, oracle OPENGIRL_GENLOD_WELD_ORACLE=1):
     *
     *   GPU weld + POSITION-ONLY key   82,707 / 1,746,189 cells = 4.74% merge DIFFERENT JOINTS
     *   CPU weld + POSITION-ONLY key   76,810 / 1,685,091 cells = 4.56%   <-- tears IDENTICALLY
     *   GPU weld + JOINT-AWARE key     10,911 / 1,748,514 cells = 0.62%
     *
     * So the "avatars look perfect from one angle and hollow/jagged when they turn" artifact is a
     * property of the KEY, not of either welder: a cell whose members follow different bones is
     * drawn with the representative's bones, so the span between them TEARS OPEN when a limb bends.
     * The joint-aware key removes it (CPU: 0 by construction; GPU: 0.62%, and ~0 once the shader's
     * truncated fmix64 hash is fixed -- see hashSlot() in grid_weld.comp).
     *
     * Opt-OUT: OPENGIRL_GENLOD_JOINTWELD=0 restores the old position-only key for A/B measurement.
     * The other env names (FORCECPU etc.) are unchanged. */
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_JOINTWELD");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

/* RENDER-RESOLUTION-AWARE theta* (see header). */
static std::atomic<uint32_t> g_renderHeight{1080};

uint32_t r71_genlod_render_height() { return g_renderHeight.load(std::memory_order_relaxed); }
void r71_genlod_set_render_height(uint32_t h) {
    if (h > 0) g_renderHeight.store(h, std::memory_order_relaxed);
}

/* R7.1 band target fraction (2026-09-17). The band is built to this surviving-vertex
 * fraction. Historically hardcoded 0.08f. Exposed as an env override so the "is a gentler
 * band clean at the aggressive threshold?" question can be answered WITHOUT building the
 * multi-tier pyramid first: at 0.08 the weld's clustering artifact is invisible at
 * theta*=0.125 but clearly visible at theta*=0.25 (yeuph's eyes, both welders, identically).
 * Default is 0.08, so the shipped behaviour is unchanged when unset. NO LONGER one-shot: it is
 * runtime-mutable since 2026-09-18 -- see the block immediately below, which also states what a
 * change does and does not affect (thresholds apply live; fractions are baked at mesh-create). */
/* ============ RUNTIME-MUTABLE BAND LADDER PARAMETERS (2026-09-18) ============
 * These three were ONE-SHOT statics, which made every slider that touches them impossible without a
 * rebuild. They now follow the pattern already proven by genlod_theta_base() below: a lazily-initialised
 * std::atomic seeded from the SAME env var, with the SAME validation and the SAME default, plus a setter
 * that is a NO-OP while the env var is set.
 *
 * The env pin is deliberate and matches theta: a bench leg that sets a gate must not be clobbered by the
 * viewer pushing its saved preset during startup.
 *
 * WHAT A CHANGE DOES AND DOES NOT AFFECT -- stated because it decides which sliders are honest:
 *   * THRESHOLDS (this theta2, and theta* via r71_genlod_set_theta_base) are PURE SELECTION. They apply
 *     live, because the per-avatar walk fold folds the band selection into the animated-avatar dirty
 *     signature (draw_builder.cpp), so an avatar re-folds when its tier changes.
 *   * FRACTIONS are BAKED: the band's vertex/index bytes are built once at mesh-create time inside
 *     makeBand(). Changing a fraction affects only meshes welded AFTER the change; already-minted bands
 *     keep their geometry, and nothing re-welds them. A fraction slider is therefore only meaningful with
 *     a re-mint trigger (not built yet). Do not describe a fraction slider as "live" until that exists.
 */
static std::atomic<float>& genlod_band_frac_ref() {
    static std::atomic<float> v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_FRAC");
        if (e && e[0]) { const float f = (float)atof(e); if (f > 0.01f && f <= 1.0f) return f; }
        return 0.08f;
    }();
    return v;
}
static bool genlod_band_frac_env_pinned() {
    static const bool p = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_FRAC");
        if (!(e && e[0])) return false;
        const float f = (float)atof(e);
        return f > 0.01f && f <= 1.0f;
    }();
    return p;
}
float r71_genlod_band_frac() { return genlod_band_frac_ref().load(std::memory_order_relaxed); }
void r71_genlod_set_band_frac(float v) {
    if (!(v > 0.01f) || v > 1.0f) return;      /* out of range: ignore, as the env parser does */
    if (genlod_band_frac_env_pinned()) return; /* env gate wins */
    genlod_band_frac_ref().store(v, std::memory_order_relaxed);
}

static std::atomic<float>& genlod_band2_frac_ref() {
    static std::atomic<float> v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_FRAC2");
        if (e && e[0]) {
            const float f = (float)atof(e);
            if (!(f > 0.0f)) return 0.0f;          /* explicit 0 (or a negative) = tier 2 OFF */
            if (f > 0.01f && f <= 1.0f) return f;
        }
        /* SHIPPED DEFAULT since 2026-09-18: the gentler second band is ON at 32%. The single 8% band at
         * wr/0.125 = 6.96 m is the hollow-avatar setting the owner sees; L3 puts a 32% band over
         * 6.96-13.92 m and keeps the 8% band beyond that, where it is small on screen. Measured 4.9x less
         * whole-frame image change for -4.3% mean fps, and it needs the vertex atlas raise in vram_scale.h.
         * Opt-OUT: OPENGIRL_GENLOD_FRAC2=0 returns to the single-band ladder. */
        return 0.32f;
    }();
    return v;
}
static bool genlod_band2_frac_env_pinned() {
    static const bool p = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_FRAC2");
        if (!(e && e[0])) return false;
        const float f = (float)atof(e);
        if (!(f > 0.0f)) return true;              /* an explicit 0 IS an opinion: keep tier 2 off */
        return f > 0.01f && f <= 1.0f;
    }();
    return p;
}
float r71_genlod_band2_frac() { return genlod_band2_frac_ref().load(std::memory_order_relaxed); }
void r71_genlod_set_band2_frac(float v) {
    /* 0.0f is the EXPLICIT "tier 2 is off" sentinel that every consumer gates on, so unlike the others
     * this setter must be able to express OFF -- a (0.01, 1.0] clamp could not, and would make tier 2
     * impossible to switch off at runtime. */
    if (v != 0.0f && (v <= 0.01f || v > 1.0f)) return;
    if (genlod_band2_frac_env_pinned()) return;
    genlod_band2_frac_ref().store(v, std::memory_order_relaxed);
}

static std::atomic<float>& genlod_theta2_ref() {
    static std::atomic<float> v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_THETA2");
        if (e && e[0]) { const float f = (float)atof(e); if (f > 0.0f) return f; }
        /* SHIPPED DEFAULT since 2026-09-18: 0.25f -> 0.125f, so the 32% band starts at wr/0.125 = 6.96 m
         * and hands over to the 8% band at 13.92 m. Must stay ABOVE the theta base or tier 2 stands down. */
        return 0.125f;
    }();
    return v;
}
static bool genlod_theta2_env_pinned() {
    static const bool p = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_THETA2");
        return (e && e[0]) ? ((float)atof(e) > 0.0f) : false;
    }();
    return p;
}
float r71_genlod_theta2() {
    /* RESOLUTION-AWARE theta2 (2026-09-18 fix). theta2 is the SAME KIND of quantity as theta*: a sub-pixel
     * ANGLE threshold marking where the gentler near band takes over. It therefore has to scale with the
     * render height exactly as theta* does, or the band2 window [thetaStar, theta2) widens as resolution
     * rises -- at renderHeight=1681 theta* scaled to 0.0402 while theta2 stayed 0.125, so the 32% band
     * covered 6.96-21.6 m instead of 6.96-13.9 m, and the configuration measured at 1080p was NOT the one
     * the viewer actually ran. The setter sets the BASE (matching r71_genlod_set_theta_base); this getter
     * returns the scaled value. At 1080p the factor is exactly 1.0, so the 1080p path is unchanged. */
    const float base = genlod_theta2_ref().load(std::memory_order_relaxed);
    const uint32_t h = g_renderHeight.load(std::memory_order_relaxed);
    return base * (1080.0f / (float)(h > 0 ? h : 1080u));
}
void r71_genlod_set_theta2(float v) {
    if (!(v > 0.0f)) return;                    /* theta2 must stay positive */
    if (genlod_theta2_env_pinned()) return;
    genlod_theta2_ref().store(v, std::memory_order_relaxed);
}
float r71_genlod_get_theta2_base() {
    return genlod_theta2_ref().load(std::memory_order_relaxed);
}
/* [QEM A2] see mesh_decimate.h. Must equal draw_builder.cpp ATTACHMENT_MIN_RADIUS (the radius every worn mesh
 * already selected with before this function existed). */
float r71_genlod_drawn_radius() { return 3.0f; }


/* RUNTIME theta BASE (2026-09-18, owner): the Advanced Graphics "Decimator quality" preset
 * writes this live from Haskell via renderer_set_genlod_theta, so the quality/speed
 * trade-off can be tuned by eye with a few discrete settings. It replaces what used to be a
 * ONE-SHOT static inside r71_genlod_theta_star(); the value it is seeded with --
 * OPENGIRL_GENLOD_THETA when set and valid, else the shipped 0.125f -- is unchanged, so with
 * no preset applied every threshold derived from it is exactly what it was.
 *
 * Function-local statics ON PURPOSE: they are initialised LAZILY on first use, exactly like
 * the one-shot static they replace, so no namespace-scope dynamic initialiser has to have run
 * (or be ordered) before anybody can read the threshold. */
static std::atomic<float>& genlod_theta_base() {
    static std::atomic<float> base = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_THETA");
        if (e && e[0]) { const float v = (float)atof(e); if (v > 0.0f) return v; }
        /* SHIPPED DEFAULT since 2026-09-18: 0.125f -> 0.0625f, so the 8% band only engages beyond
         * wr/0.0625 = 13.92 m instead of 6.96 m. With the 32% near band on, this IS the L3 ladder. */
        return 0.0625f;                     /* the shipped theta base */
    }();
    return base;
}

/* True when OPENGIRL_GENLOD_THETA set the base, in which case the ENV GATE WINS and the
 * runtime setter is a no-op -- the viewer pushes its saved preset during startup
 * (applyGraphicsKnobs right after renderer_init) and that must not clobber a bench leg. */
static bool genlod_theta_env_pinned() {
    static const bool pinned = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_THETA");
        return e && e[0] && (float)atof(e) > 0.0f;
    }();
    return pinned;
}

void r71_genlod_set_theta_base(float v) {
    if (!(v > 0.0f)) return;                 /* ignore non-positive input: theta* stays > 0 */
    if (genlod_theta_env_pinned()) return;   /* env gate wins, as before */
    genlod_theta_base().store(v, std::memory_order_relaxed);
}

float r71_genlod_get_theta_base() {
    return genlod_theta_base().load(std::memory_order_relaxed);
}

float r71_genlod_theta_star() {
    const float base = genlod_theta_base().load(std::memory_order_relaxed);
    const uint32_t h = g_renderHeight.load(std::memory_order_relaxed);
    const float v = base * (1080.0f / (float)(h > 0 ? h : 1080u));
    /* WITNESS: the gate scripts parse these three field names to identify which threshold a
     * leg ran at, so the line and its field names are KEPT VERBATIM. It used to print once
     * because the base was a one-shot static; the base is runtime-settable now, so print on
     * every BASE CHANGE -- every distinct threshold a leg actually ran at stays evidenced,
     * and with no preset applied (and no env) the output is still exactly one line,
     * byte-identical to before.
     * Deliberately NOT keyed on renderHeight: a resolution change never re-printed before
     * this change either, so the default path stays byte-identical. */
    static bool  haveLast = false;
    static float lastBase = 0.0f;
    if (!haveLast || lastBase != base) {
        haveLast = true;
        lastBase = base;
        fprintf(stderr, "[R71-GENLOD-THETA] renderHeight=%u baseTheta=%.4f scaledTheta=%.4f\n",
                h, base, v);
        fflush(stderr);
    }
    return v;
}

namespace {

/* Dominant-joint signature for the joint-aware cell key: the JOINT INDEX of the largest
 * of the 4 jointWeights (lowest influence slot on ties, for determinism), or 0 when all
 * four weights are exactly zero. Masked to the 10 bits the key reserves. This is what
 * keeps vertices that follow different bones out of the same weld cell -- without it the
 * cell's representative's bones are imposed on every merged vertex and the span between
 * merged vertices tears open when a limb bends. */
inline uint32_t dominantJointSig(const SkinnedPBRVertex& v) {
    uint32_t best = 0;
    float bw = v.jointWeights[0];
    bool allZero = (v.jointWeights[0] == 0.0f);
    for (uint32_t k = 1; k < 4; ++k) {
        const float w = v.jointWeights[k];
        if (w != 0.0f) allZero = false;
        if (w > bw) { bw = w; best = k; }   /* strict > keeps the LOWEST slot on ties */
    }
    if (allZero) return 0u;                 /* no influence at all -> signature 0 */
    return v.jointIndices[best] & 0x3FFu;
}

/* Cell key: quantize pos to integer cell coords, fold into one uint64.
 * The coords are relative to the bbox min, so they are >= 0; each axis is clamped (the weld
 * only needs to be stable, not unbounded).
 *
 * TWO LAYOUTS, selected by OPENGIRL_GENLOD_JOINTWELD (r71_genlod_jointweld()):
 *
 *   OFF (shipped default) -- position only, 20 bits per axis:
 *       (x << 40) | (y << 20) | z,  x/y/z clamped to 0xFFFFF.
 *     This is EXACTLY the key grid_weld.comp builds, so the CPU and GPU welds are
 *     interchangeable and elect the same representative for a cell.
 *
 *   ON -- joint-aware: 18 bits of position per axis PLUS a 10-bit dominant-joint signature
 *     in the top bits:
 *       (sig << 54) | (x << 36) | (y << 18) | z,  x/y/z clamped to 0x3FFFF,
 *                                                  sig masked to 0x3FF.
 *     18 bits per axis at ~5 cm cells still spans ~13 km, so the reduced position width is
 *     safe. Both layouts are pure bit-packing, so the key stays EXACT (injective) -- no
 *     XOR/hash mixing and therefore no new collisions.
 *
 * WARNING: with joint-aware mode ON the CPU key is NO LONGER interchangeable with
 * grid_weld.comp's key -- the shader is position-only and carries no joint data (see the
 * gate note above for what the GPU path would need to match it again). mesh_decode.cpp
 * therefore forces the CPU weld in that mode.
 *
 * Float division + floor, as grid_weld.comp does (both layouts): the old double-reciprocal
 * + truncate disagreed with the GPU at ~50% of exact k*cellSize boundaries (1.0f/0.1f ->
 * CPU 9, GPU 10), so CPU and GPU bands diverged and could elect different representatives. */
inline uint64_t cellKey(const float pos[3], const float bmin[3], float cellSize,
                        uint32_t sig) {
    const float s = cellSize > 0.0f ? cellSize : 1.0f;
    const int cx = (int)std::floor((pos[0] - bmin[0]) / s);
    const int cy = (int)std::floor((pos[1] - bmin[1]) / s);
    const int cz = (int)std::floor((pos[2] - bmin[2]) / s);
    if (r71_genlod_jointweld()) {
        const int cmax = 0x3FFFF;   /* 18 bits/axis: ~13 km at 5 cm cells */
        const uint64_t ux = (uint64_t)(cx < 0 ? 0 : (cx > cmax ? cmax : cx));
        const uint64_t uy = (uint64_t)(cy < 0 ? 0 : (cy > cmax ? cmax : cy));
        const uint64_t uz = (uint64_t)(cz < 0 ? 0 : (cz > cmax ? cmax : cz));
        return ((uint64_t)(sig & 0x3FFu) << 54) | (ux << 36) | (uy << 18) | uz;
    }
    const int cmax = 0xFFFFF;
    const uint64_t ux = (uint64_t)(cx < 0 ? 0 : (cx > cmax ? cmax : cx));
    const uint64_t uy = (uint64_t)(cy < 0 ? 0 : (cy > cmax ? cmax : cy));
    const uint64_t uz = (uint64_t)(cz < 0 ? 0 : (cz > cmax ? cmax : cz));
    return (ux << 40) | (uy << 20) | uz;
}

/* Squared edge lengths for the spike guard. */
inline float edgeLen2(const SkinnedPBRVertex& u, const SkinnedPBRVertex& v) {
    const float dx = u.pos[0] - v.pos[0];
    const float dy = u.pos[1] - v.pos[1];
    const float dz = u.pos[2] - v.pos[2];
    return dx * dx + dy * dy + dz * dz;
}
inline float triMaxEdgeLen2(const SkinnedPBRVertex& a, const SkinnedPBRVertex& b, const SkinnedPBRVertex& c) {
    return std::max(edgeLen2(a, b), std::max(edgeLen2(b, c), edgeLen2(c, a)));
}

/* ===========================================================================
 * R7.1 WELD ORACLE (2026-09-17) -- MEASUREMENT ONLY, env OPENGIRL_GENLOD_WELD_ORACLE=1.
 *
 * WHAT IT MEASURES. The grid-weld collapses every spatial cell to ONE representative
 * vertex and copies that representative's jointIndices[4]/jointWeights[4] VERBATIM, so
 * every vertex folded into the cell is drawn with the representative's bones. This pass
 * re-derives the grouping the weld just kept (READ-ONLY: it never touches the weld, its
 * key, or any output) and reports, for each surviving band vertex, how far its SKINNED
 * position lands from the skinned positions of the ORIGINAL vertices folded into its cell.
 *
 * THE DECISIVE NUMBER IS crossJointCells: the number of cells that merged vertices with
 * DIFFERENT dominant-joint signatures. Under the joint-aware key
 * (OPENGIRL_GENLOD_JOINTWELD=1) it is 0 BY CONSTRUCTION: cellKey() packs the masked 10-bit
 * signature into bits 54..63 and the three 18-bit position fields into bits 0..53, so two
 * vertices whose signatures differ can never produce the same uint64. Under the shipped
 * position-only key nothing prevents such a merge.
 *
 * SKINNING. The repo has NO C++ skinning routine; the only implementation is
 * engine/shaders/skinning.glsl:7-37 (boneMat = jointPalette.joints[joOff+k] *
 * invBind.mats[ibOff+k]; skin = sum_k boneMat(...) * jointWeights[k]; skinnedPosition =
 * skin * vec4(position, 1.0)). woSkinMatrix/woSkinPoint below are a line-for-line
 * transliteration of that file: same term order, same four-term weighted sum, and NO
 * renormalisation of the weights (matching the shader exactly).
 *
 * WHAT IS SYNTHETIC -- READ BEFORE QUOTING A NUMBER. The per-joint bone term
 * boneMat(j) = M_j * invBind_j is supplied here as a SYNTHETIC pose delta:
 * delta_j := M_j * invBind_j, the joint transform relative to its rest pose. For any
 * invertible invBind_j a real joint matrix M_j = delta_j * invBind_j^-1 exists, and the
 * repo's own rest-pose specification is restW_neutral[j] * invBind[j] == IDENTITY
 * (anim_solve.cpp:70), so delta_j == IDENTITY reproduces the rest pose exactly. The pose is
 * synthetic because the real palette is NOT reachable from this translation unit:
 * mesh_decimate.cpp is driven by mesh_decode.cpp on the mesh-ingest worker, while joint
 * matrices only exist on the render path (Haskell resolveJointPoses / the AnimUnitFeed the
 * S2G solve consumes). invBind IS in the decoded blob (mesh_decode.cpp:566-572) but is not
 * passed to the decimator, so it is unused here. Each synthetic pose rotates EVERY joint by
 * +90 degrees about its own X, Y and Z axis respectively, pivoting at the centroid of the
 * vertices that joint dominates in this band (a proxy for the joint origin: the blob
 * carries no bone positions). So the weights, joint indices, positions and the cell
 * grouping are REAL decoded data, and the pose is SYNTHETIC. Deviations are a diagnostic
 * of the tear's MECHANISM, not a live measurement of a shipped avatar. crossJointCells is
 * exact regardless.
 *
 * POSE-INDUCED vs REST. maxDev/meanDev are over the three synthetic poses; a cell with a
 * single member contributes 0 to every pose. restMaxDev/restMeanDev are the same statistic
 * for the identity pose: the clustering displacement that is already there at rest and is
 * NOT the bug. foldedMaxDev/foldedMeanDev drop the representatives and keep only the
 * FOLDED vertices -- the sharpest per-call figure.
 *
 * DEFAULT OFF: weldOracleEnabled() is false unless the env is exactly "1" and both call
 * sites are behind that check, so with the variable unset none of this executes. The
 * aggregate counters are std::atomic with relaxed ordering: exact when band welds are
 * serial, best-effort under concurrent mesh-decode workers.
 * ========================================================================= */
bool weldOracleEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_WELD_ORACLE");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}

/* Column-major 4x4 flat float[16] (index = col*4 + row) -- the layout mesh_decode.cpp says
 * the blob's raw invBind bytes already are (mesh_decode.cpp:508-510). */

inline void woMat4MulPoint(const float* m, const float* p, float* out) {
    for (int r = 0; r < 4; ++r) {
        out[r] = m[0 * 4 + r] * p[0] + m[1 * 4 + r] * p[1]
               + m[2 * 4 + r] * p[2] + m[3 * 4 + r] * p[3];
    }
}

/* T(pivot) * R(axis, angle) * T(-pivot), column-major. */
inline void woRotationPivot(const float* axis, float angle, const float* pivot, float* m) {
    const float ax = axis[0], ay = axis[1], az = axis[2];
    const float c = std::cos(angle), s = std::sin(angle), t = 1.0f - c;
    m[0]  = t * ax * ax + c;       m[1]  = t * ax * ay + s * az;  m[2]  = t * ax * az - s * ay;  m[3]  = 0.0f;
    m[4]  = t * ax * ay - s * az;  m[5]  = t * ay * ay + c;       m[6]  = t * ay * az + s * ax;  m[7]  = 0.0f;
    m[8]  = t * ax * az + s * ay;  m[9]  = t * ay * az - s * ax;  m[10] = t * az * az + c;       m[11] = 0.0f;
    m[12] = pivot[0] - (m[0] * pivot[0] + m[4] * pivot[1] + m[8]  * pivot[2]);
    m[13] = pivot[1] - (m[1] * pivot[0] + m[5] * pivot[1] + m[9]  * pivot[2]);
    m[14] = pivot[2] - (m[2] * pivot[0] + m[6] * pivot[1] + m[10] * pivot[2]);
    m[15] = 1.0f;
}

/* skin = sum_k delta[jointIndices[k]] * jointWeights[k]
 * -- exactly BG_SKIN_MATRIX / skinVertex (engine/shaders/skinning.glsl:7-37) with the
 * repo's boneMat() term (M_j * invBind_j) supplied by the pose delta. No renormalisation,
 * matching the shader. delta is indexed by (jointIndex & 0x3FF), i.e. by the same masked
 * signature the cell key uses. */
inline void woSkinMatrix(const SkinnedPBRVertex& v, const std::vector<float>& delta, float* skin) {
    for (int e = 0; e < 16; ++e) skin[e] = 0.0f;
    for (int k = 0; k < 4; ++k) {
        const float w = v.jointWeights[k];
        const float* d = &delta[(size_t)(v.jointIndices[k] & 0x3FFu) * 16u];
        for (int e = 0; e < 16; ++e) skin[e] += d[e] * w;
    }
}

inline void woSkinPoint(const SkinnedPBRVertex& v, const std::vector<float>& delta, float* out) {
    float skin[16];
    woSkinMatrix(v, delta, skin);
    const float p[4] = { v.pos[0], v.pos[1], v.pos[2], 1.0f };
    float o[4];
    woMat4MulPoint(skin, p, o);
    out[0] = o[0]; out[1] = o[1]; out[2] = o[2];
}

struct WoGrouping {
    std::vector<uint32_t>               cellOf;   /* input index -> cell index */
    std::vector<std::vector<uint32_t> > members;  /* cell index -> member input indices, ascending */
};

/* Re-derive the CPU weld's cells: the same cellKey() with the SAME bmin and cellSize and
 * the same FIRST-VERTEX-WINS election decimate_grid_weld() performs (cellToRep.emplace).
 * READ-ONLY. */
inline void woGroupByKey(const std::vector<SkinnedPBRVertex>& inVerts, float cellSize,
                         WoGrouping& g, const char*& why) {
    const uint32_t n = (uint32_t)inVerts.size();
    g.cellOf.assign(n, UINT32_MAX);
    g.members.clear();
    if (n == 0u) { why = "empty band"; return; }
    float bmin[3] = { inVerts[0].pos[0], inVerts[0].pos[1], inVerts[0].pos[2] };
    for (uint32_t i = 0; i < n; ++i)
        for (int k = 0; k < 3; ++k) bmin[k] = std::min(bmin[k], inVerts[i].pos[k]);
    std::unordered_map<uint64_t, uint32_t> keyToCell;
    keyToCell.reserve(n);
    for (uint32_t i = 0; i < n; ++i) {
        const uint32_t sig = dominantJointSig(inVerts[i]);
        const uint64_t key = cellKey(inVerts[i].pos, bmin, cellSize, sig);
        std::unordered_map<uint64_t, uint32_t>::iterator it = keyToCell.find(key);
        uint32_t c;
        if (it == keyToCell.end()) {
            c = (uint32_t)g.members.size();
            keyToCell.emplace(key, c);
            g.members.push_back(std::vector<uint32_t>());
        } else {
            c = it->second;
        }
        g.cellOf[i] = c;
        g.members[c].push_back(i);
    }
    why = nullptr;
}

/* The GPU weld's repOf IS the cell grouping (repOf[i] = the ORIGINAL index of i's cell
 * representative, mesh_decimate.h:70-75). The cell index is the rank of the representative
 * in input order, which is exactly the compaction order decimate_compact_from_rep() uses.
 * Grouping by repOf is EXACT for the GPU path (which elects with an atomicMin hash table,
 * so it can differ from the CPU's first-wins election). */
inline void woGroupByRepOf(const std::vector<SkinnedPBRVertex>& inVerts, const uint32_t* repOf,
                           WoGrouping& g, const char*& why) {
    const uint32_t n = (uint32_t)inVerts.size();
    g.cellOf.assign(n, UINT32_MAX);
    g.members.clear();
    if (!repOf || n == 0u) { why = "no repOf"; return; }
    for (uint32_t i = 0; i < n; ++i) {
        if (repOf[i] >= n) { why = "repOf out of range"; return; }
    }
    std::vector<uint32_t> cellOfRep(n, UINT32_MAX);
    for (uint32_t i = 0; i < n; ++i) {
        if (repOf[i] == i) {
            cellOfRep[i] = (uint32_t)g.members.size();
            g.members.push_back(std::vector<uint32_t>());
        }
    }
    for (uint32_t i = 0; i < n; ++i) {
        const uint32_t c = cellOfRep[repOf[i]];
        if (c == UINT32_MAX) { why = "representative has no cell"; return; }
        g.cellOf[i] = c;
        g.members[c].push_back(i);
    }
    why = nullptr;
}

/* The oracle must not be able to lie: prove the re-derived grouping reproduces the weld
 * that just ran (same cell count, same representative content). */
inline bool woVerify(const std::vector<SkinnedPBRVertex>& inVerts, const WoGrouping& g,
                     const std::vector<SkinnedPBRVertex>& outVerts) {
    if (g.members.size() != outVerts.size()) return false;
    for (size_t c = 0; c < g.members.size(); ++c) {
        if (g.members[c].empty()) return false;
        const SkinnedPBRVertex& a = inVerts[g.members[c][0]];
        const SkinnedPBRVertex& b = outVerts[c];
        if (std::memcmp(a.pos, b.pos, sizeof(a.pos)) != 0) return false;
        if (std::memcmp(a.jointIndices, b.jointIndices, sizeof(a.jointIndices)) != 0) return false;
        if (std::memcmp(a.jointWeights, b.jointWeights, sizeof(a.jointWeights)) != 0) return false;
    }
    return true;
}

struct WoDev {
    double   maxAll, sumAll;
    uint64_t cntAll;
    double   maxFolded, sumFolded;
    uint64_t cntFolded;
};

inline void woDeviationPass(const std::vector<SkinnedPBRVertex>& inVerts, const WoGrouping& g,
                            const std::vector<float>& delta, WoDev& dev) {
    dev = WoDev{};
    float pRep[3], pMem[3];
    for (size_t c = 0; c < g.members.size(); ++c) {
        const std::vector<uint32_t>& mem = g.members[c];
        woSkinPoint(inVerts[mem[0]], delta, pRep);
        for (size_t k = 0; k < mem.size(); ++k) {
            woSkinPoint(inVerts[mem[k]], delta, pMem);
            const double dx = (double)pRep[0] - (double)pMem[0];
            const double dy = (double)pRep[1] - (double)pMem[1];
            const double dz = (double)pRep[2] - (double)pMem[2];
            const double d = std::sqrt(dx * dx + dy * dy + dz * dz);
            dev.sumAll += d;
            dev.cntAll += (uint64_t)1;
            if (d > dev.maxAll) dev.maxAll = d;
            if (k > (size_t)0) {
                dev.sumFolded += d;
                dev.cntFolded += (uint64_t)1;
                if (d > dev.maxFolded) dev.maxFolded = d;
            }
        }
    }
}

inline void woDeltaIdentity(std::vector<float>& delta) {
    for (size_t s = 0; s < 1024u; ++s) {
        float* m = &delta[s * 16u];
        for (int e = 0; e < 16; ++e) m[e] = 0.0f;
        m[0] = 1.0f; m[5] = 1.0f; m[10] = 1.0f; m[15] = 1.0f;
    }
}

inline void woDeltaPose(int pose, const std::vector<float>& pivot, std::vector<float>& delta) {
    static const float kAxes[3][3] = { {1.0f, 0.0f, 0.0f}, {0.0f, 1.0f, 0.0f}, {0.0f, 0.0f, 1.0f} };
    const float* ax = kAxes[pose % 3];
    const float angle = 1.5707963267948966f;   /* +90 deg about the joint's own axis */
    for (size_t s = 0; s < 1024u; ++s)
        woRotationPivot(ax, angle, &pivot[s * 3u], &delta[s * 16u]);
}

inline uint64_t woBits(double d) {
    uint64_t u = 0;
    std::memcpy(&u, &d, sizeof(u));
    return u;
}

inline double woUnbits(uint64_t u) {
    double d = 0.0;
    std::memcpy(&d, &u, sizeof(d));
    return d;
}

inline void woAtomicMaxDouble(std::atomic<uint64_t>& slot, double v) {
    uint64_t cur = slot.load(std::memory_order_relaxed);
    for (;;) {
        if (woUnbits(cur) >= v) return;
        const uint64_t next = woBits(v);
        if (slot.compare_exchange_weak(cur, next, std::memory_order_relaxed)) return;
    }
}

static std::atomic<uint64_t> g_woCalls{0};
static std::atomic<uint64_t> g_woVerts{0};
static std::atomic<uint64_t> g_woCells{0};
static std::atomic<uint64_t> g_woCross{0};
static std::atomic<uint64_t> g_woSameW{0};
static std::atomic<uint64_t> g_woWorstBits{0};

inline void woAnalyse(const std::vector<SkinnedPBRVertex>& inVerts,
                      const std::vector<SkinnedPBRVertex>& outVerts,
                      const WoGrouping& g, const char* keyMode) {
    const uint32_t n = (uint32_t)inVerts.size();
    const uint32_t cells = (uint32_t)g.members.size();

    uint64_t cross = 0, sameW = 0, merged = 0, folded = 0;
    for (uint32_t c = 0; c < cells; ++c) {
        const std::vector<uint32_t>& mem = g.members[c];
        if (mem.size() < 2u) continue;
        ++merged;
        folded += (uint64_t)(mem.size() - 1u);
        const SkinnedPBRVertex& ref = inVerts[mem[0]];
        const uint32_t sig0 = dominantJointSig(ref);
        bool diffSig = false, diffW = false;
        for (size_t k = 1; k < mem.size(); ++k) {
            const SkinnedPBRVertex& v = inVerts[mem[k]];
            if (dominantJointSig(v) != sig0) diffSig = true;
            if (std::memcmp(v.jointIndices, ref.jointIndices, sizeof(ref.jointIndices)) != 0 ||
                std::memcmp(v.jointWeights, ref.jointWeights, sizeof(ref.jointWeights)) != 0)
                diffW = true;
        }
        if (diffSig) ++cross;
        else if (diffW) ++sameW;
    }

    /* Per-(masked) joint pivot = the centroid of the vertices that joint DOMINATES in this
     * band. The blob carries no bone positions, so this is the proxy for the joint origin;
     * joints that dominate nothing fall back to the band centroid. */
    std::vector<double>   psum(1024 * 3, 0.0);
    std::vector<uint32_t> pcount(1024, 0u);
    double bcx = 0.0, bcy = 0.0, bcz = 0.0;
    for (uint32_t i = 0; i < n; ++i) {
        const uint32_t s = dominantJointSig(inVerts[i]);
        psum[s * 3u + 0u] += (double)inVerts[i].pos[0];
        psum[s * 3u + 1u] += (double)inVerts[i].pos[1];
        psum[s * 3u + 2u] += (double)inVerts[i].pos[2];
        pcount[s] += 1u;
        bcx += (double)inVerts[i].pos[0];
        bcy += (double)inVerts[i].pos[1];
        bcz += (double)inVerts[i].pos[2];
    }
    if (n > 0u) { bcx /= (double)n; bcy /= (double)n; bcz /= (double)n; }
    std::vector<float> pivot(1024 * 3, 0.0f);
    for (uint32_t s = 0; s < 1024u; ++s) {
        if (pcount[s] > 0u) {
            pivot[s * 3u + 0u] = (float)(psum[s * 3u + 0u] / (double)pcount[s]);
            pivot[s * 3u + 1u] = (float)(psum[s * 3u + 1u] / (double)pcount[s]);
            pivot[s * 3u + 2u] = (float)(psum[s * 3u + 2u] / (double)pcount[s]);
        } else {
            pivot[s * 3u + 0u] = (float)bcx;
            pivot[s * 3u + 1u] = (float)bcy;
            pivot[s * 3u + 2u] = (float)bcz;
        }
    }

    const uint32_t kPoses = 3u;
    std::vector<float> delta(1024 * 16, 0.0f);
    double maxDev = 0.0, sumDev = 0.0, maxFold = 0.0, sumFold = 0.0;
    uint64_t cntDev = 0, cntFolded = 0;
    for (uint32_t p = 0; p < kPoses; ++p) {
        woDeltaPose((int)p, pivot, delta);
        WoDev d{};
        woDeviationPass(inVerts, g, delta, d);
        if (d.maxAll > maxDev) maxDev = d.maxAll;
        sumDev += d.sumAll;
        cntDev += d.cntAll;
        if (d.maxFolded > maxFold) maxFold = d.maxFolded;
        sumFold += d.sumFolded;
        cntFolded += d.cntFolded;
    }
    /* Rest baseline (identity pose): the clustering displacement, NOT the tear. */
    woDeltaIdentity(delta);
    WoDev rest{};
    woDeviationPass(inVerts, g, delta, rest);

    const double meanDev = cntDev ? (sumDev / (double)cntDev) : 0.0;
    const double foldMean = cntFolded ? (sumFold / (double)cntFolded) : 0.0;
    const double restMean = rest.cntAll ? (rest.sumAll / (double)rest.cntAll) : 0.0;

    g_woCalls.fetch_add((uint64_t)1, std::memory_order_relaxed);
    g_woVerts.fetch_add((uint64_t)n, std::memory_order_relaxed);
    g_woCells.fetch_add((uint64_t)cells, std::memory_order_relaxed);
    g_woCross.fetch_add(cross, std::memory_order_relaxed);
    g_woSameW.fetch_add(sameW, std::memory_order_relaxed);
    woAtomicMaxDouble(g_woWorstBits, maxDev);

    if (!woVerify(inVerts, g, outVerts)) {
        fprintf(stderr, "[WELD-ORACLE-MISMATCH] re-derived grouping did not reproduce the weld "
                        "(verts=%u cells=%u outVerts=%u) -- deviations NOT reported\n",
                n, cells, (uint32_t)outVerts.size());
        fflush(stderr);
        return;
    }

    fprintf(stderr,
            "[WELD-ORACLE] verts=%u cells=%u crossJointCells=%llu maxDev=%.4f meanDev=%.4f poses=%u "
            "sameDominantWeightCells=%llu mergedCells=%llu foldedVerts=%llu foldedMaxDev=%.4f "
            "foldedMeanDev=%.4f restMaxDev=%.4f restMeanDev=%.4f keyMode=%s\n",
            n, cells, (unsigned long long)cross, maxDev, meanDev, kPoses,
            (unsigned long long)sameW, (unsigned long long)merged, (unsigned long long)folded,
            maxFold, foldMean, rest.maxAll, restMean, keyMode);
    fflush(stderr);

    fprintf(stderr,
            "[WELD-ORACLE-AGG] calls=%llu verts=%llu cells=%llu crossJointCells=%llu "
            "sameDominantWeightCells=%llu worstMaxDev=%.4f\n",
            (unsigned long long)g_woCalls.load(std::memory_order_relaxed),
            (unsigned long long)g_woVerts.load(std::memory_order_relaxed),
            (unsigned long long)g_woCells.load(std::memory_order_relaxed),
            (unsigned long long)g_woCross.load(std::memory_order_relaxed),
            (unsigned long long)g_woSameW.load(std::memory_order_relaxed),
            woUnbits(g_woWorstBits.load(std::memory_order_relaxed)));
    fflush(stderr);
}

/* CPU-weld entry point (joint-aware or position-only key -- cellKey() itself selects the
 * layout, so the re-derivation always matches the layout the weld just used). */
inline void weldOracleCpu(const std::vector<SkinnedPBRVertex>& inVerts,
                          const std::vector<SkinnedPBRVertex>& outVerts,
                          float cellSize) {
    if (!weldOracleEnabled()) return;
    WoGrouping g;
    const char* why = nullptr;
    woGroupByKey(inVerts, cellSize, g, why);
    if (why) {
        fprintf(stderr, "[WELD-ORACLE-SKIP] cpu grouping unavailable (%s)\n", why);
        fflush(stderr);
        return;
    }
    woAnalyse(inVerts, outVerts, g,
              r71_genlod_jointweld() ? "joint-aware-18/10" : "position-only-20");
}

/* GPU-weld entry point: repOf comes straight from grid_weld.comp's atomicMin table. */
inline void weldOracleRep(const std::vector<SkinnedPBRVertex>& inVerts,
                          const std::vector<SkinnedPBRVertex>& outVerts,
                          const uint32_t* repOf) {
    if (!weldOracleEnabled()) return;
    WoGrouping g;
    const char* why = nullptr;
    woGroupByRepOf(inVerts, repOf, g, why);
    if (why) {
        fprintf(stderr, "[WELD-ORACLE-SKIP] gpu grouping unavailable (%s)\n", why);
        fflush(stderr);
        return;
    }
    woAnalyse(inVerts, outVerts, g, r71_genlod_jointweld()
                  ? "gpu-joint-aware-18/10" : "gpu-position-only-20");
}

}  // namespace

/* See mesh_decimate.h. The anonymous-namespace rule above stays the single definition; these are
 * thin exported wrappers so the GPU module can use the identical rule instead of a copy of it. */
uint32_t r71_genlod_dominant_joint_sig(const SkinnedPBRVertex& v) {
    return dominantJointSig(v);
}

bool r71_genlod_force_cpu_weld() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_FORCECPU");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}

uint32_t decimate_grid_weld(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                cellSize,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts)
{
    outVerts.clear();
    outIdx.clear();
    outRangeStarts.clear();
    outRangeCounts.clear();
    if (inVerts.size() < 3 || inIdx.size() < 3 || cellSize <= 0.0f) return 0;

    /* Bounding box (object-local, already BSM-baked). */
    float bmin[3] = { inVerts[0].pos[0], inVerts[0].pos[1], inVerts[0].pos[2] };
    float bmax[3] = { bmin[0], bmin[1], bmin[2] };
    for (const auto& v : inVerts) {
        for (int k = 0; k < 3; ++k) {
            bmin[k] = std::min(bmin[k], v.pos[k]);
            bmax[k] = std::max(bmax[k], v.pos[k]);
        }
    }

    /* Collapse each cell to its FIRST vertex (input order) — the dominant endpoint,
     * copied verbatim so skin weights stay 1:1. */
    std::unordered_map<uint64_t, uint32_t> cellToRep;
    cellToRep.reserve(inVerts.size());
    std::vector<uint32_t> remap(inVerts.size(), UINT32_MAX);
    outVerts.reserve(inVerts.size());

    /* Joint-aware mode (OPENGIRL_GENLOD_JOINTWELD=1, default OFF) folds the DOMINANT joint
     * index into the cell key so vertices following different bones never share a cell; OFF
     * keeps the position-only key -- the signature is not even computed then, and cellKey
     * returns exactly the same uint64 it returned before this change. */
    const bool jointWeld = r71_genlod_jointweld();
    for (uint32_t i = 0; i < (uint32_t)inVerts.size(); ++i) {
        const uint32_t sig = jointWeld ? dominantJointSig(inVerts[i]) : 0u;
        const uint64_t key = cellKey(inVerts[i].pos, bmin, cellSize, sig);
        auto it = cellToRep.find(key);
        if (it == cellToRep.end()) {
            const uint32_t rep = (uint32_t)outVerts.size();
            cellToRep.emplace(key, rep);
            outVerts.push_back(inVerts[i]);  // verbatim dominant endpoint
            remap[i] = rep;
        } else {
            remap[i] = it->second;
        }
    }

    if (outVerts.size() < 3) {  // welded to fewer than one triangle — no-op, keep HIGH
        outVerts.clear();
        return 0;
    }

    /* Remap the index buffer range-by-range, dropping degenerate triangles, and
     * rebuild the per-submesh ranges (start = cumulative, count = 3 * survivors). */
    const uint32_t nRanges = (!rangeStarts || !rangeCounts || rangeCount == 0) ? 1u : rangeCount;
    outRangeStarts.assign(nRanges, 0);
    outRangeCounts.assign(nRanges, 0);
    outIdx.reserve(inIdx.size());

    size_t rangeBegin = 0;
    const uint32_t nv = (uint32_t)inVerts.size();
    for (uint32_t r = 0; r < nRanges; ++r) {
        size_t b = 0, e = 0;
        if (nRanges == 1 && (!rangeStarts || !rangeCounts)) {
            b = 0; e = inIdx.size();
        } else {
            b = (size_t)(rangeStarts[r] < 0 ? 0 : rangeStarts[r]);
            e = b + (size_t)(rangeCounts[r] < 0 ? 0 : rangeCounts[r]);
            if (e > inIdx.size()) e = inIdx.size();
        }
        outRangeStarts[r] = (int32_t)outIdx.size();
        const size_t triCount = (e - b) / 3;
        for (size_t t = 0; t < triCount; ++t) {
            const uint32_t ia = inIdx[b + t * 3 + 0];
            const uint32_t ib = inIdx[b + t * 3 + 1];
            const uint32_t ic = inIdx[b + t * 3 + 2];
            if (ia >= nv || ib >= nv || ic >= nv) continue;   /* [review D2] out-of-range face: dropped, never read */
            const uint32_t a = remap[ia];
            const uint32_t b1 = remap[ib];
            const uint32_t c = remap[ic];
            if (a == b1 || b1 == c || a == c) continue;  // degenerate
            // Spike guard: drop if the weld stretched any edge > 3x its original
            // length (a thin feature's cross-section collapses to one cell).
            const float o2 = triMaxEdgeLen2(inVerts[ia], inVerts[ib], inVerts[ic]);
            const float r2 = triMaxEdgeLen2(outVerts[a], outVerts[b1], outVerts[c]);
            if (r2 > o2 * 9.0f + 1e-8f) continue;
            outIdx.push_back((uint16_t)a);
            outIdx.push_back((uint16_t)b1);
            outIdx.push_back((uint16_t)c);
        }
        outRangeCounts[r] = (int32_t)(outIdx.size() - (size_t)outRangeStarts[r]);
        (void)rangeBegin;
    }

    if (outIdx.empty()) {  // every triangle collapsed — no-op, keep HIGH
        outVerts.clear();
        outRangeStarts.clear();
        outRangeCounts.clear();
        return 0;
    }
    return (uint32_t)outVerts.size();
}

uint32_t decimate_grid_weld_to_frac(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                targetFrac,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts)
{
    targetFrac = std::max(0.02f, std::min(0.90f, targetFrac));
    float cell = decimate_cell_size_for_frac(inVerts, targetFrac);
    /* WELD ORACLE (OPENGIRL_GENLOD_WELD_ORACLE=1, DEFAULT OFF): the cell size of the LAST
     * weld executed, so the read-only re-derivation below reproduces the weld that was
     * KEPT rather than one of the discarded iterations. Unused when the gate is off. */
    float oracleCell = cell;
    uint32_t n = 0;
    for (int iter = 0; iter < 5; ++iter) {
        oracleCell = cell;
        n = decimate_grid_weld(inVerts, inIdx, rangeStarts, rangeCounts, rangeCount,
                               cell, outVerts, outIdx, outRangeStarts, outRangeCounts);
        if (n == 0) return 0;
        const float actual = (float)outVerts.size() / (float)inVerts.size();
        /* Land within ~0.85x of the target (or stop after 5 tries). */
        if (actual >= targetFrac * 0.85f || iter == 4) break;
        /* Over-reduced (clustered mesh): shrink the cell -> more verts survive. */
        cell *= std::cbrt(actual / targetFrac);
    }
    /* WELD ORACLE (OPENGIRL_GENLOD_WELD_ORACLE=1, DEFAULT OFF): measure the kept weld.
     * READ-ONLY -- it re-derives the cell grouping and never writes to any output. */
    if (weldOracleEnabled()) weldOracleCpu(inVerts, outVerts, oracleCell);
    return n;
}

uint32_t decimate_compact_from_rep(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const uint32_t*                      repOf,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    bool                                 identitySpace)
{
    outVerts.clear();
    outIdx.clear();
    outRangeStarts.clear();
    outRangeCounts.clear();
    const uint32_t nv = (uint32_t)inVerts.size();
    if (!repOf || nv < 3 || inIdx.size() < 3) return 0;
    /* NOTE: the >65535 FALLBACK is handled below, after the representative pass -- it is a
     * fallback to compaction, not a bail. See the block at dedupIdentity. */
    /* Mark representatives (repOf[i] <= i by the lowest-index election, so this
     * is a forward pass), then assign BAND indices in input order -- the same
     * verbatim dominant-endpoint copies the CPU weld emits. */
    std::vector<uint8_t> isRep(nv, 0);
    for (uint32_t i = 0; i < nv; ++i) {
        const uint32_t r = repOf[i];
        if (r >= nv) return 0;          /* corrupt representative -- fail loud, keep HIGH */
        isRep[r] = 1;
    }
    /* DEDUP IDENTITY SPACE, AND THE >65535 FALLBACK (BoxName ruling, 2026-09-22).
     *
     * IN IDENTITY SPACE the band lane owns NO vertex buffer: compactOf is the identity map,
     * so remap[i] == repOf[i] and every emitted index is an ORIGINAL vertex index that the
     * draw serves out of mesh.high.vb. outVerts is therefore a verbatim copy of the whole
     * input rather than a compaction -- and that copy is what r71_upload_band_slot MEASURES
     * to decide the slot's vertex_buffer (see dedupBandOwnsVb). The copy is not decoration:
     * it is the only witness that distinguishes this space from a compacted one, and unlike
     * a carried flag it cannot be stale -- a band-cache file written by an earlier build
     * has no flag to be stale about.
     *
     * ABOVE 65535 SOURCE VERTICES THE IDENTITY SPACE DOES NOT EXIST: the band IB is u16 and
     * an original index no longer fits. That is a FALLBACK, not a drop -- the old compaction
     * runs, the band keeps its own vertex buffer, and the upload measures that too and
     * uploads one. Returning 0 here would remove the band lane entirely (the callers read 0
     * as "keep drawing HIGH"), a fidelity loss the u16 ceiling does not require. */
    /* [review F3] gated on the caller's switch (the DEDUP producer switch in makeBand). */
    const bool dedupIdentity = identitySpace && (nv <= 65535u);
    uint32_t nReps = 0;
    for (uint32_t i = 0; i < nv; ++i) nReps += isRep[i];
    std::vector<uint32_t> compactOf(nv, UINT32_MAX);
    if (dedupIdentity) {
        for (uint32_t i = 0; i < nv; ++i) compactOf[i] = i;
        outVerts.assign(inVerts.begin(), inVerts.end());
    } else {
        outVerts.reserve(nv);
        for (uint32_t i = 0; i < nv; ++i) {
            if (!isRep[i]) continue;
            compactOf[i] = (uint32_t)outVerts.size();
            outVerts.push_back(inVerts[i]);
        }
    }
    if (nReps < 3 || outVerts.size() < 3) {   // welded to fewer than one triangle — keep HIGH
                                              // (nReps: the survivor count in EITHER space)
        outVerts.clear();
        return 0;
    }

    /* Band remap (identity or compacted -- see dedupIdentity), then the SAME index remap
     * and range rebuild as the CPU weld. */
    std::vector<uint32_t> remap(nv);
    for (uint32_t i = 0; i < nv; ++i) remap[i] = compactOf[repOf[i]];

    const uint32_t nRanges = (!rangeStarts || !rangeCounts || rangeCount == 0) ? 1u : rangeCount;
    outRangeStarts.assign(nRanges, 0);
    outRangeCounts.assign(nRanges, 0);
    outIdx.reserve(inIdx.size());
    for (uint32_t r = 0; r < nRanges; ++r) {
        size_t b = 0, e = 0;
        if (nRanges == 1 && (!rangeStarts || !rangeCounts)) {
            b = 0; e = inIdx.size();
        } else {
            b = (size_t)(rangeStarts[r] < 0 ? 0 : rangeStarts[r]);
            e = b + (size_t)(rangeCounts[r] < 0 ? 0 : rangeCounts[r]);
            if (e > inIdx.size()) e = inIdx.size();
        }
        outRangeStarts[r] = (int32_t)outIdx.size();
        const size_t triCount = (e - b) / 3;
        for (size_t t = 0; t < triCount; ++t) {
            const uint32_t ia = inIdx[b + t * 3 + 0];
            const uint32_t ib = inIdx[b + t * 3 + 1];
            const uint32_t ic = inIdx[b + t * 3 + 2];
            if (ia >= nv || ib >= nv || ic >= nv) continue;   /* [review D2] out-of-range face: dropped, never read */
            const uint32_t a = remap[ia];
            const uint32_t b1 = remap[ib];
            const uint32_t c = remap[ic];
            if (a == b1 || b1 == c || a == c) continue;  // degenerate
            // Spike guard: drop if the weld stretched any edge > 3x its original
            // length (a thin feature's cross-section collapses to one cell).
            const float o2 = triMaxEdgeLen2(inVerts[ia], inVerts[ib], inVerts[ic]);
            const float r2 = triMaxEdgeLen2(outVerts[a], outVerts[b1], outVerts[c]);
            if (r2 > o2 * 9.0f + 1e-8f) continue;
            outIdx.push_back((uint16_t)a);
            outIdx.push_back((uint16_t)b1);
            outIdx.push_back((uint16_t)c);
        }
        outRangeCounts[r] = (int32_t)(outIdx.size() - (size_t)outRangeStarts[r]);
    }

    if (outIdx.empty()) {                // every triangle collapsed — keep HIGH
        outVerts.clear();
        outRangeStarts.clear();
        outRangeCounts.clear();
        return 0;
    }
    /* WELD ORACLE (OPENGIRL_GENLOD_WELD_ORACLE=1, DEFAULT OFF): repOf IS the GPU weld's
     * cell grouping (grid_weld.comp's atomicMin representative table), so this measures
     * the shipped position-only GPU weld exactly. READ-ONLY. */
    if (weldOracleEnabled()) weldOracleRep(inVerts, outVerts, repOf);
    return (uint32_t)outVerts.size();
}

float decimate_cell_size_for_frac(
    const std::vector<SkinnedPBRVertex>& verts,
    float                                targetFrac)
{
    if (verts.size() < 3) return 0.0f;
    targetFrac = std::max(0.01f, std::min(0.99f, targetFrac));

    float bmin[3] = { verts[0].pos[0], verts[0].pos[1], verts[0].pos[2] };
    float bmax[3] = { bmin[0], bmin[1], bmin[2] };
    for (const auto& v : verts) {
        for (int k = 0; k < 3; ++k) {
            bmin[k] = std::min(bmin[k], v.pos[k]);
            bmax[k] = std::max(bmax[k], v.pos[k]);
        }
    }
    const double dx = (double)(bmax[0] - bmin[0]);
    const double dy = (double)(bmax[1] - bmin[1]);
    const double dz = (double)(bmax[2] - bmin[2]);
    const double volume = std::max(dx * dy * dz, 1e-12);

    /* Ncells ~= volume / cell^3 ; target verts ~= min(V, Ncells) = targetFrac * V
     * => cell ~= (volume / (targetFrac * V))^(1/3). Heuristic only — real
     * distribution makes this approximate; the gate tunes it. */
    const double targetCells = (double)verts.size() * (double)targetFrac;
    const double cell = std::cbrt(volume / targetCells);
    return (float)std::max(cell, 1e-6);
}
