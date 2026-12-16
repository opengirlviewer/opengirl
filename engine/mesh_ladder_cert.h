/* mesh_ladder_cert.h -- R1b: per-level IMAGE certification of a prefix ladder (residency design sections 1 step 8, 4, 8).
 *
 * The switch distance d_cert(m, L, tier) is measured with the fidelity gate's own renderer and metric
 * (engine/fidelity_raster.h: shaded software raster -- Lambert on the interpolated normal plus a UV-driven procedural
 * texture, 8-bit sRGB, CIEDE2000 -- 8 view directions, worst view per object):
 *   - the camera sweeps far -> near in steps of 2^(1/stepsPerOctave) pixels-per-metre, from an object radius of 0.25 px
 *     to radiusPxMax px (never nearer than 1 m), at H = 1080;
 *   - at every step level L is compared with HIGH (level 0) AND with its finer neighbour L-1 (the TRANSITION row), at
 *     REST and in the gate's 3 canonical POSES (coordinator ruling 09-22 21:3x: poses add up to 4 visibly different px);
 *     every mesh in a pose is skinned with its own verbatim weights and the shader's rule;
 *   - FAITHFUL (ruling): 0 pixels at CIEDE2000 >= 0.5 in every view and pose, vs HIGH and vs L-1, there and at every
 *     farther step. LOSSY: <= 1 pixel at CIEDE2000 >= 1. AGGRESSIVE keeps the 4 px geometric proxy;
 *   - d_cert is made monotone in L and stored in LevelRec::dCert[tier] as the 1080p distance; the draw rule scales it by
 *     H/1080 (gate v2 section 6: per-object pixel counts are identical at matched pixels-per-metre).
 * The REST-ONLY vs-HIGH certificate is kept separately (CertLevelInfo::ppmRest) -- it is what the gate tool's certLadder
 * computes, and the R1b oracle compares the two.
 * PIN CLASS: FREE (pure CPU; any worker thread).
 */
#pragma once

#include "mesh_ladder.h"

#include <vector>

struct CpuMesh;

namespace ladder {

struct CertParams {
    double stepsPerOctave = 6.0;    /* the gate's --ladder-steps default */
    double radiusPxMax    = 256.0;  /* nearest step: object radius in px (and never nearer than 1 m) */
    bool   transitions    = true;   /* include the L-1 -> L transition row */
    bool   posed          = true;   /* add the 3 canonical poses (needs the rig: jointNames + invBind) */
    /* thresholds: fidelity_raster strictness level index (0 = dE2000 >= 1, 1 = dE2000 >= 0.5) and the allowed pixels */
    int    faithfulLev = 1;  long faithfulPx = 0;
    int    lossyLev    = 0;  long lossyPx    = 1;
    /* > 0: the FAITHFUL rule counts a pixel as different at CIEDE2000 >= this (or a coverage flip) instead of the
     * strictness level above -- the sensitivity arm (0.5, 1, 2, 3). */
    double faithfulDE = 0.0;
};

struct CertLevelInfo {
    double dFaithful = 0.0, dLossy = 0.0;       /* before the monotone fold, 1080p metres (+inf = never) */
    double ppmRest[2] = { 0.0, 0.0 };           /* rest-only vs-HIGH certificate [0 = FAITHFUL rule, 1 = LOSSY rule] */
    bool   censored[2] = { false, false };      /* the full rule never failed down to the nearest step */
    /* FAITHFUL rule, at the step where it first failed: the differing pixels (worst view, summed over poses, vs HIGH)
     * split into coverage flips (silhouette), 1-LSB shading (max channel diff 1) and larger shading changes */
    long   failCov = 0, failLsb1 = 0, failShade = 0;
};
struct CertInfo {
    std::vector<CertLevelInfo> levels;
    double R = 0.0, center[3] = { 0, 0, 0 };
    double ppmLo = 0.0, ppmHi = 0.0;
    int    steps = 0, poses = 1;
    long   renders = 0;
    double ms = 0.0;
};

/* VISIBLE-PIXEL COST CURVES (owner ruling 09-23 06:23, the per-FRAME budget selector). For every level, the pixels at
 * CIEDE2000 >= 1 or a coverage flip vs HIGH, one instance, worst of the 8 views, max over rest + 3 poses, on a
 * kCurveRefH-high (2160) 16:9 target, at output pixels-per-metre ppm_k = ppm0 * step^k: ppm0 puts the object's bounding
 * radius at 0.25 px, the last sample at radiusPxMax px (never nearer than nearestM at kCurveRefH). Written into
 * L.costCurve / the header's curve fields; certHash is refreshed. */
struct CurveParams {
    double stepsPerOctave = 2.0;    /* samples per doubling of ppm (sqrt 2 steps) */
    double radiusPxMax    = 256.0;  /* last sample: object radius in output px */
    double nearestM       = 0.5;    /* ... and never nearer than this at the reference height */
    int    maxPoints      = 32;
    /* A level whose cost reaches capPx at two consecutive samples is stored SATURATED (65535 = refuse -> HIGH) from there
     * on and no longer rendered. 4,096 px is 10x the 4K frame budget (0.005 % = 415 px) and 2.5x the 8K one (1,659 px):
     * no frame budget can ever spend it, and those near samples (renders up to 512^2 px) dominate the sweep's cost. */
    long   capPx          = 4096;
    bool   posed          = true;
};
struct CurveInfo { int points = 0; long renders = 0; double ms = 0.0; double R = 0.0; };
bool ladder_cost_curve(Ladder& L, const CurveParams& p, CurveInfo* info = nullptr, const CpuMesh* rig = nullptr);

/* Certify every level of L in place (dCert[FAITHFUL], dCert[LOSSY], certSource = 1, certHash). `rig` supplies the
 * inverse binds for the poses (the CpuMesh the ladder was built from); nullptr = rest only. */
bool ladder_certify(Ladder& L, const CertParams& p, CertInfo* info = nullptr, const CpuMesh* rig = nullptr);

}  // namespace ladder
