#version 450
#extension GL_GOOGLE_include_directive : require

// Water vertex shader — water-arc Phase 2: Gerstner wave displacement.
// Sums 4 trochoidal waves on the mesh-local xz plane and emits world
// position. (Wave tilt and whitecaps are worked out per pixel in water.frag.)

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;

    // P7a: EEP Sky parameters
    vec4 skyParam0, skyParam1, skyParam2, skyParam3;
    vec4 skyParam4, skyParam5, skyParam6, skyParam7, skyParam8;
    vec4 skyParam9;  // cloudDensity, shadowAmbient, customSunReady, customMoonReady

    // P7d: Water parameters (water-arc Phase 1: 5 vec4 layout)
    vec4 waterParam0; // waterHeight, fogColor.rgb
    vec4 waterParam1; // fogDensity, normalScale.xyz
    vec4 waterParam2; // fresnelScale, fresnelOffset, phaseTime, blurMultiplier
    vec4 waterParam3; // waveDir1.xy, waveDir2.xy
    vec4 waterParam4; // scaleAbove, scaleBelow, underwaterFogMod, _pad
} scene;

// P4: Transform SSBO (model matrices indexed by gl_InstanceIndex)
layout(std430, set = 0, binding = 6) readonly buffer TransformBuffer {
    mat4 models[];
} transforms;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTexCoord;
layout(location = 3) in vec4 inTangent;

layout(location = 0) out vec3 fragWorldPos;
layout(location = 1) out vec2 fragTexCoord;
layout(location = 2) out vec4 fragClipPos;
layout(location = 17) flat out vec3 wSunTransRel;   // sunlight left after the air, for water.frag
layout(location = 18) flat out vec3 wAmbTrans;
layout(location = 5) flat out vec3 skyBlue[8];   // clear-sky curve for the mirror, see water.vert
layout(location = 13) flat out vec3 skyHaze[4];

#define SKY_STEPS 12
#include "sky_atmosphere.glsl"

// Safe normalize for 2D direction (defaults to +X if length is zero).
vec2 safeNormalize2(vec2 v) {
    float L = length(v);
    return (L > 1e-4) ? (v / L) : vec2(1.0, 0.0);
}

// Perpendicular in xz plane: rotate 90° CCW.
vec2 perp(vec2 v) { return vec2(-v.y, v.x); }

// Value noise for a low-frequency domain warp of the wave field (breaks the
// obvious periodic tiling of the 4-wave Gerstner sum — yeuph 2026-07-04).
float wnoise(vec2 p) {
    vec2 i = floor(p), f = fract(p);
    f = f * f * (3.0 - 2.0 * f);
    float a = fract(sin(dot(i,               vec2(127.1, 311.7))) * 43758.5453);
    float b = fract(sin(dot(i + vec2(1.0,0.0), vec2(127.1, 311.7))) * 43758.5453);
    float c = fract(sin(dot(i + vec2(0.0,1.0), vec2(127.1, 311.7))) * 43758.5453);
    float d = fract(sin(dot(i + vec2(1.0,1.0), vec2(127.1, 311.7))) * 43758.5453);
    return mix(mix(a, b, f.x), mix(c, d, f.x), f.y);
}

// One Gerstner wave contribution to (dx, dy, dz). The tilt of the surface is worked out per pixel, see waveTilt in water.frag.
//
// formula (Tessendorf-style trochoidal):
//   x_offset = Q * A * D.x * cos(phase)
//   z_offset = Q * A * D.y * cos(phase)
//   y_offset =     A       * sin(phase)
// where phase = dot(D, P0.xz) * w + speed * t

// Rotate a 2D direction by angle a (radians).
vec2 rot2(vec2 v, float a) {
    float c = cos(a), s = sin(a);
    return vec2(c * v.x - s * v.y, s * v.x + c * v.y);
}

vec3 gerstner(vec2 D, float w, float A, float Q, float speed, vec2 P0, float t, float ph0) {
    float phase = dot(D, P0) * w + speed * t + ph0;
    float c = cos(phase);
    float s = sin(phase);
    return vec3(Q * A * D.x * c, A * s, Q * A * D.y * c);
}

// The wave clock starts over every WAVE_DAY seconds (same length as in src/Viewer/EEPParser.hs): a number that grows for days gets too coarse for smooth
// waves. Over its last WAVE_TURN seconds the sea turns into the one after the start-over, so nothing jumps.
const float WAVE_DAY = 16384.0, WAVE_TURN = 12.0;

// Where the eight wave trains put the mesh corner p at wave time t.
vec3 seaAt(vec3 p, vec2 P0xz, vec2 D0, vec2 D1, float spd1, float spd2, float phJit, float t) {
    // Speeds x1.33 (yeuph 2026-07-05: "waves moving like one third faster").
    vec3 w0 = gerstner(rot2(D0, -0.54), 2.0*PI/7.0,  0.045,  0.60, 0.56 * spd1, P0xz, t,  1.7 + phJit);
    // REAL CUSPS (yeuph 2026-07-05, approved): a Gerstner sea cusps when local
    // steepness sum(Q*k*A) approaches 1. The old table totaled 0.23 — incapable
    // of cusping anywhere. Now ~0.74, concentrated in the MICRO trains (high k
    // buys curvature with centimeters of height), so sharp cycloid cusps form
    // wherever phases stack and their facets catch the light geometrically.
    // Sea height barely changes; w0 swell stays smooth.
    vec3 w1 = gerstner(rot2(D0,  0.31), 2.0*PI/4.5,  0.028, 0.92, 0.88 * spd1, P0xz, t,  4.2 - phJit);
    vec3 w2 = gerstner(rot2(D1,  0.12), 2.0*PI/3.0,  0.020, 0.95, 1.20 * spd2, P0xz, t,  0.6 + phJit);
    vec3 w3 = gerstner(rot2(D1, -0.40), 2.0*PI/2.0,  0.014, 0.95, 1.53 * spd2, P0xz, t,  3.1 - phJit);
    vec3 w4 = gerstner(rot2(D0,  0.66), 2.0*PI/1.4,  0.018, 0.95, 1.93 * spd1, P0xz, t,  5.5 + phJit);
    vec3 w5 = gerstner(rot2(D1, -0.21), 2.0*PI/0.9,  0.016, 0.95, 2.39 * spd2, P0xz, t,  2.4 - phJit);
    vec3 w6 = gerstner(rot2(D0,  0.09), 2.0*PI/0.55, 0.016, 0.95, 2.79 * spd1, P0xz, t,  0.9 - phJit);
    vec3 w7 = gerstner(rot2(D1,  0.47), 2.0*PI/0.35, 0.014, 0.95, 3.19 * spd2, P0xz, t,  4.8 + phJit);
    return p + w0 + w1 + w2 + w3 + w4 + w5 + w6 + w7;
}

const vec2 SKY_RAY[10] = vec2[10](vec2(0.1, -1.0), vec2(0.1, 0.0), vec2(0.1, 1.0), vec2(0.4, -1.0), vec2(0.4, 0.0), vec2(0.4, 1.0), vec2(0.7, -1.0), vec2(0.7, 0.0), vec2(0.7, 1.0), vec2(1.0, 0.0));   // x = sqrt(sin(height above the horizon)), cos(compass angle to the sun)
const float SKY_FIT_BLUE[80] = float[80](   // least squares: ten rays -> the curve's eight numbers, one row each
    0.13754, 1.45332, 0.13754, -0.41261, -0.47109, -0.41261, 0.41261, -0.08447, 0.41261, -0.17284,
    -1.52372, -5.47109, -1.52372, 4.57115, 6.96881, 4.57115, -4.57115, -0.85770, -4.57115, 2.40741,
    3.44379, 6.07537, 3.44379, -10.33138, -12.67057, -10.33138, 10.33138, 7.11501, 10.33138, -7.40741,
    -2.05761, -2.05761, -2.05761, 6.17284, 6.17284, 6.17284, -6.17284, -6.17284, -6.17284, 6.17284,
    -0.65789, 0.00000, 0.65789, 0.02924, -0.00000, -0.02924, 0.24854, 0.00000, -0.24854, -0.00000,
    1.31579, -0.00000, -1.31579, -1.16959, 0.00000, 1.16959, -1.60819, -0.00000, 1.60819, 0.00000,
    0.65789, -1.31579, 0.65789, -0.02924, 0.05848, -0.02924, -0.24854, 0.49708, -0.24854, 0.00000,
    -1.31579, 2.63158, -1.31579, 1.16959, -2.33918, 1.16959, 1.60819, -3.21637, 1.60819, -0.00000);
const float SKY_FIT_HAZE[40] = float[40](
    0.44949, 0.44949, 0.44949, -0.05219, -0.05219, -0.05219, -0.13300, -0.13300, -0.13300, 0.20707,
    -1.41414, -1.41414, -1.41414, 1.09428, 1.09428, 1.09428, 0.94276, 0.94276, 0.94276, -1.86869,
    1.01010, 1.01010, 1.01010, -1.17845, -1.17845, -1.17845, -0.67340, -0.67340, -0.67340, 2.52525,
    -0.35714, 0.00000, 0.35714, -0.23810, 0.00000, 0.23810, -0.11905, 0.00000, 0.11905, -0.00000);

// == Sunlight through the air (mirror of lighting.frag, see there). Constants MUST match sky.frag. ==
const float ATM_R_PLANET = 6371.0;
const float ATM_H_R      = 8.0;
const float ATM_H_M      = 1.2;
const float ATM_CAM_ALT  = 0.03;

float atmSlantColumn(float r, float h, float cosChi, float H) {
    float X = r / H;
    float c = sqrt(X * 1.5707963);
    if (cosChi >= 0.0) {
        return H * exp(-h / H) * c / ((c - 1.0) * cosChi + 1.0);
    } else {
        float sinChi = sqrt(max(1.0 - cosChi * cosChi, 0.0));
        float h0 = r * sinChi - ATM_R_PLANET;
        float x0 = (r * sinChi) / H;
        float c0 = sqrt(x0 * 1.5707963);
        float upward = H * exp(-h / H) * c / ((c - 1.0) * (-cosChi) + 1.0);
        return 2.0 * c0 * H * exp(-max(h0, 0.0) / H) - upward;
    }
}

float atmOzoneColAbove(float h) {
    if (h <= 10.0) return 15.0;
    if (h <= 25.0) { float d = h - 10.0; return 15.0 - d * d / 30.0; }
    if (h <= 40.0) { float d = 40.0 - h; return d * d / 30.0; }
    return 0.0;
}

vec3 atmSunTau(float hKm, float cosChi) {
    float r = ATM_R_PLANET + hKm;
    float sinChi2 = max(1.0 - cosChi * cosChi, 0.0);
    if (cosChi < 0.0 && r * r * sinChi2 < ATM_R_PLANET * ATM_R_PLANET)
        return vec3(1e9);
    vec3  rBeta    = vec3(5.802e-3, 13.558e-3, 33.1e-3) * (0.5 + scene.skyParam4.xyz * 2.0);
    float mBetaExt = 21.0e-3 * (0.05 + 0.45 * scene.skyParam4.w) * 1.11;
    float densGain = clamp(scene.skyParam7.w * (1.0 / 0.00018), 0.5, 2.0);
    float airR = atmSlantColumn(r, hKm, cosChi, ATM_H_R) * densGain;
    float airM = atmSlantColumn(r, hKm, cosChi, ATM_H_M) * densGain;
    float airO = atmOzoneColAbove(hKm) * airR / max(ATM_H_R * exp(-hKm / ATM_H_R) * densGain, 1e-6);
    return rBeta * airR + vec3(mBetaExt) * airM + vec3(0.650e-3, 1.881e-3, 0.085e-3) * airO;
}

void main() {
    mat4 model = transforms.models[gl_InstanceIndex];
    vec4 worldP0 = model * vec4(inPosition, 1.0);
    vec2 P0xz = worldP0.xz;
    // De-tile (yeuph 2026-07-04): warp the wave sample position with slow low-freq
    // noise so the Gerstner field bends across space instead of repeating in an
    // obvious grid. Subtle — a few metres of shift over a ~65 m scale.
    vec2 warp = vec2(wnoise(P0xz * 0.015), wnoise(P0xz * 0.015 + 41.7)) - 0.5;
    P0xz += warp * 6.0;
    // yeuph 2026-07-05 (live): "slow the waves by 75" — global time scale 0.25
    // keeps every train's relative speed; supersedes the earlier x1.33 bump.
    float t = scene.waterParam2.z * 0.25;  // phaseTime

    // Wave directions: EEP supplies wave1_direction and wave2_direction
    // un-normalized (length = wave-speed * direction). For Phase 2 we
    // normalize for direction and derive per-wave speed from the magnitude.
    vec2 D1raw = scene.waterParam3.xy;
    vec2 D2raw = scene.waterParam3.zw;
    vec2 D0 = safeNormalize2(D1raw);
    vec2 D1 = safeNormalize2(D2raw);

    // Speed scalar — EEP magnitude (≈ 1.7 at FSI) times a per-wave factor.
    float spd1 = max(length(D1raw), 0.5);
    float spd2 = max(length(D2raw), 0.5);

    // Spread-spectrum wave field (yeuph 2026-07-05: the old 4 regular trains
    // marched in formation — coherent crest bands read as "Wind Waker" water).
    // 6 SMALLER waves fanned around the two EEP wind directions with fixed
    // pseudo-random phase offsets, plus a slow spatial PHASE JITTER that breaks
    // crest lines into finite, staggered pieces (the key de-banding lever).
    // Total amplitude ~0.19 vs the old ~0.28 — calmer, finer sea.
    // yeuph 2026-07-05 round 2: waves still too large — DOUBLED the trains
    // (6 -> 8), amplitudes cut ~45% (sum ~0.11), wavelengths shortened. The
    // smallest bands alias on the 16 m grid, which reads as fine chop.
    // (2026-12-21: true for the heights below. The tilt they give the surface is worked out per pixel in water.frag, where no train aliases.)
    float phJit = (wnoise(P0xz * 0.035) - 0.5) * 3.0;
    vec3 displacedWorld = seaAt(worldP0.xyz, P0xz, D0, D1, spd1, spd2, phJit, t);
    float turn = smoothstep(WAVE_DAY - WAVE_TURN, WAVE_DAY, scene.waterParam2.z);
    if (turn > 0.0) displacedWorld = mix(displacedWorld, seaAt(worldP0.xyz, P0xz, D0, D1, spd1, spd2, phJit, t - 0.25 * WAVE_DAY), turn);

    displacedWorld = mix(displacedWorld, worldP0.xyz, scene.lightDir.w);   // the region's own wave picture lies on a flat sheet, see water.frag

    fragWorldPos    = displacedWorld;
    fragTexCoord    = inTexCoord;
    vec4 clipPos    = scene.proj * scene.view * vec4(displacedWorld, 1.0);
    fragClipPos     = clipPos;
    gl_Position     = clipPos;

    float atmSunY = normalize(scene.skyParam0.xyz).y;
    wSunTransRel = exp(-max(atmSunTau(ATM_CAM_ALT, atmSunY) - atmSunTau(ATM_CAM_ALT, 1.0), vec3(0.0)));
    wAmbTrans    = exp(-atmSunTau(25.0, atmSunY));

    // Clear sky for the mirror: ten rays through sky.frag's own atmosphere (toward the sun, square to it, away from it, at three heights, and straight up),
    // boiled down to a short curve in log colour that water.frag reads at the height and direction each wave mirrors. The result is the same for every corner,
    // so it goes down flat, and only corners whose cell can be on screen work it out (a corner feeds the two triangles 16 m toward +x and +z of it).
    for (int i = 0; i < 8; i++) skyBlue[i] = vec3(0.0);
    for (int i = 0; i < 4; i++) skyHaze[i] = vec3(0.0);
    vec4 cell = scene.proj * scene.view * vec4(worldP0.x + 8.0, worldP0.y, worldP0.z + 8.0, 1.0); const float CELL_R = 12.5;
    if (cell.w > -CELL_R && abs(cell.x) < cell.w + CELL_R * sqrt(1.0 + scene.proj[0][0] * scene.proj[0][0])
                         && abs(cell.y) < cell.w + CELL_R * sqrt(1.0 + scene.proj[1][1] * scene.proj[1][1])) {
        // the region's sky numbers -> scattering, exactly as in atmosphere()
        vec3 rBeta = RAYLEIGH_BETA_NEW * (0.5 + scene.skyParam4.xyz * 2.0); float mBetaScat = MIE_BETA_KM * (0.05 + 0.45 * scene.skyParam4.w);
        float densGain = clamp(scene.skyParam7.w * (1.0 / 0.00018), 0.0, 2.0);
        vec3 skySun = normalize(scene.skyParam0.xyz); vec2 toSun = normalize(skySun.xz + vec2(1e-5, 0.0));
        for (int r = 0; r < 10; r++) {
            float s = SKY_RAY[r].x * SKY_RAY[r].x, c = SKY_RAY[r].y; vec2 az = (c * toSun + sqrt(1.0 - c * c) * vec2(-toSun.y, toSun.x)) * sqrt(1.0 - s * s);
            vec3 dir = vec3(az.x, s, az.y), air, haze, bounce; float mu = dot(dir, skySun);
            skyMarch(dir, skySun, rBeta, mBetaScat * 1.11, densGain, air, haze, bounce);
            air *= rBeta * (3.0 / (16.0 * PI) * SUN_E); haze *= mBetaScat * SUN_E; bounce *= rBeta * (rBeta / max(rBeta.r, max(rBeta.g, rBeta.b))) * (0.6 / (4.0 * PI) * SUN_E);
            vec3 lnBlue = log(max(air + bounce / (1.0 + mu * mu), vec3(1e-6))), lnHaze = log(max(haze, vec3(1e-6)));
            for (int i = 0; i < 8; i++) skyBlue[i] += SKY_FIT_BLUE[i * 10 + r] * lnBlue;
            for (int i = 0; i < 4; i++) skyHaze[i] += SKY_FIT_HAZE[i * 10 + r] * lnHaze;
        }
    }
}
