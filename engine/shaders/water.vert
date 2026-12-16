#version 450

// Water vertex shader — water-arc Phase 2: Gerstner wave displacement.
// Sums 4 trochoidal waves on the mesh-local xz plane and emits world
// position + analytic normal + per-vertex foam-factor (peak crest signal
// used by Phase 4 shoreline foam).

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
layout(location = 3) out vec3 fragWorldNormal;
layout(location = 4) out float fragFoamFactor;

const float PI = 3.14159265359;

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

// One Gerstner wave contribution to (dx, dy, dz). Also accumulates
// partial derivatives so the caller can build an analytic normal.
//
// formula (Tessendorf-style trochoidal):
//   x_offset = Q * A * D.x * cos(phase)
//   z_offset = Q * A * D.y * cos(phase)
//   y_offset =     A       * sin(phase)
// where phase = dot(D, P0.xz) * w + speed * t
struct WaveContrib {
    vec3 disp;        // (dx, dy, dz) added to P0
    vec3 dPdx_acc;    // partial derivative wrt mesh-local x
    vec3 dPdz_acc;    // partial derivative wrt mesh-local z
    float foam;       // crest-foam signal (≥ 0)
};

// Rotate a 2D direction by angle a (radians).
vec2 rot2(vec2 v, float a) {
    float c = cos(a), s = sin(a);
    return vec2(c * v.x - s * v.y, s * v.x + c * v.y);
}

WaveContrib gerstner(vec2 D, float w, float A, float Q, float speed, vec2 P0, float t, float ph0) {
    float phase = dot(D, P0) * w + speed * t + ph0;
    float c = cos(phase);
    float s = sin(phase);
    WaveContrib o;
    o.disp = vec3(Q * A * D.x * c,
                  A * s,
                  Q * A * D.y * c);
    // d(disp)/d(P0.x):
    //   d(x_off)/dx = -Q*A*D.x*D.x * w * s
    //   d(y_off)/dx =     A * D.x * w * c
    //   d(z_off)/dx = -Q*A*D.y*D.x * w * s
    float WA = w * A;
    o.dPdx_acc = vec3(-Q * WA * D.x * D.x * s,
                       WA * D.x * c,
                      -Q * WA * D.y * D.x * s);
    o.dPdz_acc = vec3(-Q * WA * D.x * D.y * s,
                       WA * D.y * c,
                      -Q * WA * D.y * D.y * s);
    // Foam signal: peaks when crest is at maximum (sin ≈ 1).
    o.foam = max(s, 0.0) * A;
    return o;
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
    float phJit = (wnoise(P0xz * 0.035) - 0.5) * 3.0;
    // Speeds x1.33 (yeuph 2026-07-05: "waves moving like one third faster").
    WaveContrib w0 = gerstner(rot2(D0, -0.54), 2.0*PI/7.0,  0.045,  0.60, 0.56 * spd1, P0xz, t,  1.7 + phJit);
    // REAL CUSPS (yeuph 2026-07-05, approved): a Gerstner sea cusps when local
    // steepness sum(Q*k*A) approaches 1. The old table totaled 0.23 — incapable
    // of cusping anywhere. Now ~0.74, concentrated in the MICRO trains (high k
    // buys curvature with centimeters of height), so sharp cycloid cusps form
    // wherever phases stack and their facets catch the light geometrically.
    // Sea height barely changes; w0 swell stays smooth.
    WaveContrib w1 = gerstner(rot2(D0,  0.31), 2.0*PI/4.5,  0.028, 0.92, 0.88 * spd1, P0xz, t,  4.2 - phJit);
    WaveContrib w2 = gerstner(rot2(D1,  0.12), 2.0*PI/3.0,  0.020, 0.95, 1.20 * spd2, P0xz, t,  0.6 + phJit);
    WaveContrib w3 = gerstner(rot2(D1, -0.40), 2.0*PI/2.0,  0.014, 0.95, 1.53 * spd2, P0xz, t,  3.1 - phJit);
    WaveContrib w4 = gerstner(rot2(D0,  0.66), 2.0*PI/1.4,  0.018, 0.95, 1.93 * spd1, P0xz, t,  5.5 + phJit);
    WaveContrib w5 = gerstner(rot2(D1, -0.21), 2.0*PI/0.9,  0.016, 0.95, 2.39 * spd2, P0xz, t,  2.4 - phJit);
    WaveContrib w6 = gerstner(rot2(D0,  0.09), 2.0*PI/0.55, 0.016, 0.95, 2.79 * spd1, P0xz, t,  0.9 - phJit);
    WaveContrib w7 = gerstner(rot2(D1,  0.47), 2.0*PI/0.35, 0.014, 0.95, 3.19 * spd2, P0xz, t,  4.8 + phJit);

    vec3 dispSum = w0.disp + w1.disp + w2.disp + w3.disp + w4.disp + w5.disp + w6.disp + w7.disp;
    vec3 dPdx    = vec3(1.0, 0.0, 0.0) + w0.dPdx_acc + w1.dPdx_acc + w2.dPdx_acc + w3.dPdx_acc
                                       + w4.dPdx_acc + w5.dPdx_acc + w6.dPdx_acc + w7.dPdx_acc;
    vec3 dPdz    = vec3(0.0, 0.0, 1.0) + w0.dPdz_acc + w1.dPdz_acc + w2.dPdz_acc + w3.dPdz_acc
                                       + w4.dPdz_acc + w5.dPdz_acc + w6.dPdz_acc + w7.dPdz_acc;

    vec3 displacedWorld = worldP0.xyz + dispSum;
    vec3 normal = normalize(cross(dPdz, dPdx));

    // Foam factor — combined crest signal, normalised so a fully crested
    // surface gives ~1.0. Consumed by the crest-foam term in water.frag.
    // Scale bumped 4->7 to compensate for the lower wave amplitudes above, so
    // foam still registers on sharp crests (water.frag then keeps it small).
    // Foam gain CUT (9 -> 4.5) so only genuinely coincident crests register —
    // whitecaps as sparse decoration, not smears (yeuph 2026-07-05 round 2);
    // water.frag then thresholds + noise-breaks what remains.
    fragFoamFactor = clamp((w0.foam + w1.foam + w2.foam + w3.foam
                          + w4.foam + w5.foam + w6.foam + w7.foam) * 4.5, 0.0, 1.0);

    fragWorldPos    = displacedWorld;
    fragWorldNormal = normal;
    fragTexCoord    = inTexCoord;
    vec4 clipPos    = scene.proj * scene.view * vec4(displacedWorld, 1.0);
    fragClipPos     = clipPos;
    gl_Position     = clipPos;
}
