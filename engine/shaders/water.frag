#version 450
#extension GL_GOOGLE_include_directive : require

// P7d: Water fragment shader (cite: INT-ENV-001)
// Dual normal-map scrolling, Fresnel reflection/refraction blend.
// Simplified: no screen-space refraction copy; uses procedural coloring.

const float PI = 3.14159265359;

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

// P3: Light SSBO (for specular highlights on water)
struct GPULight {
    vec4 positionAndType;
    vec4 colorAndIntensity;
    vec4 params;
    vec4 spot;   // [LLAW] stride mirror of GPULightData (vk_context.h); unused here
};
layout(std430, set = 0, binding = 5) readonly buffer LightBuffer {
    uint lightCount;
    uint _pad0, _pad1, _pad2;
    GPULight lights[];
} lightBuf;

layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) in vec2 fragTexCoord;
layout(location = 2) in vec4 fragClipPos;

layout(location = 17) flat in vec3 wSunTransRel;  // sunlight left after the air at sea level, 1 = sun overhead
layout(location = 18) flat in vec3 wAmbTrans;     // the same for the air 25 km up: the light of the twilight sky
layout(location = 5) flat in vec3 skyBlue[8];   // clear-sky curve for the mirror, see water.vert
layout(location = 13) flat in vec3 skyHaze[4];
layout(location = 0) out vec4 outColor;
#include "water_own_waves.glsl"

// Hash-based noise for wave variation
float hash(vec2 p) {
    return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453);
}

// Simple 2D noise
float noise(vec2 p) {
    vec2 i = floor(p);
    vec2 f = fract(p);
    f = f * f * (3.0 - 2.0 * f);

    float a = hash(i);
    float b = hash(i + vec2(1.0, 0.0));
    float c = hash(i + vec2(0.0, 1.0));
    float d = hash(i + vec2(1.0, 1.0));

    return mix(mix(a, b, f.x), mix(c, d, f.x), f.y);
}

// Slope of noise(), exact, from one lookup.
vec2 noiseSlope(vec2 p) {
    vec2 i = floor(p), f = fract(p), u = f * f * (3.0 - 2.0 * f), du = 6.0 * f * (1.0 - f);
    float a = hash(i), b = hash(i + vec2(1.0, 0.0)), c = hash(i + vec2(0.0, 1.0)), d = hash(i + vec2(1.0, 1.0));
    return du * vec2(mix(b - a, d - c, u.y), mix(c - a, d - b, u.x));
}

// ══ One-atmosphere water lighting (fable 2026-07-05; mirror of lighting.frag —
// see there for rationale). Constants/EEP mappings MUST match sky.frag. ══
// The sums themselves are in water.vert: they are the same for the whole picture.

// The wave clock starts over every WAVE_DAY seconds (same length as in src/Viewer/EEPParser.hs): a number that grows for days gets too coarse for smooth
// waves. Over its last WAVE_TURN seconds the sea turns into the one after the start-over, so nothing jumps.
const float WAVE_DAY = 16384.0, WAVE_TURN = 12.0;

// == Wave tilt, worked out at this pixel. == The mesh has a corner only every 16 m, the waves are 0.35 to 7 m long: tilts from the corners made whole
// 16 m areas swing in and out of the sun's path together, and slid along with the camera. Eight trains with water.vert's lengths and speeds. The short four
// are turned wider apart and leveled a little, so no lattice shows: slow curves bend them all, and the short ones ride on the long ones and the ripples.
// xy = slope of the sea along world x and z; z = slope spread (one axis) of the waves too fine for this pixel, which can't be drawn.
vec3 waveTilt(vec2 p, vec2 ripple, float t) {
    vec2 a = scene.waterParam3.xy, b = scene.waterParam3.zw;
    float la = length(a), lb = length(b);
    a = la > 1e-4 ? a / la : vec2(1.0, 0.0); b = lb > 1e-4 ? b / lb : vec2(1.0, 0.0);
    vec4 spd = max(vec4(la, la, lb, lb), 0.5) * t;
    vec2 fx = dFdx(p), fy = dFdy(p);
    p -= 0.70 * ripple;
    const vec4 K1 = 2.0 * PI / vec4(7.0, 4.5, 3.0, 2.0), K2 = 2.0 * PI / vec4(1.4, 0.55, 0.9, 0.35);
    const vec4 H1 = vec4(0.045, 0.028, 0.020, 0.014), H2 = vec4(0.022, 0.016, 0.019, 0.010);
    const vec4 C1 = cos(vec4(-0.54, 0.31, 0.12, -0.40)), S1 = sin(vec4(-0.54, 0.31, 0.12, -0.40));
    const vec4 C2 = cos(vec4(0.66, -0.35, -0.21, -0.80)), S2 = sin(vec4(0.66, -0.35, -0.21, -0.80));
    vec4 ax = vec4(a.xx, b.xx), ay = vec4(a.yy, b.yy);
    vec4 bend = sin(vec4(0.071, -0.043, 0.097, 0.118) * p.x + vec4(0.052, 0.103, -0.061, 0.079) * p.y + vec4(0.3, 2.1, 4.4, 1.2));
    vec4 X = ax * C1 - ay * S1, Z = ax * S1 + ay * C1;
    vec4 ph = (X * p.x + Z * p.y) * K1 + vec4(0.56, 0.88, 1.20, 1.53) * spd + vec4(1.7, 4.2, 0.6, 3.1) + 1.6 * (bend + bend.wxyz);
    vec4 u = X * fx.x + Z * fx.y, v = X * fy.x + Z * fy.y, see = max(1.0 - 0.055 * K1 * K1 * (u * u + v * v), 0.0); see *= see;
    vec4 c = cos(ph) * see, g = 1.0 * K1 * H1;
    vec2 s = vec2(dot(g * c, X), dot(g * c, Z));
    vec4 g2 = g * g * (1.0 - see * see);
    vec4 group = 0.9 + 0.6 * c.wzyx;                       // the short waves come in groups on the long ones, so their crests are short too
    p -= 2.5 * vec2(dot(H1 * c, X), dot(H1 * c, Z));
    X = ax * C2 - ay * S2; Z = ax * S2 + ay * C2;
    ph = (X * p.x + Z * p.y) * K2 + vec4(1.93, 2.79, 2.39, 3.19) * spd + vec4(5.5, 0.9, 2.4, 4.8) + 1.6 * bend.zwxy;
    u = X * fx.x + Z * fx.y; v = X * fy.x + Z * fy.y; see = max(1.0 - 0.055 * K2 * K2 * (u * u + v * v), 0.0); see *= see;
    c = cos(ph) * see * group; g = 1.0 * K2 * H2; g2 += g * g * (1.0 - see * see);
    return vec3(s + vec2(dot(g * c, X), dot(g * c, Z)), 0.25 * dot(g2, vec4(1.0)));
}

// Slope of the three ripple layers, see main().
vec2 rippleSlope(vec2 sea, vec2 seeR, float t) {
    const mat2 T1 = mat2(0.91, 0.42, -0.42, 0.91), T2 = mat2(0.33, 0.94, -0.94, 0.33), T3 = mat2(-0.64, 0.77, -0.77, -0.64);
    return noiseSlope(T1 * sea * 0.23 + vec2(0.050, 0.030) * t) * T1 * 0.70
         + noiseSlope(T2 * sea * 0.47 + vec2(0.021, -0.093) * t) * T2 * 0.58 * seeR.x
         + noiseSlope(T3 * sea * 1.10 + vec2(-0.140, 0.080) * t) * T3 * 0.42 * seeR.y;
}

// Slope of the ripples a hand wide that carry the midday glitter, see main().
vec2 glintSlope(vec2 sea, vec3 seeG, float t) {
    const mat2 G1 = mat2(0.79, 0.61, -0.61, 0.79), G2 = mat2(0.17, 0.98, -0.98, 0.17), G3 = mat2(-0.50, 0.87, -0.87, -0.50);
    return noiseSlope(G1 * sea * 2.3 + vec2(0.31, -0.23) * t) * G1 * seeG.x + noiseSlope(G2 * sea * 5.9 + vec2(-0.52, 0.71) * t) * G2 * seeG.y
         + noiseSlope(G3 * sea * 14.0 + vec2(1.10, 0.90) * t) * G3 * seeG.z;
}

// == Whitecaps (Yeuph 2026-12-21: "less foam and it has to be more erratic", the old ones looked "very machine-grid"). ==
// Each whitecap is its own event: random place, size, heading, birth and life, drawn anew every time it ends. It follows no wave train, no mesh
// corner and no common clock, so there is no pattern to find. A slow gust map decides where they may live, with open water between.
const float FOAM_CHANCE = 0.38;                 // share of the places that hold a whitecap inside a gust: the one "how much foam" number
const vec2  FOAM_GUST   = vec2(0.44, 0.70);     // gust map value where whitecaps start / are at full chance

vec3 rnd3(ivec2 c, int k) {   // pcg3d hash (Jarzynski + Olano 2020)
    uvec3 v = uvec3(ivec3(c, k)) * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return vec3(v >> 8u) / 16777216.0;
}

// x = foam cover 0..1, y = the part of it that is breaking right now. p = place on the sea in metres, t = seconds.
vec2 whitecaps(vec2 p, float t) {
    vec2 wind = scene.waterParam3.xy;
    wind = dot(wind, wind) > 1e-6 ? normalize(wind) : vec2(1.0, 0.0);
    p -= wind * 0.12 * t;                                    // foam rides the surface drift
    vec2 fx = dFdx(p), fy = dFdy(p);
    float fw = max(length(fx), length(fy));                  // size of this pixel on the sea
    vec2 res = vec2(0.0);
    float body = -1.0, web = 0.0;
    for (int s = 0; s < 2; ++s) {                            // two sizes of place: 13 m and 5 m; a place holds one whitecap at a time, all of it
        float S = s == 0 ? 13.0 : 5.0;
        float seen = 1.0 - smoothstep(0.15, 0.35, fw / S);
        if (seen <= 0.0) continue;
        vec2 u = p / S; u.x += 0.618 * floor(u.y);           // rows shifted against each other, so places never stand in columns
        ivec2 c = ivec2(floor(u)); u -= vec2(c);
        vec3 a = rnd3(c, s);
        float life = mix(7.0, 18.0, a.x), k = t / life + a.y * 61.0, n = floor(k), age = k - n;
        vec3 r = rnd3(c, int(n) * 4 + 2 + s);                // this one's place and luck
        if (r.z > FOAM_CHANCE) continue;
        vec3 h = rnd3(c, -int(n) * 4 - 2 - s);               // its looks: heading, size, width
        float size = mix(0.055, 0.24, h.y * h.y);            // more small than big
        vec2 d = (u - mix(vec2(1.5 * size), vec2(1.0 - 1.5 * size), r.xy)) * S;
        if (dot(d, d) > 5.0 * size * size * S * S) continue;
        vec2 g = p - d - wind * 2.0 * (t - age * life);      // the gust that raised it: read at its birth, so it never flips while it lives
        float gust = 0.65 * noise(g / 52.0) + 0.35 * noise(g / 19.0 + 7.3);
        if (r.z > FOAM_CHANCE * smoothstep(FOAM_GUST.x, FOAM_GUST.y, gust)) continue;
        float ang = (h.x - 0.5) * 1.5, ca = cos(ang), sa = sin(ang);
        vec2 dir = vec2(ca * wind.x - sa * wind.y, sa * wind.x + ca * wind.y), side = vec2(-dir.y, dir.x);
        float len = S * size * (0.35 + 0.65 * smoothstep(0.0, 0.2, age));                                      // opens along the crest
        vec2 edge = min(u, 1.0 - u); seen *= smoothstep(0.0, 0.06, min(edge.x, edge.y));                       // never cut by the border of its place
        vec2 q = vec2(dot(d, side), dot(d, dir)) / len;  // along the crest, downwind, in its own size
        q += (vec2(noise(q * 1.7 + r.xy * 40.0), noise(q * 1.7 + r.yx * 40.0 + 9.0)) - 0.5) * 1.3 * (1.0 - smoothstep(0.2, 0.6, fw / len));      // torn out of shape
        q.y += (0.5 * h.z - 0.1) * q.x * q.x;            // some are bowed
        vec2 R = vec2(1.0, mix(0.32, 0.65, h.z) * (q.y > 0.0 ? 0.7 : 0.9 + 1.3 * age));                    // crisp in front, a trail behind that grows
        vec2 fp = 0.5 * vec2(abs(dot(side, fx)) + abs(dot(side, fy)), abs(dot(dir, fx)) + abs(dot(dir, fy))) / len;
        float rim = 1.0 - length(q / (R + fp));          // 1 in the middle, 0 at the edge
        if (rim < -0.5) continue;
        if (body < 0.0) {                                // holes and lace, worked out once per pixel, only where there is foam
            vec4 see = 1.0 - smoothstep(vec4(0.25), vec4(0.75), fw * vec4(1.1, 2.7, 6.3, 15.0));
            float n1 = noise(p * 1.1 + 3.7);
            float n2 = noise(mat2(0.80, 0.60, -0.60, 0.80) * p * 2.7 + n1 * 1.6);
            float n3 = 1.0 - abs(2.0 * noise(mat2(0.28, 0.96, -0.96, 0.28) * p * 6.3 + n2 * 1.3) - 1.0);
            float n4 = 1.0 - abs(2.0 * noise(mat2(0.62, -0.78, 0.78, 0.62) * p * 15.0 + n3) - 1.0);
            body = 0.5 + 0.45 * (n1 - 0.5) * see.x + 0.55 * (n2 - 0.5) * see.y + 0.25 * (n3 - 0.5) * see.z;
            web = 0.5 + 0.40 * (n2 - 0.5) * see.y + 0.60 * (n3 - 0.5) * see.z + 0.35 * (n4 - 0.5) * see.w;
        }
        float fill = rim + 1.2 * (mix(body, web, smoothstep(0.05, 0.50, age)) - 0.5) - mix(0.0, 0.90, age);    // age eats holes into it, unevenly
        float m = smoothstep(0.0, 0.7, fill) * smoothstep(0.0, 0.10, age) * (1.0 - age * age) * mix(0.40, 1.0, fract(h.x * 7.31))
                * R.x * R.y / ((R.x + fp.x) * (R.y + fp.y)) * seen;
        res = max(res, vec2(m, m * (1.0 - smoothstep(0.08, 0.30, age))));
    }
    return res;
}

void main() {
    float waterHeight = scene.waterParam0.x;
    vec3 fogColor = scene.waterParam0.yzw;
    float fogDensity = scene.waterParam1.x;
    vec3 normalScale = scene.waterParam1.yzw;
    // How rough the region wants its water: the middle one of its three numbers (one of them is 0 on some regions).
    float rippleScale = max(min(normalScale.x, normalScale.y), min(max(normalScale.x, normalScale.y), normalScale.z));
    float fresnelScale = scene.waterParam2.x;
    float fresnelOffset = scene.waterParam2.y;
    float phaseTime = scene.waterParam2.z * 0.25;  // match water.vert's 75% slowdown
                                                   // so foam/detail scroll stays glued
                                                   // to the (now slower) waves

    vec3 V = normalize(scene.cameraPos.xyz - fragWorldPos);

    // ── One-atmosphere terms (fable 2026-07-05): the water's reflection,
    // body, specular and foam all scale with the SAME atmosphere as the sky
    // and surface passes, so the sea carries the sunset and goes dark with
    // the night instead of staying day-bright (the old constant boosts).
    // Midday-invariant by construction (both terms ≈ 1 at a noon sun).
    // NB uses the SUN (skyParam0), not scene.lightDir (which becomes the moon
    // at night) — moon glitter returns properly in the moon pass.
    float atmSunY     = normalize(scene.skyParam0.xyz).y;
    float wDuskAmb    = dot(wAmbTrans, vec3(0.2126, 0.7152, 0.0722));
    float wBodyLight  = mix(0.03, 1.0, wDuskAmb);   // water-body available light (small night floor)

    // ── Moonlight (yeuph 2026-07-05 "water moonlight shimmering"): the moon is
    // the night's luminary — the same glitter/sheen math as the sun path, driven
    // by skyParam1 and the photo-moon's gold. Gated on: moon up × the sun's
    // atmosphere dead (by day the sun outshines it) × EEP moon brightness
    // (2.0 at FSI midnight). All moon terms vanish by day by construction.
    vec3  wMoonDir = normalize(scene.skyParam1.xyz);
    float wMoonUpW = smoothstep(0.02, 0.18, wMoonDir.y);
    float wNightW  = 1.0 - smoothstep(0.02, 0.15, wDuskAmb);
    float wMoonW   = wMoonUpW * wNightW * clamp(scene.skyParam1.w * 0.5, 0.0, 1.0);
    float wMoonAz  = 0.5;   // assigned in the sheen block (moon-azimuth weight)
    const vec3 MOON_GOLD = vec3(1.0, 0.82, 0.55);
    wBodyLight = max(wBodyLight, 0.001 * wMoonW);   // moonlit sea body: faint, not void

    // ── Near-field clarity (yeuph 2026-07-05): real shallow water is CLEAR —
    // you see the bottom through it. There's no screen-space refraction, so
    // ALPHA is the clarity channel: transparency rises non-linearly (quadratic
    // exponent) as the surface approaches the camera, revealing the seabed
    // beneath (already lit by the same atmosphere); far water stays an opaque sea.
    float viewDist = length(scene.cameraPos.xyz - fragWorldPos);
    float clarity  = exp(-pow(viewDist / 18.0, 2.0));   // ~1 inside ~8 m, ~0 past ~35 m

    // Tilt of the surface = ripples (weighted by the region's normal scale, so a still-water setting stays still) + the wave trains, see waveTilt.
    // Three layers of ripples, turned against each other and drifting apart (one layer alone showed its square grid from above). The two finer
    // ones fade out where a pixel covers a whole ripple, so nothing sparkles far out.
    vec2 sea = fragWorldPos.xz;
    vec2 seeR = 1.0 - smoothstep(vec2(0.3), vec2(0.9), length(fwidth(sea)) * vec2(0.47, 1.10));
    vec2 slope = rippleSlope(sea, seeR, phaseTime);
    float detail = 0.05 * rippleScale;             // finer glint texture (0.02 -> 0.05,
                                                    // pairs with the smaller wave trains)
    vec3 tilt = waveTilt(sea, slope, phaseTime);
    float turn = smoothstep(WAVE_DAY - WAVE_TURN, WAVE_DAY, scene.waterParam2.z);      // the sea after the clock's start-over, see WAVE_DAY
    if (turn > 0.0) {
        vec2 slopeAfter = rippleSlope(sea, seeR, phaseTime - 0.25 * WAVE_DAY);
        tilt = mix(tilt, waveTilt(sea, slopeAfter, phaseTime - 0.25 * WAVE_DAY), turn);
        slope = mix(slope, slopeAfter, turn);
    }
    if (ownShare() > 0.0) {                         // the region brings its own wave picture: that one makes the surface, not our waves
        tilt = mix(tilt, ownWaves(sea), ownShare());
        slope *= 1.0 - ownShare();
    }
    float swell = swellShare();                     // what that picture leaves of our foam and midday glitter: as much as it is rough, nothing on still water
    // Waves too fine to draw still count: seen at a low angle, the faces turned toward the eye fill the view, so the mirror looks up on average.
    float unseenWaves = tilt.z;
    vec2 toEye = V.xz / max(length(V.xz), 1e-4);
    tilt.xy -= toEye * unseenWaves / (max(V.y, 0.0) / max(length(V.xz), 1e-4) + 0.8 * sqrt(unseenWaves) + 1e-4);
    vec3 waveNormal = normalize(vec3(-tilt.x, 1.0, -tilt.y) - vec3(slope.x, 0.0, slope.y) * detail);

    // Water-arc Phase 3: Schlick Fresnel with water IOR (F0 = 0.02). EEP
    // offset acts as a baseline-reflection floor (FSI's 0.48 makes water
    // strongly mirror-like even at near-normal incidence); EEP scale
    // multiplies the Schlick angular term so high-fresnel-scale water gets
    // an extra grazing-angle boost.
    float NdotV = max(dot(waveNormal, V), 0.0);
    float F0 = 0.02;
    float schlick = F0 + (1.0 - F0) * pow(1.0 - NdotV, 5.0);
    float fresnel = clamp(fresnelOffset + fresnelScale * schlick, 0.0, 1.0);

    // Refraction color: fog color attenuated by EEP scale_below (waterParam4.y)
    // — FS convention: scaleBelow modulates how strongly fogDensity bites into
    // the refracted color as ray length increases below the surface.
    float depth = max(waterHeight - fragWorldPos.y, 0.0);
    float scaleBelow = scene.waterParam4.y;
    vec3 refractionColor = fogColor * exp(-fogDensity * depth * max(scaleBelow, 0.05)) * wBodyLight;
    // Water-body color: bias the EEP fog color toward a cleaner turquoise in
    // the near field (thin column over island sand) so shallows read tropical
    // instead of murky; the alpha clarity above lets the bottom show through.
    vec3 shallowCol = fogColor * vec3(0.75, 1.18, 1.08);
    refractionColor = mix(refractionColor, shallowCol * wBodyLight, clarity * 0.6);

    // Sky-coupled reflection — replicate sky.frag's empirical color path
    // exactly so the water mirrors the actual sky colour the eye sees.
    vec3 R = reflect(-V, waveNormal);
    vec3 blueDensity = scene.skyParam4.xyz;
    vec3 blueHorizon = scene.skyParam5.xyz;
    vec3 sunlightColor = scene.skyParam2.xyz;
    vec3 ambientColor = scene.skyParam3.xyz;
    float hazeDensity = scene.skyParam4.w;
    float hazeHorizon = scene.skyParam5.w;

    vec3 sunDir = normalize(scene.lightDir.xyz);
    // Flat-mirror reflection direction: a stable (wave-shimmer-free) azimuth
    // reference for the large-scale sky-anisotropy gradient below.
    vec3 Rflat = reflect(-V, vec3(0.0, 1.0, 0.0));
    float horizonFade = 1.0 - max(R.y, 0.0);
    vec3 eepTint = mix(blueDensity, blueHorizon, horizonFade * 0.3);
    float sunDotR = max(dot(R, sunDir), 0.0);
    float sunHalo = pow(sunDotR, 6.0);
    // One-atmosphere: the mirrored-sky base dims AND warms with the upper
    // atmosphere (wAmbTrans, vec3 — the same 25 km transmittance driving the
    // sky's twilight), the sun halo carries the sun's real transmitted color,
    // and every constant floor scales with the dusk light instead of glowing
    // day-bright all night.
    // Azimuthal sky anisotropy (yeuph 2026-07-05: "brighter around the sun,
    // darker towards the anti-horizon"): the low sky is warm-bright toward the
    // sun and dark opposite, so the mirrored-sky base carries that gradient,
    // keyed to the stable flat-mirror azimuth. Fades out at a high sun (the
    // day sky is near-uniform), preserving midday invariance.
    float aziGrad;
    {
        vec2 rHg = Rflat.xz;
        float rLg = length(rHg);
        vec2 sHg = normalize(scene.skyParam0.xz + vec2(1e-5, 0.0));
        float azW = (rLg > 1e-4) ? clamp(dot(rHg / rLg, sHg) * 0.5 + 0.5, 0.0, 1.0) : 0.5;
        float lowSunW = 1.0 - smoothstep(0.25, 0.55, atmSunY);
        aziGrad = mix(1.0, mix(0.30, 1.45, azW), lowSunW);
    }
    // The mirror shows the clear sky sky.frag draws (worked out in water.vert). A ray that leaves downward would hit the next wave: use the horizon.
    vec3 Rs = normalize(vec3(R.x, max(R.y, 0.01), R.z)); vec3 skySun = normalize(scene.skyParam0.xyz);
    float sx = sqrt(Rs.y), mu = dot(Rs, skySun);
    float ca = dot(Rs.xz, normalize(skySun.xz + vec2(1e-5, 0.0))) / max(length(Rs.xz), 1e-4);
    vec3 lnBlue = skyBlue[0] + sx * (skyBlue[1] + sx * (skyBlue[2] + sx * skyBlue[3])) + ca * (1.0 - sx) * (skyBlue[4] + sx * skyBlue[5] + ca * (skyBlue[6] + sx * skyBlue[7]));
    vec3 lnHaze = skyHaze[0] + sx * (skyHaze[1] + sx * skyHaze[2]) + ca * (1.0 - sx) * skyHaze[3];
    const float G2 = 0.72 * 0.72;   // sky.frag's MIE_G, squared
    float glow = 3.0 / (8.0 * PI) * ((1.0 - G2) * (1.0 + mu * mu)) / ((2.0 + G2) * pow(max(1.0 + G2 - 2.0 * 0.72 * mu, 1e-4), 1.5));
    vec3 reflectionColor = (exp(lnBlue) * (1.0 + mu * mu) + exp(lnHaze) * glow) * sunlightColor;
    reflectionColor /= 1.0 + 0.35 * pow(max(mu, 0.0), 16.0) * dot(reflectionColor, vec3(0.2126, 0.7152, 0.0722));
    reflectionColor += ambientColor * 0.02 * clamp(-skySun.y * 5.0, 0.0, 1.0);

    // Moonlit night sea: the mirror base gets the moon's broad golden sheen
    // (the halo analog of the sun's), a faint moon-azimuth sky band (brightest
    // under the moon, fading opposite), and a starlit-ambient floor — so the
    // night ocean reads dark blue-grey under a bright moon instead of the
    // void-black bar yeuph flagged (the star field cutting off at the horizon
    // against an unlit sea).
    {
        float moonDotR = max(dot(R, wMoonDir), 0.0);
        vec2 rHg2 = Rflat.xz;
        float rLg2 = max(length(rHg2), 1e-4);
        vec2 mHg = normalize(wMoonDir.xz + vec2(1e-5, 0.0));
        wMoonAz = clamp(dot(rHg2 / rLg2, mHg) * 0.5 + 0.5, 0.0, 1.0);
        reflectionColor += MOON_GOLD * pow(moonDotR, 6.0) * 0.00025 * wMoonW;
        reflectionColor += MOON_GOLD * mix(0.00001, 0.00005, wMoonAz * wMoonAz) * wMoonW;
        reflectionColor += ambientColor * 0.001 * wMoonW;
    }

    // Sun specular — sharper exponent + warm orange tint matching the
    // sky-arc Phase 4 sun (1.6, 1.0, 0.35), 2x intensity bump so the
    // highlight reads from any angle.
    vec3 H = normalize(V + sunDir);
    float NdotH = max(dot(waveNormal, H), 0.0);
    // shader-gap 2026-07-04: broaden the sun specular. pow(...,512) was a
    // near-invisible pinpoint; a broader lobe (exp 64) reads as a glinting
    // sun-glitter on the wave slopes. Fresnel-gated so it strengthens at the
    // grazing angles where sun-glitter actually lives.
    // Two-lobe sun glitter (yeuph 2026-07-05: beam should be ~sun-width with a
    // bright center falling off smoothly at the sides). The path's width on real
    // water comes from the slope spread of the surface (Cox-Munk glitter): a
    // WIDE rough lobe gives the beam body, a TIGHT lobe gives the blazing core.
    // The wide lobe is a low-sun effect: toward midday it painted beige patches over the sea, so it fades out as the sun climbs (yeuph
    // 2026-12-21). Same gate as lowSunW above: below 14 degrees of sun height nothing changes.
    float dayW = smoothstep(0.25, 0.55, atmSunY);
    vec4 lobeW = 1.0 + unseenWaves * vec4(18.0, 140.0, 40.0, 140.0);     // sun wide + tight, moon wide + tight
    float specBeam  = pow(NdotH, 18.0 / lobeW.x) / lobeW.x * (1.0 - dayW);
    float specCore  = pow(NdotH, 140.0 / lobeW.y) / lobeW.y;
    if (dayW > 0.0) {
        // By day the glitter comes from ripples a hand wide, not from whole waves (those flashed as cream sheets metres across). Ripples smaller
        // than a pixel can't be drawn: they widen and dim the lobe instead, by the slope spread they would have had, so nothing pops far out.
        vec3 seeG = 1.0 - smoothstep(vec3(0.3), vec3(0.9), length(fwidth(sea)) * vec3(2.3, 5.9, 14.0));
        float amp = 0.075 * rippleScale * dayW * swell;
        vec2 g = glintSlope(sea, seeG, phaseTime);
        if (turn > 0.0) g = mix(g, glintSlope(sea, seeG, phaseTime - 0.25 * WAVE_DAY), turn);
        float unseen = 0.148 * amp * amp * dot(1.0 - seeG * seeG, vec3(1.0));    // slope spread of the ripples too small to draw (0.148 = noiseSlope's own)
        float tight = mix(140.0, 500.0, dayW), wide = 1.0 + tight * (unseen + unseenWaves);      // and each sparkle is smaller and crisper than the low sun's path
        specCore = pow(max(dot(normalize(waveNormal - vec3(g.x, 0.0, g.y) * amp), H), 0.0), tight / wide) / wide;
    }
    vec3 specularTint = mix(vec3(1.6, 1.0, 0.35), vec3(1.05, 1.0, 0.92), dayW);   // orange low sun, white midday sun
    vec3 specular = scene.lightColor.xyz * specularTint
                  * (0.30 * specBeam + 0.85 * specCore)
                  * (0.6 + 1.4 * fresnel) * wSunTransRel;

    // Moon glitter — the same two-lobe Cox-Munk path as the sun's, in the
    // photo-moon's gold. Peak ≈ 1.0 HDR so only the tightest core glints kiss
    // the bloom threshold (sparkle, not wash). NOT added here: it joins after
    // the horizon deepening below — glitter is SURFACE specular, not water
    // body, and must survive all the way to the horizon line.
    // Night calibration: against a near-black sea the day-width beam (pow 18)
    // reads as a floodlight — the moon's glitter column is NARROW (pow 40 body
    // + pow 140 core) and dimmer overall, so it reads as a shimmering path,
    // not a lit sea (first-cut flooded the whole surface cream).
    vec3 Hm = normalize(V + wMoonDir);
    float NdotHm = max(dot(waveNormal, Hm), 0.0);
    // (yeuph live 2026-07-05: "turn that effect down by like a magnitude" —
    // whole moon-water pass scaled ~÷8, structure kept: path > sheen > band.)
    vec3 moonSpec = MOON_GOLD * (0.18 * pow(NdotHm, 40.0 / lobeW.z) / lobeW.z + 0.85 * pow(NdotHm, 140.0 / lobeW.w) / lobeW.w)
                  * (0.6 + 1.4 * fresnel) * 0.025 * wMoonW;

    // Blend refraction and reflection using Fresnel, then add specular.
    vec3 waterColor = mix(refractionColor, reflectionColor, fresnel) + specular;

    // Occasional cusp flashes (yeuph 2026-07-05): where a whitecap is breaking
    // right now, a tight sun-facing sparkle flares — the
    // sharp "real wave" glints that catch the sun. Accent, not carpet: gated
    // high, and only where the cusp's normal actually mirrors the sun.
    // Round 3 (yeuph: STILL zero): the pow-220 alignment only fired inside the
    // beam column, where flashes drown in the beam itself. Real cusp sparkle has
    // huge angular tolerance (chaotic facet normals on a breaking crest), so:
    // rough alignment only (pow 24), plus a BASE term so every cusp is a visible
    // bright fleck anywhere on the water, and the gate down another notch.
    // Round 5 (yeuph: flashes only read near the sun): the base term was
    // sun-transmittance-colored — dim dark-red at sunset, invisible against the
    // cool anti-solar water. Real cusps catch SKYLIGHT too: base flash is now
    // scene-lit like foam (bright against any water), the facet term stays
    // sun-warm and blazes toward the beam.
    // (Round-6 noise subdivision REVERTED — yeuph: patterned the ocean.)
    vec2 foam = whitecaps(fragWorldPos.xz, scene.waterParam2.z);
    if (turn > 0.0) foam = mix(foam, whitecaps(fragWorldPos.xz, scene.waterParam2.z - WAVE_DAY), turn);
    foam *= swell;
    float cusp = foam.y;   // the flash sits on whitecaps that are breaking right now
    float cuspFacet = pow(NdotH, 24.0);
    float cuspFacetM = pow(NdotHm, 24.0);   // cusps catch the MOON too
    vec3 cuspLight = clamp(sunlightColor * wSunTransRel * 0.8
                         + ambientColor * wAmbTrans * 2.2
                         + MOON_GOLD * 0.0005 * wMoonW, 0.0, 1.2);
    waterColor += (cuspLight * 0.55
                 + scene.lightColor.xyz * specularTint * wSunTransRel * 2.5 * cuspFacet
                 + MOON_GOLD * 0.0015 * cuspFacetM * wMoonW) * cusp;

    // Inverse gradient (yeuph 2026-07-04): the ocean darkens toward the horizon
    // — far water reads as deep water, not sky reflection — so it does the OPPOSITE
    // of the sky (which hazes lighter at the horizon), and the contrast between the
    // dark far water and the pale sky band gives the crisp horizon line. Darken by
    // horizontal distance from the camera.
    // yeuph 2026-07-04: base the deep-water darkening on VIEW ANGLE to the horizon,
    // NOT world distance. Distance saturated ~250 m out and then stayed flat the rest
    // of the way, so the gradient ended BEFORE the horizon. The view ray to the water
    // grazes toward the horizon (rayY -> 0), so this ramps the darkening all the way
    // TO the horizon line and is darkest right at it — the gradient ends on the line.
    vec3 toFrag = fragWorldPos - scene.cameraPos.xyz;
    float rayY = toFrag.y / max(length(toFrag), 0.001);   // <0 looking down at water; ->0 at horizon
    float deepen = smoothstep(-0.25, -0.002, rayY);
    vec3 deepColor = fogColor * 0.12 * wBodyLight;
    waterColor = mix(waterColor, deepColor, deepen * 0.85);
    // Moon glitter rides OVER the deep-water gradient (surface specular — the
    // real glitter path runs unbroken to the horizon), and keeps its glints
    // from being diluted by the near-field clarity alpha.
    waterColor += moonSpec;
    // Broad moon-glow on the sea around/below the moon (yeuph: "a little bit of
    // spark to the ocean around and close to the moon"). Post-deepen for the
    // same reason as the specular — the moon path lives AT the horizon, exactly
    // where the deep-water gradient crushes pre-mix terms.
    waterColor += MOON_GOLD * pow(max(dot(R, wMoonDir), 0.0), 6.0) * 0.010 * wMoonW;
    // Night-sea minimum (yeuph 2026-07-05: anti-moon ocean was VOID — "we can't
    // have that"). A floor on the FINAL surface color, applied after the deep-
    // water gradient (which was crushing every pre-mix floor by 85% exactly
    // where the void was): faint cool-grey everywhere, warming gently toward
    // the moon with a LINEAR azimuth falloff (yeuph: "not quite quadratic" —
    // the quadratic died to black too fast off-axis).
    vec3 nightFloor = (ambientColor * 0.4
                     + MOON_GOLD * mix(0.001, 0.008, wMoonAz)) * wMoonW;
    waterColor = max(waterColor, nightFloor);

    // Alpha: transparent at glancing angles, mostly opaque looking down —
    // then near-camera clarity overrides toward mostly-clear (see the bottom).
    float alpha = mix(0.6, 0.95, fresnel);
    // Mostly clear near the eye, but the surface stays present. The region's fog density decides how clear: 0.26 at Social Island's 1.07, thicker water
    // lets less through (light lost along about 4 m of water, 2 % per metre and unit of density).
    float nearAlpha = 1.0 - 0.74 * exp(-0.0808 * (clamp(fogDensity, 0.0, 100.0) - 1.07));
    alpha = mix(alpha, clamp(nearAlpha, 0.15, 0.95), clarity);
    // Cusp flashes must not be diluted by near-field transparency (yeuph: "seen
    // far but not close" — the clarity alpha was quartering them near-camera).
    alpha = max(alpha, cusp * 0.9);
    alpha = max(alpha, clamp(dot(moonSpec, vec3(0.5)), 0.0, 0.85));

    // Whitecaps, see whitecaps() above. LIT BY THE SCENE like the clouds: transmitted sun + dusk-tracking ambient, so they read near-white
    // at noon and dusty pink at sunset, never paper-white. Foam turns the water opaque where it lies.
    float crest = foam.x * 0.85;
    vec3 foamCol = clamp(sunlightColor * wSunTransRel * 0.55
                       + ambientColor * wAmbTrans * 2.0
                       + MOON_GOLD * 0.0003 * wMoonW, 0.0, 1.0) * 0.92;
    waterColor = mix(waterColor, foamCol, crest);
    alpha = mix(alpha, 1.0, crest);

    outColor = vec4(waterColor, alpha);
}
