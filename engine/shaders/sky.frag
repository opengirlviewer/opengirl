#version 450

// Procedural sky fragment shader with Rayleigh/Mie atmospheric scattering,
// sun/moon disc rendering, and procedural star field.
//
// Reads EEP sky parameters from the scene UBO (skyParam0..skyParam8).

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;

    // EEP Sky parameters
    vec4 skyParam0;  // sunDir.xyz, sunScale
    vec4 skyParam1;  // moonDir.xyz, moonBrightness
    vec4 skyParam2;  // sunlightColor.rgb, gamma
    vec4 skyParam3;  // ambientColor.rgb, maxY
    vec4 skyParam4;  // blueDensity.rgb, hazeDensity
    vec4 skyParam5;  // blueHorizon.rgb, hazeHorizon
    vec4 skyParam6;  // cloudColor.rgb, cloudShadow
    vec4 skyParam7;  // glow.x, moonScale, glow.z, densityMultiplier
    vec4 skyParam8;  // distanceMultiplier, starBrightness, cloudScale, cloudTime
    vec4 skyParam9;  // cloudDensity, shadowAmbient, customSunReady, customMoonReady
} scene;

layout(location = 0) in vec3 inWorldDir;
layout(location = 0) out vec4 outColor;

// M46 parcel EEP: camera-facing celestial textures. Index 0 is the bundled
// moon/custom moon; index 1 is the custom sun. Missing assets retain fallbacks.
layout(set = 0, binding = 12) uniform sampler2D celestialTex[2];

// M46 NEGCTL: the default pipeline specializes this to false, allowing the
// driver to remove all parcel-celestial work.  SkySystem owns a second,
// default-on feature variant specialized to true only for a custom asset/scale.
layout(constant_id = 0) const bool PARCEL_CELESTIAL = false;

// ---- Constants ----
const float PI = 3.14159265359;

// Rayleigh scattering coefficients at sea level (wavelength-dependent)
const vec3 RAYLEIGH_BETA = vec3(5.5e-6, 13.0e-6, 22.4e-6);

// Mie scattering coefficient (wavelength-independent)
const float MIE_BETA = 21.0e-6;

// Per-KILOMETER working copies of the scattering coefficients. The per-metre
// betas above are ~1000x too weak against the km-length ray segments used in the
// march (segLen / optDepth / PLANET_RADIUS are all km), which is why the
// physically-based atmosphere() was historically bypassed. These are the
// unit-consistent form (shader-gap 2026-07-04 — our own fix, textbook physics).
const vec3  RAYLEIGH_BETA_KM = vec3(5.5e-3, 13.0e-3, 22.4e-3);
const float MIE_BETA_KM      = 21.0e-3;

// Scale heights (km)
const float RAYLEIGH_SCALE_HEIGHT = 8.0;
const float MIE_SCALE_HEIGHT = 1.2;

// Atmosphere parameters
const float PLANET_RADIUS = 6371.0;    // km
const float ATMO_RADIUS = 6471.0;      // km (100km atmosphere)

// ---- Utility functions ----

// Hash function for procedural star field
float hash(vec3 p) {
    p = fract(p * vec3(443.897, 441.423, 437.195));
    p += dot(p, p.yzx + 19.19);
    return fract((p.x + p.y) * p.z);
}

// Smooth noise for star twinkle
float starNoise(vec3 p) {
    vec3 i = floor(p);
    vec3 f = fract(p);
    f = f * f * (3.0 - 2.0 * f);

    float a = hash(i);
    float b = hash(i + vec3(1, 0, 0));
    float c = hash(i + vec3(0, 1, 0));
    float d = hash(i + vec3(1, 1, 0));
    float e = hash(i + vec3(0, 0, 1));
    float f1 = hash(i + vec3(1, 0, 1));
    float g = hash(i + vec3(0, 1, 1));
    float h = hash(i + vec3(1, 1, 1));

    return mix(mix(mix(a, b, f.x), mix(c, d, f.x), f.y),
               mix(mix(e, f1, f.x), mix(g, h, f.x), f.y), f.z);
}

// Ray-sphere intersection (returns distances t0, t1 or -1 if no hit)
vec2 raySphereIntersect(vec3 rayOrigin, vec3 rayDir, float radius) {
    float a = dot(rayDir, rayDir);
    float b = 2.0 * dot(rayDir, rayOrigin);
    float c = dot(rayOrigin, rayOrigin) - radius * radius;
    float disc = b * b - 4.0 * a * c;
    if (disc < 0.0) return vec2(-1.0);
    disc = sqrt(disc);
    return vec2(-b - disc, -b + disc) / (2.0 * a);
}

// ---- Atmospheric scattering ----
// CLEAN-BASIS REWRITE (fable 2026-07-05, "no manufactured horizon line").
// The horizon, its color, and its sun-relationship EMERGE from physics+geometry:
//   1. NO virtual ground anywhere in the view path: the sky is sky in every
//      direction, and only REAL drawn geometry (water, terrain) makes a horizon.
//   2. Exact per-sample planet-shadow test -> Earth shadow / twilight darkening.
//   3. Analytic Chapman-function light transmittance -> sunset reddening and the
//      warm-toward-sun horizon (the old 4-sample light march numerically erased
//      these, which is why a hack stack had to paint them back).
//   4. Ozone absorption -> blue twilight zenith.
//   5. Sane haze mapping (Mie ~0.004-0.04/km; the old (1+8*haze) gave 0.14/km =
//      7km-visibility fog, whose white horizon WAS the "white ring").
//   6. Second-order ambient (still-sunlit upper atmosphere) -> twilight stays
//      blue instead of collapsing olive; dies inside the Earth shadow at night.
//   7. Below eye level the march continues through sea-level-clamped air, so
//      the sky fades smoothly into the horizon's own aerial-perspective haze —
//      the band past the finite water plane's edge blends instead of banding.
// Deleted: pathHorizon band-add, bandAzi, anti-solar cut, SKY_GAIN=9, sun-prox
// Reinhard (and in main(): skyTint, duskDim, aziDim, HORIZON_DIM, night x0.95).
// Single level calibration SUN_E; composite ACES is the sole tonemap.
// Validated against the CPU reference rig tools/sky_ref/ (panoramas + scans +
// 159k-ray nancheck across the EEP haze/density range).

// Textbook sea-level Rayleigh spectrum (Bruneton/Hillaire). Steeper B/G than the
// old (5.5,13,22.4) set: deeper daytime blue, redder low-sun transmittance.
const vec3  RAYLEIGH_BETA_NEW = vec3(5.802e-3, 13.558e-3, 33.1e-3);  // per km
const vec3  OZONE_BETA_KM     = vec3(0.650e-3, 1.881e-3, 0.085e-3);  // per km at profile peak
const float SUN_E = 6.0;   // single level calibration (rig-tuned vs approved midday zenith)
const float MIE_G = 0.72;  // Mie phase asymmetry

// Ozone tent profile: 0 below 10 km, peak 1 at 25 km, 0 above 40 km.
float ozoneDensity(float h) {
    return clamp(1.0 - abs(h - 25.0) / 15.0, 0.0, 1.0);
}
// Vertical ozone column (km of peak-density-equivalent) above altitude h.
float ozoneColumnAbove(float h) {
    if (h <= 10.0) return 15.0;
    if (h <= 25.0) { float d = h - 10.0; return 15.0 - d * d / 30.0; }
    if (h <= 40.0) { float d = 40.0 - h; return d * d / 30.0; }
    return 0.0;
}

// Slant air column (km of sea-level-equivalent air) from radius r / altitude h
// toward a direction with cos(angle-to-local-up)=cosChi, exponential atmosphere
// of scale height H. Schüler's Chapman approximation (GPU Pro 3), restructured
// so every exp() argument is <= 0 (no overflow at grazing incidence). Caller
// must reject planet-occluded rays first.
float slantAirColumn(float r, float h, float cosChi, float H) {
    float X = r / H;
    float c = sqrt(X * 1.5707963);
    if (cosChi >= 0.0) {
        return H * exp(-h / H) * c / ((c - 1.0) * cosChi + 1.0);
    } else {
        float sinChi = sqrt(max(1.0 - cosChi * cosChi, 0.0));
        float h0 = r * sinChi - PLANET_RADIUS;   // grazing altitude (>=0 when not occluded)
        float x0 = (r * sinChi) / H;
        float c0 = sqrt(x0 * 1.5707963);
        float upward = H * exp(-h / H) * c / ((c - 1.0) * (-cosChi) + 1.0);
        return 2.0 * c0 * H * exp(-max(h0, 0.0) / H) - upward;
    }
}

// Per-channel optical depth from a point to the sun (Rayleigh+Mie+ozone).
// Returns 1e9 (fully occluded) when the sun ray hits the planet — this exact
// shadow test is what creates the Earth shadow / twilight wedge for free.
vec3 sunOpticalDepth(vec3 pos, vec3 sunDir, vec3 rBeta, float mBetaExt, float densGain) {
    float r = length(pos);
    vec3 up = pos / r;
    float cosChi = dot(up, sunDir);
    float sinChi2 = max(1.0 - cosChi * cosChi, 0.0);
    if (cosChi < 0.0 && r * r * sinChi2 < PLANET_RADIUS * PLANET_RADIUS)
        return vec3(1e9);
    float h = max(r - PLANET_RADIUS, 0.0);
    float airR = slantAirColumn(r, h, cosChi, RAYLEIGH_SCALE_HEIGHT) * densGain;
    float airM = slantAirColumn(r, h, cosChi, MIE_SCALE_HEIGHT)      * densGain;
    // Ozone is STRATOSPHERIC — not scaled by the EEP ground-air densGain. Its
    // slant enhancement reuses the Rayleigh slant/vertical ratio (same shape to
    // first order).
    float chRatio = airR / max(RAYLEIGH_SCALE_HEIGHT * exp(-h / RAYLEIGH_SCALE_HEIGHT) * densGain, 1e-6);
    float airO = ozoneColumnAbove(h) * chRatio;
    return rBeta * airR + vec3(mBetaExt) * airM + OZONE_BETA_KM * airO;
}

// Relative sun transmittance at altitude hKm (vs the same-altitude noon sun —
// EEP colors are noon-referred, so this is 1.0 at midday by construction).
// Used to light the CLOUDS with the sun that actually reaches them: amber/pink
// at sunset, extinguished in the Earth shadow. Same mapping as atmosphere().
vec3 sunTransRelAt(float hKm, vec3 sunDir, vec3 blueDensity, float hazeDensity, float densityMult) {
    vec3  rBeta     = RAYLEIGH_BETA_NEW * (0.5 + blueDensity * 2.0);
    float mBetaExt  = MIE_BETA_KM * (0.05 + 0.45 * hazeDensity) * 1.11;
    float densGain  = clamp(densityMult * (1.0 / 0.00018), 0.0, 2.0);
    vec3 pos  = vec3(0.0, PLANET_RADIUS + hKm, 0.0);
    vec3 tau  = sunOpticalDepth(pos, sunDir, rBeta, mBetaExt, densGain);
    vec3 tauN = sunOpticalDepth(pos, vec3(0.0, 1.0, 0.0), rBeta, mBetaExt, densGain);
    return exp(-max(tau - tauN, vec3(0.0)));
}

// Absolute upper-atmosphere skylight factor (luminance of the 25 km sun
// transmittance): ~1 by day, fades through civil twilight, 0 in Earth shadow.
float duskAmbFactor(vec3 sunDir, vec3 blueDensity, float hazeDensity, float densityMult) {
    vec3  rBeta     = RAYLEIGH_BETA_NEW * (0.5 + blueDensity * 2.0);
    float mBetaExt  = MIE_BETA_KM * (0.05 + 0.45 * hazeDensity) * 1.11;
    float densGain  = clamp(densityMult * (1.0 / 0.00018), 0.0, 2.0);
    vec3 tau = sunOpticalDepth(vec3(0.0, PLANET_RADIUS + 25.0, 0.0), sunDir, rBeta, mBetaExt, densGain);
    vec3 t25 = exp(-tau);
    return dot(t25, vec3(0.2126, 0.7152, 0.0722));
}

vec3 atmosphere(vec3 rayDir, vec3 sunDir,
                vec3 blueDensity, float hazeDensity,
                vec3 blueHorizon, vec3 sunlightColor,
                float densityMult, float distMult)
{
    // blueHorizon / distMult are accepted but deliberately unused: blueHorizon
    // fed the old additive horizon band (a manufactured ring), and distMult
    // scaled extinction independently of scattering (energy-inconsistent).
    const float CAM_ALT_KM = 0.03;
    vec3 rayOrigin = vec3(0.0, PLANET_RADIUS + CAM_ALT_KM, 0.0);

    // ---- EEP -> physical mapping ----
    vec3  rBeta     = RAYLEIGH_BETA_NEW * (0.5 + blueDensity * 2.0);
    float mBetaScat = MIE_BETA_KM * (0.05 + 0.45 * hazeDensity);  // haze 0.7 -> 0.0078/km (clear coastal)
    float mBetaExt  = mBetaScat * 1.11;                           // Mie absorbs a little
    // SL-default densityMultiplier (0.00018) = EXACTLY Earth-standard air. The
    // old clamp(dm*400, 0.3, 2) ran the sky at 0.3x air — too thin to redden a
    // sunset, which is why the hack stack had to paint one.
    float densGain  = clamp(densityMult * (1.0 / 0.00018), 0.0, 2.0);

    // ---- NO virtual ground in the view path (yeuph 2026-07-05, definitive) ----
    // The sky sphere is SKY in every direction. This shader must never decide
    // "below this line is ground/ocean" — the only horizon is real drawn
    // geometry (water plane, terrain) occluding this depth-tested pass. Rays
    // below eye level keep marching through air at sea-level density (the
    // march clamps altitude >= 0), so the sky saturates smoothly into the same
    // aerial-perspective haze as the horizon: no line, no dark half. The
    // planet exists ONLY inside sunOpticalDepth (sun occlusion), which makes
    // the below-eye haze warm on the sun side and Earth-shadow dark anti-solar
    // at twilight — sun-relative structure, physically.
    vec2 atmoHit = raySphereIntersect(rayOrigin, rayDir, ATMO_RADIUS);
    if (atmoHit.y < 0.0) return vec3(0.0);
    float tMin = max(atmoHit.x, 0.0);
    float tMax = atmoHit.y;

    // ---- Phase functions ----
    float mu = dot(rayDir, sunDir);
    float mu2 = mu * mu;
    float phaseR = 3.0 / (16.0 * PI) * (1.0 + mu2);
    float g2 = MIE_G * MIE_G;
    float phaseM = 3.0 / (8.0 * PI) * ((1.0 - g2) * (1.0 + mu2)) /
                   ((2.0 + g2) * pow(max(1.0 + g2 - 2.0 * MIE_G * mu, 1e-4), 1.5));

    // ---- Cheap multiple-scattering ambient (2nd-order twilight term): the
    // still-sunlit upper atmosphere as a Rayleigh-hued ambient source,
    // evaluated PER SAMPLE (25 km above each march point, not the camera):
    // looking anti-solar you look into air whose upper sky has already gone
    // dark, so the night shadow rises in the east naturally (yeuph 2026-07-05).
    // Zero inside the Earth shadow. K_MS rig-tuned 1.0 -> 0.6 for the darker
    // dusk anti-horizon yeuph asked for (olive-regression checked). ----
    const float K_MS = 0.6;
    float rMaxC = max(rBeta.r, max(rBeta.g, rBeta.b));

    // ---- View march: quadratic sample distribution (dense near the camera),
    //      midpoint transmittance via half-segment extinction accumulation ----
    const int N = 32;
    vec3 tauView = vec3(0.0);
    vec3 sumR = vec3(0.0);
    vec3 sumM = vec3(0.0);
    vec3 ambR = vec3(0.0);
    float span = tMax - tMin;
    for (int i = 0; i < N; i++) {
        float u0 = float(i) / float(N);
        float u1 = float(i + 1) / float(N);
        float um = 0.5 * (u0 + u1);
        float t  = tMin + span * um * um;
        float dt = span * (u1 * u1 - u0 * u0);
        vec3 pos = rayOrigin + rayDir * t;
        float h  = max(length(pos) - PLANET_RADIUS, 0.0);
        float hr = exp(-h / RAYLEIGH_SCALE_HEIGHT) * densGain;
        float hm = exp(-h / MIE_SCALE_HEIGHT)      * densGain;
        float ho = ozoneDensity(h);                // stratospheric: no densGain
        vec3 sigmaExt = rBeta * hr + vec3(mBetaExt) * hm + OZONE_BETA_KM * ho;
        vec3 tauMid = tauView + sigmaExt * (0.5 * dt);
        tauView += sigmaExt * dt;
        vec3 transView = exp(-tauMid);
        vec3 tauSun = sunOpticalDepth(pos, sunDir, rBeta, mBetaExt, densGain);
        vec3 trans = transView * exp(-tauSun);
        sumR += trans * (hr * dt);
        sumM += trans * (hm * dt);
        // Per-sample skylight: transmittance 25 km above THIS point's ground.
        vec3 upperPos = normalize(pos) * (PLANET_RADIUS + 25.0);
        vec3 ambT = exp(-sunOpticalDepth(upperPos, sunDir, rBeta, mBetaExt, densGain));
        ambR += transView * ambT * (hr * dt);      // ambient reaches sun-shadowed samples too
    }
    vec3 L = sumR * rBeta * phaseR + sumM * (mBetaScat * phaseM)
           + ambR * rBeta * (rBeta / rMaxC) * (K_MS / (4.0 * PI));

    return L * sunlightColor * SUN_E;
}

// ---- Cloud noise (FBM) ----

// 2D gradient noise (Perlin-style) — no grid artifacts
// Uses quintic Hermite interpolation (C2 continuous) and gradient dot products
vec2 gradHash(vec2 p) {
    // Hash to pseudo-random gradient direction
    p = vec2(dot(p, vec2(127.1, 311.7)), dot(p, vec2(269.5, 183.3)));
    return -1.0 + 2.0 * fract(sin(p) * 43758.5453123);
}

float noise2D(vec2 p) {
    vec2 i = floor(p);
    vec2 f = fract(p);

    // Quintic Hermite: 6t^5 - 15t^4 + 10t^3 (C2 continuous, no seam lines)
    vec2 u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);

    // Gradient dot products at four corners
    float a = dot(gradHash(i + vec2(0.0, 0.0)), f - vec2(0.0, 0.0));
    float b = dot(gradHash(i + vec2(1.0, 0.0)), f - vec2(1.0, 0.0));
    float c = dot(gradHash(i + vec2(0.0, 1.0)), f - vec2(0.0, 1.0));
    float d = dot(gradHash(i + vec2(1.0, 1.0)), f - vec2(1.0, 1.0));

    return mix(mix(a, b, u.x), mix(c, d, u.x), u.y) * 0.5 + 0.5;
}

// Fractal Brownian Motion — 7 octaves for detailed cloud shapes
float cloudFBM(vec2 p) {
    float f = 0.0;
    float amp = 0.5;
    for (int i = 0; i < 7; i++) {
        f += amp * noise2D(p);
        p = p * 2.03 + vec2(1.7, 2.3);
        amp *= 0.5;
    }
    return f;
}

// ---- Eroded-cumulus clouds (yeuph 2026-07-04, clean-room / public FBM-erosion) ----
// Live-tune knobs (yeuph tunes by eye):
const float CLOUD_ERODE    = 0.55;   // edge erosion depth (0=round puffs, higher=billowy rims)
const float CLOUD_BRIGHT   = 1.35;   // master sunlit-top brightness
const float CLOUD_SHADOW_K = 1.40;   // self-shadow (Beer) strength -> darker cloud cores
const float CLOUD_AMB_FLR  = 0.34;   // ambient floor so shadowed bases stay readable

// Eroded cumulus density field. A low-freq body FBM gives the cloud mass; a
// high-freq detail FBM is subtracted ONLY in a band around the coverage edge, so
// cores stay solid while rims get bitten into billowy cauliflower lobes. Returns
// density 0..1; writes the raw body FBM to outBody (reused as a cheap pseudo-height).
float cloudDensityAt(vec2 uv, float lo, float hi, out float outBody) {
    // yeuph 2026-07-04: multi-scale body — a large low-freq mass blended with
    // medium puffs gives a natural MIX of big and small clouds (variety/
    // complexity), then high-freq detail erodes the edges. A slow low-freq
    // field also biases some regions denser so cloud SIZE varies across the sky.
    float big   = cloudFBM(uv * 3.5);
    float med   = cloudFBM(uv * 10.0);
    float sizeV = cloudFBM(uv * 1.3 + vec2(7.1, 2.9));        // where clouds clump bigger
    outBody     = clamp(mix(med, big, 0.35 + 0.35 * sizeV) * 1.08, 0.0, 1.0);
    float body   = smoothstep(lo, hi, outBody);
    float detail = cloudFBM(uv * 26.0 + vec2(11.3, 4.7));
    float edgeW  = smoothstep(0.0, 0.55, body) * (1.0 - smoothstep(0.55, 1.0, body));
    return clamp(body - (1.0 - detail) * edgeW * CLOUD_ERODE, 0.0, 1.0);
}

// Interleaved gradient noise for dithering (eliminates banding)
float interleavedGradientNoise(vec2 coord) {
    return fract(52.9829189 * fract(0.06711056 * coord.x + 0.00583715 * coord.y));
}

void main() {
    vec3 rayDir = normalize(inWorldDir);

    // Extract EEP parameters
    vec3 sunDir = normalize(scene.skyParam0.xyz);
    float sunScale = scene.skyParam0.w;
    vec3 moonDir = normalize(scene.skyParam1.xyz);
    float moonBrightness = scene.skyParam1.w;
    vec3 sunlightColor = scene.skyParam2.xyz;
    float gamma = scene.skyParam2.w;
    vec3 ambientColor = scene.skyParam3.xyz;
    float maxY = scene.skyParam3.w;
    vec3 blueDensity = scene.skyParam4.xyz;
    float hazeDensity = scene.skyParam4.w;
    vec3 blueHorizon = scene.skyParam5.xyz;
    float hazeHorizon = scene.skyParam5.w;
    vec3 cloudColor = scene.skyParam6.xyz;
    float cloudShadow = scene.skyParam6.w;
    // bug-fsi-cloudy-sky 2026-05-17: per-sim cloud coverage density (0..1).
    // 0 ≈ clear sky, 0.5 = default fixed-coverage, 1 = heavy overcast.
    float cloudDensity = scene.skyParam9.x;
    float moonScale = PARCEL_CELESTIAL
        ? max(scene.skyParam7.y, 0.01) : 1.0;
    vec3 glow = scene.skyParam7.xyz;
    float densityMultiplier = scene.skyParam7.w;
    float distanceMultiplier = scene.skyParam8.x;
    float starBrightness = scene.skyParam8.y;
    float cloudScale = max(scene.skyParam8.z, 0.1);
    float cloudTime = scene.skyParam8.w;

    // Night factor: 1.0 when sun fully below horizon, 0.0 when above
    float nightFactor = clamp(-sunDir.y * 5.0, 0.0, 1.0);

    // ---- Atmospheric scattering (our own unit-corrected, EEP-driven integral) ----
    // shader-gap 2026-07-04: the physically-based Rayleigh/Mie atmosphere() above
    // is now unit-consistent (per-km betas) and EEP-driven, so we USE it instead
    // of the old flat empirical mix(). The growing path length toward the horizon
    // gives the exponential gradient + crisp horizon line for free; blueHorizon
    // adds the saturated horizon band. Tuned so the composite ACES tonemap renders
    // it as a saturated blue, not a washed cyan-white.
    vec3 atmoColor = atmosphere(rayDir, sunDir,
                                blueDensity, hazeDensity,
                                blueHorizon, sunlightColor,
                                densityMultiplier, distanceMultiplier);

    // ---- Hack stack DELETED (fable 2026-07-05, "no manufactured horizon") ----
    // skyTint + near-sun aureole dim, duskDim, aziDim, HORIZON_DIM all removed:
    // each was painting an effect (twilight dimming, anti-solar darkening,
    // horizon de-whitening, sunset warmth) that the rewritten atmosphere() now
    // produces physically — via exact Earth-shadow tests, Chapman light
    // transmittance, ozone, and sane haze. See atmosphere() header.

    // Near-sun aureole rolloff — DISPLAY-domain, hue-preserving (yeuph
    // 2026-07-05: disc "smeared in a bright blob"). The air around a low sun
    // is physically brighter than the disc's colored core, so ACES flattens
    // the whole neighborhood white. A luminance-based (hue-exact) Reinhard,
    // gated to within ~15 deg of the sun, rolls the aureole back into the
    // colored range so the disc (added after, uncompressed) punches through.
    float aurLum = dot(atmoColor, vec3(0.2126, 0.7152, 0.0722));
    float aurK = 0.35 * pow(max(dot(rayDir, sunDir), 0.0), 16.0);
    atmoColor *= 1.0 / (1.0 + aurK * aurLum);

    // Additive warm sun aureole -- TIGHT. yeuph 2026-07-04: pow(sunDot, 8) spread a
    // bright warm lobe ~45 deg across the sky (visible cos^8 out to ~47 deg) x
    // sunlightColor(~3) -> washed the whole frame white ("the volume is overwhelming,
    // needs to be ~1/50th as big, tight like the horizon"). pow(,350) shrinks it to a
    // ~4 deg glow hugging the disc (~1/50th the area). Proper wide god-rays / halo
    // come later as their own controllable layer on top.
    float sunDot  = max(dot(rayDir, sunDir), 0.0);
    float sunHalo = pow(sunDot, 350.0);
    if (!(PARCEL_CELESTIAL && scene.skyParam9.z > 0.5))
        atmoColor += sunlightColor * vec3(1.4, 1.0, 0.6) * sunHalo * 0.5 * (1.0 - nightFactor);

    // Night: faint ambient floor only (starlight/airglow). The old x(1-0.95nf)
    // suppression is gone — the physics darkens twilight by itself (Earth-shadow
    // occlusion + transmittance), and double-dimming broke the dusk progression.
    atmoColor += ambientColor * 0.02 * nightFactor;

    // ---- Below horizon ----
    // yeuph 2026-07-04 "no manufactured horizon line": REMOVED the pre-baked
    // belowFade (`if (rayDir.y<0.05) atmoColor *= 1-smoothstep(0.05,-0.3,rayDir.y)`).
    // That smoothstep-to-black ASSERTED a horizon as a hardcoded band, which showed
    // as a spurious black sliver at the bottom of frame (opposite the sun) and broke
    // the environment. The horizon must EMERGE: terrain/water occlude the lower sky
    // (this pass is depth-tested), and the physics atmosphere() dims below-horizon
    // rays via planet-occluded light samples. ITER-1: removed in isolation to see the
    // natural below-horizon sky before retuning SKY_GAIN / the horizon band.

    // ---- Sun disc (only above horizon) ----
    // 2026-05-25 yeuph: "make sun more obvious" — disc radius 0.0045 → 0.012
    // (~0.7° angular, closer to real sun apparent size), brightness 8 → 15,
    // and bumped sun glow halo multiplier 0.3 → 1.2 for stronger atmospheric
    // glow around the disc.
    vec3 sunDisc = vec3(0.0);
    if (sunDir.y > -0.05) {
        float sunAngle = acos(clamp(dot(rayDir, sunDir), -1.0, 1.0));

        // ---- Sun disc rewrite (yeuph 2026-07-04) ----
        // A VISIBLE disc COLOURED BY ELEVATION (pale-gold high -> amber -> deep
        // orange at the horizon) that GROWS near the horizon, with a bright core +
        // soft corona that BLOOMS. The old "fixed tint * 15" pushed the disc so far
        // over 1.0 that ACES clamped all channels to flat WHITE, destroying the
        // colour and washing the sky (yeuph: "just a bright white thing"). Now the
        // core sits in ~2-5 HDR so ACES keeps the hue and the bloom pass (threshold
        // 1.0) supplies the glow. Clean-room: our own ramp; EEP sunlight_color is
        // the multiplicative hue base (normalised so its magnitude can't whiten it).
        float sunElev = clamp(sunDir.y, 0.0, 1.0);            // 0 horizon .. 1 zenith

        // Elevation colour ramp -- AMBER-DOMINANT (yeuph 2026-07-04: sunrise/sunset suns
        // must read as a warm orange BALL, not pale white). Deep red-orange at/near the
        // horizon, amber through the low-mid sky, pale gold reserved for the HIGH midday sun.
        vec3 highCol = vec3(1.0, 0.93, 0.82);   // pale gold (high midday only)
        vec3 midCol  = vec3(1.0, 0.52, 0.18);   // amber-orange (low-mid sun)
        vec3 lowCol  = vec3(1.0, 0.28, 0.08);   // deep red-orange (horizon)
        vec3 ramp = mix(lowCol,
                        mix(midCol, highCol, smoothstep(0.50, 0.85, sunElev)),
                        smoothstep(0.04, 0.30, sunElev));
        // EEP sun HUE (normalised so a large EEP magnitude can't blow the disc white).
        vec3 eepHue = sunlightColor
                    / max(max(max(sunlightColor.r, sunlightColor.g), sunlightColor.b), 1e-3);
        vec3 sunWarm = eepHue * ramp;           // EEP hue x elevation ramp (magnitude ~1)

        // Size: grow the disc through the low-mid sky (atmospheric/artistic magnification)
        // so the sunrise/sunset ball is a distinct disc, not a dot. Base bumped 0.024->0.028.
        float horizonT  = 1.0 - smoothstep(0.0, 0.60, sunElev);   // 1 at horizon .. 0 near noon
        float sunRadius = 0.028 * sunScale * mix(1.0, 1.8, horizonT);

        // Visibility: bright core (soft inner edge) + limb darkening + soft corona.
        // yeuph 2026-07-04: the old disc read as "a washed-out dot in a giant white
        // patch" — keep the corona TIGHT so the disc reads as a crisp sun, not a haze.
        // Core HDR level: dimmer at the horizon so the LOW sun lands in the coloured
        // (amber/orange) range instead of clipping to white; bright high (white is fine
        // for the midday sun). yeuph 2026-07-04: horizon suns read as white blobs, not amber.
        // Low-sun core punched 2.2 -> 3.2 (yeuph 2026-07-05: "the sun itself
        // needs to be more pronounced") — reads over the compressed aureole.
        float SUN_CORE_BRIGHT = mix(3.2, 3.8, smoothstep(0.55, 0.9, sunElev));
        const float SUN_CORONA      = 0.4;      // outer-glow intensity (was 0.8)
        const float SUN_CORONA_EXT  = 2.5;      // corona reach in disc-radii (was 4.0)
        float core   = smoothstep(sunRadius, sunRadius * 0.55, sunAngle);
        float limb   = 1.0 - 0.35 * pow(clamp(sunAngle / sunRadius, 0.0, 1.0), 2.0);
        float corona = exp(-pow(sunAngle / (sunRadius * SUN_CORONA_EXT), 1.5));
        vec3  discCore   = sunWarm * core * limb * SUN_CORE_BRIGHT;
        vec3  discCorona = sunWarm * corona * SUN_CORONA * (1.0 - nightFactor);
        sunDisc = discCore + discCorona;

        // Parcel EEP custom sun: a camera-facing textured quad clipped to the
        // same circular disc and scaled by sun_scale. Descriptor readiness is
        // set only after the requested asset resolves through TextureManager.
        if (PARCEL_CELESTIAL && scene.skyParam9.z > 0.5) {
            // A ready authored resource replaces the procedural fallback.
            // Transparent texels expose sky, not an opaque procedural sun.
            sunDisc = vec3(0.0);
            vec4 sClip = scene.proj * (scene.view * vec4(sunDir, 0.0));
            vec4 pClip = scene.proj * (scene.view * vec4(rayDir, 0.0));
            if (sClip.w > 1e-4 && pClip.w > 1e-4) {
                float focal = -scene.proj[1][1];
                float aspect = focal / scene.proj[0][0];
                vec2 sNdc = sClip.xy / sClip.w;
                vec2 pNdc = pClip.xy / pClip.w;
                vec2 offset = pNdc - sNdc;
                offset.x *= aspect;
                vec2 sunUVLocal = offset / (focal * sunRadius);
                float sunR01 = length(sunUVLocal);
                if (sunR01 <= 1.0) {
                    vec2 sunUV = vec2(sunUVLocal.x * 0.5 + 0.5,
                                      0.5 - sunUVLocal.y * 0.5);
                    vec4 texel = texture(celestialTex[1], clamp(sunUV, 0.0, 1.0));
                    float texEdge = 1.0 - smoothstep(0.985, 1.0, sunR01);
                    float texAlpha = texel.a * texEdge;
                    vec3 texturedSun = texel.rgb * max(1.0, SUN_CORE_BRIGHT * 0.8);
                    sunDisc = texturedSun * texAlpha;
                }
            }
        }

        // Atmospheric glow halo (EEP glow.x falloff / -glow.z intensity), warm-tinted.
        // Tightened x4 + dimmed (0.6 -> 0.4) so the halo hugs the disc instead of
        // fanning ~34 deg across the sky (yeuph 2026-07-04 washout fix).
        float glowFalloff = max(glow.x, 0.1) * 4.0;
        float glowIntensity = -glow.z;
        float sunGlow = exp(-sunAngle * glowFalloff) * max(glowIntensity, 0.0);
        if (!(PARCEL_CELESTIAL && scene.skyParam9.z > 0.5))
            atmoColor += sunWarm * sunGlow * 0.4 * (1.0 - nightFactor);
    }

    // ---- Moon disc: BIG, yellow, crisp, textured (yeuph 2026-07-05 v2) ----
    // v1 failed review: the pow(mu,220) halo spanned ~12 deg and swallowed the
    // disc ("halo absolutely dominant"), edges were soft, hash-noise surface
    // read as junk, tint was gray. Now: harvest-yellow disc with a CRISP edge,
    // FBM maria + crater dimples on a STABLE moon-local frame (features stay
    // put as the camera moves), core ~1.1 HDR so bloom adds only a small
    // natural glow, and the additive halo is a whisper.
    vec3 moonDisc = vec3(0.0);
    if (moonDir.y > -0.1) {
        float moonAngle = acos(clamp(dot(rayDir, moonDir), -1.0, 1.0));
        float moonRadius = 0.084 * moonScale;

        // Cheap angular pre-gate: only the moon's neighborhood pays for the
        // screen-space projection below (1.6 leaves slack for the perspective
        // stretch so the round disc is never clipped early).
        if (moonAngle < moonRadius * 1.6) {
            // ---- Screen-space CIRCLE (perspective-ellipse fix, yeuph 2026-07-05:
            // "make sure the moon is always directly facing the camera — no ovals").
            // The disc was an angular cone; a cone off screen-center projects to
            // an ELLIPSE (major/minor = sec(theta): ~6% at 20deg, ~16% at 30deg
            // at our 60deg-vFOV — Opus-verified). Define the mask in screen space
            // instead so it is a perfect circle everywhere. view+proj are already
            // in the UBO (the same matrices that built invViewProj): no inverse,
            // no new uniform. A direction (w=0) projects to its vanishing point;
            // clip.w = -z_view > 0 == in front of the camera.
            vec4 mClip = scene.proj * (scene.view * vec4(moonDir, 0.0));  // moon center
            vec4 pClip = scene.proj * (scene.view * vec4(rayDir,  0.0));  // this pixel
            bool moonInFront = (mClip.w > 1e-4 && pClip.w > 1e-4);

            // Focal + aspect straight from the projection matrix
            // (proj[0][0]=f/aspect, proj[1][1]=-f in our Vulkan Y-flip perspective;
            // revisit f if a non-perspective proj ever feeds the sky pass).
            float f      = -scene.proj[1][1];      // 1/tan(vfov/2)  (>0)
            float aspect =  f / scene.proj[0][0];  // width/height   (>0)

            vec2 mNdc = mClip.xy / mClip.w;
            vec2 pNdc = pClip.xy / pClip.w;

            // Isotropic (round-in-pixels) offset, rim at radius 1.0. f*moonRadius
            // is the NDC-y radius the angular moonRadius subtends at screen-center,
            // so the on-screen size at center is IDENTICAL to before — and now
            // constant everywhere on screen.
            vec2  e = pNdc - mNdc;  e.x *= aspect;
            vec2  q = e / (f * moonRadius);
            float r01 = length(q);

            // World-up-derived, non-spinning texture frame: project world-up's
            // tangent (mUp) to screen for the disc's "up", perpendicular for
            // "right" — photo stays circular and world-stable (no roll spin);
            // handedness matches the old (mRight, mUp) decomposition.
            vec3 mRef   = (abs(moonDir.y) < 0.95) ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
            vec3 mRight = normalize(cross(mRef, moonDir));
            vec3 mUp    = cross(moonDir, mRight);
            vec4 uClip  = scene.proj * (scene.view * vec4(moonDir + 0.01 * mUp, 0.0));
            vec2 sUp    = uClip.xy / uClip.w - mNdc;  sUp.x *= aspect;
            sUp = (length(sUp) > 1e-6) ? normalize(sUp) : vec2(0.0, 1.0);
            vec2 sRt = vec2(sUp.y, -sUp.x);           // orthonormal screen "right"

            vec2 mUV = vec2(dot(q, sRt), dot(q, sUp)); // -1..1, world-up oriented

          if (moonInFront) {
            float edge = 1.0 - smoothstep(0.985, 1.0, r01);      // CRISP rim
            // Maria: large dark basalt blotches; craters: sparse mid-freq dimples.
            float maria  = cloudFBM(mUV * 2.4 + vec2(7.3, 2.1));
            float crater = noise2D(mUV * 8.5 + vec2(3.7, 5.2));
            float surface = 1.0
                          - 0.45 * smoothstep(0.52, 0.72, maria)
                          - 0.18 * smoothstep(0.66, 0.80, crater);
            // Gentle limb darkening keeps it spherical, not a flat sticker.
            float limb = 1.0 - 0.30 * pow(clamp(r01, 0.0, 1.0), 2.5);

            vec3 moonWarm = vec3(1.0, 0.88, 0.60);               // harvest yellow
            // Procedural moon (fallback when the photo texture is absent).
            // Core kept UNDER the bloom threshold (x1.3 exposure < 1.0) — bloom's
            // wide blur otherwise repaints the disc uniform white.
            vec3 procMoon = moonWarm * surface * limb * (moonBrightness * 1.8);

            // The REAL moon photo (yeuph 2026-07-05): sampled in the stable
            // moon-local frame; its alpha is the crisp pre-masked rim. The texture
            // is INVERSE-BAKED through the post chain (invACES + un-grade, display-
            // space gamut knee, /1.30 exposure) so texel*1.0 raw HDR displays the
            // photo's colors exactly and never crosses the bloom threshold. The
            // contract: moonBrightness(2.0 at FSI midnight) * 0.5 == 1.0 — change
            // one side only with the other.
            vec2 mTexUV = vec2(mUV.x * 0.5 + 0.5, 0.5 - mUV.y * 0.5);
            vec4 mt = texture(celestialTex[0], clamp(mTexUV, 0.0, 1.0));
            vec3 photoMoon = mt.rgb * (moonBrightness * 0.5);

            moonDisc = (PARCEL_CELESTIAL && scene.skyParam9.w > 0.5)
                ? photoMoon * (mt.a * edge)
                : mix(procMoon * edge, photoMoon, mt.a * edge);
          }
        }
        // Whisper halo only — bloom supplies the rest of the glow.
        float moonHalo = pow(max(dot(rayDir, moonDir), 0.0), 1500.0);
        if (!(PARCEL_CELESTIAL && scene.skyParam9.w > 0.5))
            atmoColor += vec3(0.85, 0.75, 0.50) * moonHalo * 0.10 * nightFactor;
    }

    // ---- Procedural stars ----
    vec3 stars = vec3(0.0);
    if (starBrightness > 0.001 && rayDir.y > -0.05) {
        // Use direction as seed for star pattern (high frequency grid)
        vec3 starDir = rayDir * 500.0;
        float starField = hash(floor(starDir));
        // Only show occasional bright points
        float starThreshold = 0.997;
        if (starField > starThreshold) {
            float brightness = (starField - starThreshold) / (1.0 - starThreshold);
            brightness = brightness * brightness;
            // Slight color variation (warm/cool stars)
            vec3 starColor = vec3(
                0.8 + 0.2 * hash(floor(starDir) + vec3(1.0)),
                0.8 + 0.2 * hash(floor(starDir) + vec3(2.0)),
                0.85 + 0.15 * hash(floor(starDir) + vec3(3.0))
            );
            // Stars visible more when looking up, fade near horizon
            float altitudeFade = clamp(rayDir.y * 4.0, 0.0, 1.0);
            // Stars brighter at night
            float nightBoost = 1.0 + nightFactor * 2.0;
            stars = starColor * brightness * starBrightness * altitudeFade * nightBoost;
        }
    }

    // ---- Procedural cloud layer ----
    vec3 clouds = vec3(0.0);
    float cloudAlpha = 0.0;
    // bug-fsi-cloudy-sky: also gate on cloudDensity > epsilon — sunny sims
    // (cloud_pos_density1.b ≈ 0) bypass cloud rendering entirely.
    if (rayDir.y > 0.02 && cloudShadow < 0.99 && cloudDensity > 0.05) {
        // Project view direction onto flat cloud plane
        // Finite cloud slab with a BOUNDED ray param so UV doesn't diverge at the horizon
        // (yeuph 2026-07-04, sky-review Phase 2: the old rayDir.xz/rayDir.y = cot(elevation)
        // blew up as rayDir.y->0, so a tiny camera pitch swept ~39x more cloud near the horizon
        // -> "clouds jump miles / double their distance". Clamping the ray param caps the
        // near-horizon reach so d(cloudUV)/d(pitch) stays bounded = smooth uniform drift.)
        const float CLOUD_H    = 1.0;   // slab height (relative UV units)
        const float CLOUD_TCAP = 6.0;   // max ray param -> caps near-horizon reach
        // Smooth denominator (fable 2026-07-05): the old max() hard clamp FROZE
        // cloudT below elevation 1/TCAP, which vertically streaked the noise
        // into a "rain" band at the horizon (yeuph). This form is C1-continuous
        // everywhere with the same bounded reach (cloudT <= TCAP at the horizon).
        float cloudT = CLOUD_H / (max(rayDir.y, 0.0) + CLOUD_H / CLOUD_TCAP);
        vec2 cloudUV = rayDir.xz * cloudT;
        cloudUV *= cloudScale * 0.3;

        // Wind scrolling — gentle drift over time.
        // yeuph 2026-07-05: clouds drifted too fast — halved (0.008,0.003 -> 0.004,0.0015).
        cloudUV += vec2(0.004, 0.0015) * cloudTime;

        // Domain warping — distort UV with low-freq noise for organic shapes
        // (warp evolution halved with the drift so total motion reads at half speed)
        vec2 warpUV = cloudUV * 1.5;
        float warpX = noise2D(warpUV + vec2(0.0, cloudTime * 0.001));
        float warpY = noise2D(warpUV + vec2(5.2, cloudTime * 0.001));
        cloudUV += vec2(warpX, warpY) * 0.15;

        // --- EEP coverage window (data-driven): denser sim -> lower entry
        // threshold -> more sky filled. Anchored to the prior tuned puff density.
        // EEP coverage window (data-driven): denser sim -> lower entry threshold.
        // (yeuph 2026-07-04: reverted the doubled-coverage experiment — the v2
        // multi-scale clouds at this density read better.)
        float covLo = 0.62 + (0.27 - cloudDensity) * 0.30;
        float covHi = covLo + 0.06;

        // --- Primary eroded density at this fragment's cloud point. baseN (raw
        // body FBM) comes back for free and doubles as a pseudo-height (denser
        // base = taller cumulus catching more top light = a cheap 3D depth cue).
        float baseN;
        float density     = cloudDensityAt(cloudUV, covLo, covHi, baseN);
        float cloudHeight = smoothstep(covLo, covLo + 0.35, baseN);

        float horizFade = smoothstep(0.02, 0.2, rayDir.y);

        if (density > 0.001) {
            // ---- Fake-volumetric SELF-SHADOW (cheap Beer-Powder) ----
            // March 3 steps TOWARD the light in the plane-UV; the (1-|y|) term
            // lengthens the shadow as the sun lowers (raking dawn/dusk light).
            vec3  lightDir = (nightFactor > 0.5) ? moonDir : sunDir;
            vec2  sunUV    = normalize(lightDir.xz + vec2(1e-4)) *
                             (0.10 + 0.20 * (1.0 - abs(lightDir.y)));
            float shadowSum = 0.0;
            vec2  sp = cloudUV;
            float bodyTmp;
            for (int s = 1; s <= 3; s++) {
                sp += sunUV * 0.30;
                shadowSum += cloudDensityAt(sp, covLo, covHi, bodyTmp);
            }
            // Beer transmittance toward the light (EEP cloudShadow strengthens it).
            // 0 = deep occluded core, 1 = unoccluded lit top/edge.
            float selfShadow = exp(-(CLOUD_SHADOW_K + cloudShadow * 1.8) * shadowSum);

            // ---- Coverage / alpha (EEP-scaled) + horizon fade ----
            float coverage = density * clamp(cloudDensity * 2.0 + 0.4, 0.0, 1.0) * 0.5;
            coverage *= horizFade;
            cloudAlpha = coverage;

            // ---- Beer-Powder BODY term: thick cores get body, thin rims a powder pop ----
            float coreDensity = density;
            float edgeMask = smoothstep(0.15, 0.65, coverage) *
                             (1.0 - smoothstep(0.55, 0.95, coverage));
            float beer   = exp(-3.2 * coreDensity);
            float powder = 1.0 - exp(-6.4 * coreDensity);
            float beerPowder = mix(beer, beer * powder * 2.0, edgeMask);
            beerPowder = clamp(beerPowder + 0.35, 0.0, 1.0);   // floor so cores never vanish

            // ---- Warm/cool directional lighting (self-shadow driven) ----
            float litFrac = clamp(selfShadow, 0.0, 1.0);
            litFrac = litFrac * litFrac * (3.0 - 2.0 * litFrac);
            litFrac = mix(litFrac * 0.85, litFrac, cloudHeight);

            // Silver lining: a Henyey-Greenstein forward lobe toward the sun,
            // gated to thin rim regions so only edges flare (public phase fn).
            float cosSun = dot(rayDir, sunDir);
            const float gHG = 0.76;
            float hg = (1.0 - gHG * gHG) /
                       pow(max(1.0 + gHG * gHG - 2.0 * gHG * cosSun, 1e-4), 1.5);
            hg *= 0.10;
            float silver = hg * edgeMask * litFrac;

            float sunElev  = clamp(sunDir.y  * 0.5 + 0.5, 0.0, 1.0);
            float moonElev = clamp(moonDir.y * 0.5 + 0.5, 0.0, 1.0);

            // EEP cloud_color is the ALBEDO (MODULATOR) on BOTH terms — the sim's
            // hue is law (white stays white, gray stays gray); we only redistribute
            // lit-vs-shadow ENERGY and warm/cool the WHITE light.
            vec3 cloudLitColor;
            if (nightFactor > 0.5) {
                float moonLit      = clamp(dot(rayDir, moonDir) * 0.5 + 0.5, 0.0, 1.0);
                float nLit         = mix(0.35, 1.0, litFrac) * moonElev;
                vec3  nightAmbient = ambientColor  * vec3(0.75, 0.85, 1.15);
                vec3  nightMoon    = sunlightColor * vec3(0.80, 0.85, 1.10);
                vec3  bodyC = cloudColor * (nightAmbient * CLOUD_AMB_FLR + nightMoon * nLit * moonLit);
                cloudLitColor = bodyC * 0.16 * beerPowder;
            } else {
                // One-atmosphere cloud lighting (fable 2026-07-05): clouds catch
                // the TRANSMITTED sun (relative extinction at ~1.5 km cloud
                // altitude) instead of midday-white sunlightColor — sunset
                // clouds go amber/pink as the light reddens — and the ambient
                // side follows the darkening sky (25 km factor, small floor).
                // Midday-invariant by construction.
                vec3  cSunT = sunTransRelAt(1.5, sunDir, blueDensity, hazeDensity, densityMultiplier);
                float cAmbF = mix(0.08, 1.0, duskAmbFactor(sunDir, blueDensity, hazeDensity, densityMultiplier));
                vec3 warmSun = sunlightColor * mix(vec3(0.95, 0.97, 1.0),
                                                   vec3(1.06, 1.0, 0.90), sunElev) * cSunT;
                vec3 coolAmb = ambientColor  * vec3(0.90, 0.97, 1.12) * cAmbF;
                vec3 lit  = cloudColor * warmSun * (litFrac * CLOUD_BRIGHT * sunElev + 0.15);
                vec3 amb  = cloudColor * coolAmb * CLOUD_AMB_FLR;
                vec3 bodyC = (lit + amb) * beerPowder;
                vec3 rim  = warmSun * silver * 1.05;
                cloudLitColor = bodyC + rim;
            }

            // HDR clamp: bright rims allowed, but keeps ACES from clipping to
            // flat white (tops ~0.80-0.85 LDR, cores ~0.25-0.30, rims ~0.86-0.89).
            cloudLitColor = clamp(cloudLitColor, vec3(0.0), vec3(2.4));
            clouds = cloudLitColor * coverage;
        }
    }

    // ---- Compose final color ----
    // Clouds occlude stars behind them
    stars *= (1.0 - cloudAlpha * 0.8);
    vec3 color = atmoColor + sunDisc + moonDisc + stars + clouds;

    // shader-gap 2026-07-04: soft per-channel Reinhard knee instead of a hard clip
    // — the physical integral can exceed maxY near the horizon/sun, and a hard cap
    // posterizes those to a flat plateau; the knee rolls highlights off smoothly.
    // Phase-1 tonemap collapse (2026-07-04): REMOVED the full-frame maxY knee so the sky
    // writes LINEAR HDR and composite.frag ACES is the SOLE tonemap. This knee + the
    // atmosphere Reinhard + ACES (3 saturating curves) crushed the bright horizon to a white
    // ring. (Was: color = color / (1.0 + color / max(maxY, 0.5)); ) SKY_GAIN retune = Phase 3.

    // Gamma correction
    if (gamma > 0.01 && gamma != 1.0) {
        color = pow(max(color, vec3(0.0)), vec3(1.0 / gamma));
    }

    // Dithering: eliminates banding in dark gradients (1/255 amplitude)
    float dither = interleavedGradientNoise(gl_FragCoord.xy) / 255.0;
    color += vec3(dither);

    outColor = vec4(color, 1.0);
}
