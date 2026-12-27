// The clear sky: Rayleigh + haze scattering, moved out of sky.frag unchanged so the water can mirror the same sky (water.vert).
// The including shader may set SKY_STEPS (samples per ray) before the #include; sky.frag uses the default 32.
#ifndef SKY_STEPS
#define SKY_STEPS 32
#endif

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

// One ray through the air: sunlight scattered toward the eye by air (sumR) and by haze (sumM), and light that bounced once before (ambR), before the
// scattering colours and the angle to the sun are applied. Shared: sky.frag draws the sky with it, water.vert builds the water's mirror from it.
void skyMarch(vec3 rayDir, vec3 sunDir, vec3 rBeta, float mBetaExt, float densGain,
              out vec3 sumR, out vec3 sumM, out vec3 ambR)
{
    sumR = vec3(0.0);
    sumM = vec3(0.0);
    ambR = vec3(0.0);
    const float CAM_ALT_KM = 0.03;
    vec3 rayOrigin = vec3(0.0, PLANET_RADIUS + CAM_ALT_KM, 0.0);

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
    if (atmoHit.y < 0.0) return;
    float tMin = max(atmoHit.x, 0.0);
    float tMax = atmoHit.y;

    // ---- View march: quadratic sample distribution (dense near the camera),
    //      midpoint transmittance via half-segment extinction accumulation ----
    const int N = SKY_STEPS;
    vec3 tauView = vec3(0.0);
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
}

vec3 atmosphere(vec3 rayDir, vec3 sunDir,
                vec3 blueDensity, float hazeDensity,
                vec3 blueHorizon, vec3 sunlightColor,
                float densityMult, float distMult)
{
    // blueHorizon / distMult are accepted but deliberately unused: blueHorizon
    // fed the old additive horizon band (a manufactured ring), and distMult
    // scaled extinction independently of scattering (energy-inconsistent).
    // ---- EEP -> physical mapping ----
    vec3  rBeta     = RAYLEIGH_BETA_NEW * (0.5 + blueDensity * 2.0);
    float mBetaScat = MIE_BETA_KM * (0.05 + 0.45 * hazeDensity);  // haze 0.7 -> 0.0078/km (clear coastal)
    float mBetaExt  = mBetaScat * 1.11;                           // Mie absorbs a little
    // SL-default densityMultiplier (0.00018) = EXACTLY Earth-standard air. The
    // old clamp(dm*400, 0.3, 2) ran the sky at 0.3x air — too thin to redden a
    // sunset, which is why the hack stack had to paint one.
    float densGain  = clamp(densityMult * (1.0 / 0.00018), 0.0, 2.0);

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

    vec3 sumR, sumM, ambR;
    skyMarch(rayDir, sunDir, rBeta, mBetaExt, densGain, sumR, sumM, ambR);

    vec3 L = sumR * rBeta * phaseR + sumM * (mBetaScat * phaseM)
           + ambR * rBeta * (rBeta / rMaxC) * (K_MS / (4.0 * PI));

    return L * sunlightColor * SUN_E;
}

// ---- Cloud noise (FBM) ----
