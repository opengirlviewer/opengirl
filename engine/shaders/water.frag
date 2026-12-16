#version 450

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
layout(location = 3) in vec3 fragWorldNormal;   // Gerstner-analytic normal (Phase 2)
layout(location = 4) in float fragFoamFactor;   // crest signal (consumed by Phase 4 foam)

layout(location = 0) out vec4 outColor;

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

// ══ One-atmosphere water lighting (fable 2026-07-05; mirror of lighting.frag —
// see there for rationale). Constants/EEP mappings MUST match sky.frag. ══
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
    float waterHeight = scene.waterParam0.x;
    vec3 fogColor = scene.waterParam0.yzw;
    float fogDensity = scene.waterParam1.x;
    vec3 normalScale = scene.waterParam1.yzw;       // (Phase 2 unused, kept for fine detail)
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
    vec3 wSunTransRel = exp(-max(atmSunTau(ATM_CAM_ALT, atmSunY) - atmSunTau(ATM_CAM_ALT, 1.0), vec3(0.0)));
    vec3 wAmbTrans    = exp(-atmSunTau(25.0, atmSunY));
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

    // Water-arc Phase 2: consume Gerstner-analytic normal from vertex shader.
    // Optionally perturb with a small high-frequency noise lobe so the
    // mirror-flat regions still show capillary detail at close range. The
    // noise contribution is weighted by EEP normal_scale.y so an EEP that
    // requests a "still" water (normalScale ~ 0) gets pure Gerstner; FSI's
    // Sparkling Depths gets a subtle stipple over the 16 m mesh cell.
    vec2 uvN = fragWorldPos.xz * 0.3 + vec2(phaseTime * 0.05, phaseTime * 0.03);
    float eps = 0.05;
    float n0 = noise(uvN);
    float dn_dx = (noise(uvN + vec2(eps, 0.0)) - n0) / eps;
    float dn_dz = (noise(uvN + vec2(0.0, eps)) - n0) / eps;
    float detail = 0.05 * normalScale.y;            // finer glint texture (0.02 -> 0.05,
                                                    // pairs with the smaller wave trains)
    vec3 waveNormal = normalize(fragWorldNormal
                                + vec3(-dn_dx * detail, 0.0, -dn_dz * detail));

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
    vec3 reflectionColor = eepTint * vec3(1.4, 1.85, 3.4) * wAmbTrans * aziGrad;  // slightly deeper sea (was 1.5,2.0,3.8)
    reflectionColor += sunlightColor * sunHalo * 1.1 * wSunTransRel;  // yeuph 2026-07-05: stronger sun halo on the water (0.6 -> 1.1)
    float hazeFactor = exp(-max(R.y, 0.0) * 3.0 / max(hazeDensity, 0.01));
    vec3 hazeColor = blueHorizon * sunlightColor * hazeHorizon * wDuskAmb;
    reflectionColor = mix(reflectionColor, hazeColor, hazeFactor * 0.04);
    reflectionColor += ambientColor * 0.1 * wDuskAmb;
    // Below-horizon clamp: rays reflected to dip downward shouldn't fetch the
    // sky's below-horizon dark fade — use blueDensity floor instead so water
    // far from camera still has water tone, not black. Dusk-scaled.
    reflectionColor = max(reflectionColor, blueDensity * 0.15 * wDuskAmb * aziGrad);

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
    float specBeam  = pow(NdotH, 18.0);
    float specCore  = pow(NdotH, 140.0);
    vec3 specularTint = vec3(1.6, 1.0, 0.35);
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
    vec3 moonSpec = MOON_GOLD * (0.18 * pow(NdotHm, 40.0) + 0.85 * pow(NdotHm, 140.0))
                  * (0.6 + 1.4 * fresnel) * 0.025 * wMoonW;

    // Blend refraction and reflection using Fresnel, then add specular.
    vec3 waterColor = mix(refractionColor, reflectionColor, fresnel) + specular;

    // Occasional cusp flashes (yeuph 2026-07-05): where wave trains coincide
    // (the crest-coincidence signal), a tight sun-facing sparkle flares — the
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
    float cusp = smoothstep(0.24, 0.42, fragFoamFactor);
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
    alpha = mix(alpha, 0.26, clarity);   // mostly-clear near field, but the surface stays present
    // Cusp flashes must not be diluted by near-field transparency (yeuph: "seen
    // far but not close" — the clarity alpha was quartering them near-camera).
    alpha = max(alpha, cusp * 0.9);
    alpha = max(alpha, clamp(dot(moonSpec, vec3(0.5)), 0.0, 0.85));

    // shader-gap 2026-07-04: crest foam. fragFoamFactor is the vertex shader's
    // 0..1 crest signal (was dead). Paint whitecaps where it peaks, broken up
    // with noise so it reads as foam rather than a solid cap, so the surface
    // looks like moving water instead of a flat mirror. Foam turns the water
    // opaque where it appears.
    // yeuph 2026-07-04: whitecaps were too large/dominating -> shrink them. Raise
    // the threshold (foam only on the sharpest crests = smaller patches) and cut
    // the peak whiteness, so foam reads as fine highlights not big white caps.
    // yeuph 2026-07-05 round 2: whitecaps as sharp, SPARSE decoration — high
    // crest threshold + a hard-edged high-frequency noise mask (the old smooth
    // low-freq noise smeared the caps into blobs), and the foam is LIT BY THE
    // SCENE like the clouds: transmitted sun + dusk-tracking ambient, so caps
    // read near-white at noon and dusty pink at sunset, never paper-white.
    float crest = smoothstep(0.42, 0.60, fragFoamFactor);  // recalibrated to the reachable signal range
    float foamNoise = noise(fragWorldPos.xz * 6.0 + vec2(phaseTime * 0.35));
    crest *= smoothstep(0.55, 0.78, foamNoise) * 0.85;
    vec3 foamCol = clamp(sunlightColor * wSunTransRel * 0.55
                       + ambientColor * wAmbTrans * 2.0
                       + MOON_GOLD * 0.0003 * wMoonW, 0.0, 1.0) * 0.92;
    waterColor = mix(waterColor, foamCol, crest);
    alpha = mix(alpha, 1.0, crest);

    outColor = vec4(waterColor, alpha);
}
