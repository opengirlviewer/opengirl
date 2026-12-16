#version 450
#extension GL_GOOGLE_include_directive : require

#include "legacy_specular.glsl"
#include "pbr_emissive.glsl"

const float PI = 3.14159265359;

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;

    // P7a: EEP Sky parameters (cite: INT-ENV-001)
    vec4 skyParam0;  // sunDir.xyz, sunScale
    vec4 skyParam1;  // moonDir.xyz, moonBrightness
    vec4 skyParam2;  // sunlightColor.rgb, gamma
    vec4 skyParam3;  // ambientColor.rgb, maxY
    vec4 skyParam4;  // blueDensity.rgb, hazeDensity
    vec4 skyParam5;  // blueHorizon.rgb, hazeHorizon
    vec4 skyParam6;  // cloudColor.rgb, cloudShadow
    vec4 skyParam7;  // glow.xyz, densityMultiplier
    vec4 skyParam8;  // distanceMultiplier, starBrightness, cloudScale, cloudTime
    vec4 skyParam9;  // cloudDensity, shadowAmbient, customSunReady, customMoonReady

    // P7d: Water parameters (water-arc Phase 1: 5 vec4 layout)
    vec4 waterParam0; // waterHeight, fogColor.rgb
    vec4 waterParam1; // fogDensity, normalScale.xyz
    vec4 waterParam2; // fresnelScale, fresnelOffset, phaseTime, blurMultiplier
    vec4 waterParam3; // waveDir1.xy, waveDir2.xy
    vec4 waterParam4; // scaleAbove, scaleBelow, underwaterFogMod, _pad
    mat4 cascadeVP[4];
    vec4 frameAtm;   // [ATM-HOIST] rgb = sunTrans, a = duskAmb (vk_engine.cpp atmHoistFill)
    vec4 shadowAtlasSize;
} scene;

// [ATM-HOIST] the atmosphere terms below are frame-uniform; ON reads the CPU-filled
// SceneUBO.frameAtm, OFF (OPENGIRL_ATM_HOIST=0) evaluates atmSunTau here as before.
layout(constant_id = 34) const bool ATM_HOISTED = true;

layout(set = 0, binding = 1) uniform sampler2D shadowMap;
layout(set = 0, binding = 29) uniform sampler2D farShadowMap;

// M10: IBL textures (Set 0)
layout(set = 0, binding = 2) uniform samplerCube irradianceMap;
layout(set = 0, binding = 3) uniform samplerCube prefilteredMap;
#include "reflection_probe.glsl"
#include "pbr_clearcoat_zero.glsl"
layout(set = 0, binding = 4) uniform sampler2D brdfLUT;
#include "pbr_brdf_sample.glsl"

// P3: Light SSBO (Set 0, Binding 5) — mirror of GPULightData (vk_context.h)
struct GPULightSSBO {
    vec4 positionAndType;   // xyz = pos/dir, w = type (0=dir, 1=point)
    vec4 colorAndIntensity; // rgb = color * intensity, a = intensity
    vec4 params;            // x = radius, y = authored falloff, z = projector ambiance,
                            // w = projector cone edge scale (0 = omni)
    vec4 spot;              // [LLAW] xyz = projector axis, w = cos(FOV/2); read for projectors only
};
// The loop works on this 3-vec4 view; 'spot' is fetched only when params.w > 0.
struct GPULight {
    vec4 positionAndType;
    vec4 colorAndIntensity;
    vec4 params;
};
layout(std430, set = 0, binding = 5) readonly buffer LightBuffer {
    uint lightCount;
    uint _pad0, _pad1, _pad2;   // [LLAW] _pad0 = law (0 legacy, 1 provisional); _pad1/_pad2 reserved
    GPULightSSBO lights[];
} lightBuf;
#include "local_light.glsl"

// G-buffer inputs (set 1)
layout(set = 1, binding = 0) uniform sampler2D gbufAlbedoMetallic;
layout(set = 1, binding = 1) uniform sampler2D gbufNormalRoughness;
layout(set = 1, binding = 2) uniform sampler2D gbufPosition;
layout(set = 1, binding = 3) uniform sampler2D gbufEmissive;
layout(set = 1, binding = 4) uniform sampler2D ssaoTex;  // AO factor (1.0 = no occlusion)
layout(set = 1, binding = 5) uniform sampler2D gbufClearcoat;

layout(location = 0) in vec2 fragTexCoord;

layout(location = 0) out vec4 outColor;

// Trowbridge-Reitz GGX normal distribution
float D_GGX(float NdotH, float roughness) {
    float a  = roughness * roughness;
    float a2 = a * a;
    float d  = NdotH * NdotH * (a2 - 1.0) + 1.0;
    return a2 / (PI * d * d);
}

// Schlick-GGX geometry (single direction)
float G_SchlickGGX(float NdotV, float roughness) {
    float r = roughness + 1.0;
    float k = (r * r) / 8.0;
    return NdotV / (NdotV * (1.0 - k) + k);
}

// Smith geometry (both directions)
float G_Smith(float NdotV, float NdotL, float roughness) {
    return G_SchlickGGX(NdotV, roughness) * G_SchlickGGX(NdotL, roughness);
}

// Schlick Fresnel approximation
vec3 F_Schlick(float cosTheta, vec3 F0) {
    return F0 + (1.0 - F0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

vec3 octDecode(vec2 e) {
    vec3 n = vec3(e.xy, 1.0 - abs(e.x) - abs(e.y));
    if (n.z < 0.0)
        n.xy = (1.0 - abs(n.yx)) * vec2(n.x >= 0.0 ? 1.0 : -1.0,
                                         n.y >= 0.0 ? 1.0 : -1.0);
    return normalize(n);
}

// Shadow calculation with PCF (3x3 kernel)
// Compare each real depth texel before bilinear reconstruction. Interpolating
// depth first and comparing once per tap quantized the 25/9-tap kernels into
// visible steps on oblique edges. Reverse-Z: reference < stored means shadow.
float comparisonFirstTap(sampler2D depthMap, vec2 uv, float referenceDepth) {
    ivec2 extent=textureSize(depthMap,0);
    vec2 position=clamp(uv,vec2(0.0),vec2(1.0))*vec2(extent)-vec2(0.5);
    ivec2 base=ivec2(floor(position));
    vec2 phase=fract(position);
    ivec2 limit=extent-ivec2(1);
    float d00=texelFetch(depthMap,clamp(base,ivec2(0),limit),0).r;
    float d10=texelFetch(depthMap,clamp(base+ivec2(1,0),ivec2(0),limit),0).r;
    float d01=texelFetch(depthMap,clamp(base+ivec2(0,1),ivec2(0),limit),0).r;
    float d11=texelFetch(depthMap,clamp(base+ivec2(1,1),ivec2(0),limit),0).r;
    vec4 comparisons=vec4(referenceDepth<d00,referenceDepth<d10,
                          referenceDepth<d01,referenceDepth<d11);
    return mix(mix(comparisons.x,comparisons.y,phase.x),
               mix(comparisons.z,comparisons.w,phase.x),phase.y);
}

float calcNearShadow(vec4 lightSpacePos) {
    vec3 projCoords = lightSpacePos.xyz / lightSpacePos.w;
    vec2 shadowUV = projCoords.xy * 0.5 + 0.5;

    // Strict DEPTH reject only — point is outside the shadow map's usable depth
    // range, no data. XY out-of-bounds is now handled by a smooth edge-fade below
    // (was: a binary `return 0.0` at the box edge → the hard-edged regional "blue
    // film" boundary, yeuph months-long). The sun shadow map covers only a finite
    // ±48m box near the camera; the old code hard-cut shadow→0 outside it, so the
    // cool ambient-only shadowed region met full sun along a sharp line with no
    // gradient. Now we dissolve that boundary smoothly.
    if (projCoords.z > 1.0 || projCoords.z < 0.0) {
        return 0.0;
    }

    float currentDepth = projCoords.z;
    float bias = 0.0001;

    // dj-panel: wider PCF (5x5 @ 1.7x spread) → soft penumbra instead of the near-hard
    // 3x3 edge that read as "hard cutoffs, no gradients" in shadow (yeuph, months-long).
    float shadow = 0.0;
    vec2 texelSize = 1.0 / textureSize(shadowMap, 0);
    const float spread = 1.7;
    for (int x = -2; x <= 2; x++) {
        for (int y = -2; y <= 2; y++) {
            // Clamp taps to [0,1] so we never sample outside the map at the margin.
            vec2 uv = clamp(shadowUV + vec2(x, y) * texelSize * spread, 0.0, 1.0);
            shadow += comparisonFirstTap(shadowMap, uv, currentDepth + bias);
        }
    }
    shadow /= 25.0;

    // dj-panel FIX (months-long "blue film"): fade the shadow contribution to 0 over
    // the outer ~8% margin of the coverage box so the boundary dissolves instead of
    // stepping. At the exact box edge edgeFade→0 (no shadow = lit); ~8% inside →
    // full shadow. Outside the box, edgeDist goes negative → smoothstep→0 → lit.
    return shadow;
}

float calcFarShadow(vec4 lightSpacePos) {
    vec3 projCoords = lightSpacePos.xyz / lightSpacePos.w;
    vec2 shadowUV = projCoords.xy * 0.5 + 0.5;

    // Strict DEPTH reject only — point is outside the shadow map's usable depth
    // range, no data. XY out-of-bounds is now handled by a smooth edge-fade below
    // (was: a binary `return 0.0` at the box edge → the hard-edged regional "blue
    // film" boundary, yeuph months-long). The sun shadow map covers only a finite
    // ±48m box near the camera; the old code hard-cut shadow→0 outside it, so the
    // cool ambient-only shadowed region met full sun along a sharp line with no
    // gradient. Now we dissolve that boundary smoothly.
    if (projCoords.z > 1.0 || projCoords.z < 0.0) {
        return 0.0;
    }

    float currentDepth = projCoords.z;
    float bias = 0.0001;

    // dj-panel: wider PCF (5x5 @ 1.7x spread) → soft penumbra instead of the near-hard
    // 3x3 edge that read as "hard cutoffs, no gradients" in shadow (yeuph, months-long).
    float shadow = 0.0;
    vec2 texelSize = 1.0 / textureSize(farShadowMap, 0);
    const float spread = 1.7;
    for (int x = -2; x <= 2; x++) {
        for (int y = -2; y <= 2; y++) {
            // Clamp taps to [0,1] so we never sample outside the map at the margin.
            vec2 uv = clamp(shadowUV + vec2(x, y) * texelSize * spread, 0.0, 1.0);
            shadow += comparisonFirstTap(farShadowMap, uv, currentDepth + bias);
        }
    }
    shadow /= 25.0;

    // dj-panel FIX (months-long "blue film"): fade the shadow contribution to 0 over
    // the outer ~8% margin of the coverage box so the boundary dissolves instead of
    // stepping. At the exact box edge edgeFade→0 (no shadow = lit); ~8% inside →
    // full shadow. Outside the box, edgeDist goes negative → smoothstep→0 → lit.
    vec2 edgeDist = min(shadowUV, 1.0 - shadowUV);
    return shadow * smoothstep(0.0,0.08,min(edgeDist.x,edgeDist.y));
}

float calcShadow(vec4 nearPos, vec4 farPos) {
    vec3 n=nearPos.xyz/max(abs(nearPos.w),1e-6);
    float nearEdge=min(1.0-abs(n.x),1.0-abs(n.y))*0.5;
    float nearWeight=(n.z>=0.0 && n.z<=1.0)
                     ? smoothstep(0.04,0.12,nearEdge) : 0.0;
    // Texel-fetch PCF does not need screen derivatives. Outside the blend
    // interval, avoid evaluating the map whose weight is exactly zero.
    if (nearWeight <= 0.0) return calcFarShadow(farPos);
    if (nearWeight >= 1.0) return calcNearShadow(nearPos);
    return mix(calcFarShadow(farPos),calcNearShadow(nearPos),nearWeight);
}

// P7a: EEP-driven atmospheric sky rendering
vec3 computeEEPSky(vec3 rayDir) {
    vec3 sunDir  = normalize(scene.skyParam0.xyz);
    float sunScale = scene.skyParam0.w;

    vec3 blueDensity = scene.skyParam4.xyz;
    float hazeDensity = scene.skyParam4.w;
    vec3 blueHorizon = scene.skyParam5.xyz;
    float hazeHorizon = scene.skyParam5.w;

    vec3 ambientColor = scene.skyParam3.xyz;
    float maxY = scene.skyParam3.w;

    vec3 glowParams = scene.skyParam7.xyz;  // x=halo falloff, y=moonScale (unused here), z=glow intensity
    float gamma = scene.skyParam2.w;

    float densityMult = scene.skyParam7.w;
    float distanceMult = scene.skyParam8.x;
    float starBrightness = scene.skyParam8.y;

    // Elevation-based mixing between zenith and horizon
    float elevation = max(rayDir.y, 0.0);
    float horizonFade = pow(1.0 - elevation, densityMult * 2.0);

    // Rayleigh scattering: blueDensity at zenith, blueHorizon at horizon
    vec3 rayleigh = mix(blueDensity, blueHorizon, horizonFade);

    // Mie haze: adds warm tint at horizon
    float hazeFade = pow(horizonFade, 0.6);
    vec3 haze = blueHorizon * hazeDensity * hazeFade;
    float hazeBlend = hazeHorizon * hazeFade;

    vec3 skyColor = mix(rayleigh, haze, hazeBlend);

    // Sun disc and glow
    float sunAngle = max(dot(rayDir, sunDir), 0.0);
    float haloFalloff = max(glowParams.x, 1.0);
    float glowIntensity = abs(glowParams.z);

    float sunDisc = pow(sunAngle, 512.0 / max(sunScale, 0.1)) * 8.0;
    float sunGlow = pow(sunAngle, haloFalloff) * glowIntensity;

    vec3 sunlightColor = scene.skyParam2.xyz;
    skyColor += sunlightColor * (sunDisc + sunGlow) * 0.3;

    // Below horizon: fade to ambient/ground color
    if (rayDir.y < 0.0) {
        float t = min(-rayDir.y * 6.0, 1.0);
        skyColor = mix(blueHorizon * 0.8, ambientColor * 0.5, t);
    }

    // Clamp to maxY
    skyColor = min(skyColor, vec3(maxY));

    // Gamma correction
    if (gamma > 0.01 && gamma != 1.0) {
        skyColor = pow(skyColor, vec3(1.0 / gamma));
    }

    return skyColor;
}

// ══ One-atmosphere scene lighting (fable 2026-07-05) ══
// The sky dome (sky.frag) computes physical sun transmittance via Chapman-
// function optical depth (Rayleigh + Mie + ozone, planet-shadow occlusion).
// The surface passes inherit THE SAME atmosphere here, so scene light color
// and intensity track the sky with no separate tuning: gold at dusk, fade
// through the terminator, zero direct sun inside the Earth shadow.
// Constants and EEP mappings MUST match sky.frag.
const float ATM_R_PLANET = 6371.0;   // km
const float ATM_H_R      = 8.0;      // Rayleigh scale height (km)
const float ATM_H_M      = 1.2;      // Mie scale height (km)
const float ATM_CAM_ALT  = 0.03;     // km, SL camera scale (matches sky.frag)

// Slant air column — overflow-safe Chapman approximation (== sky.frag).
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

// Vertical ozone column (km at peak density) above altitude h (== sky.frag).
float atmOzoneColAbove(float h) {
    if (h <= 10.0) return 15.0;
    if (h <= 25.0) { float d = h - 10.0; return 15.0 - d * d / 30.0; }
    if (h <= 40.0) { float d = 40.0 - h; return d * d / 30.0; }
    return 0.0;
}

// Per-channel optical depth to the sun from altitude hKm toward local-up
// cosine cosChi; 1e9 when the sun is below the local horizon (Earth shadow).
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
    // Read G-buffer
    vec4 albedoMetallic   = texture(gbufAlbedoMetallic, fragTexCoord);
    vec4 normalRoughness  = texture(gbufNormalRoughness, fragTexCoord);
    vec4 positionData     = texture(gbufPosition, fragTexCoord);

    vec3 albedo    = albedoMetallic.rgb;
    float metallic = albedoMetallic.a;
    vec3 N         = normalRoughness.xyz;
    float roughness = normalRoughness.a;
    vec3 worldPos  = positionData.xyz;
    // P5a: ORM occlusion stored in position alpha (cite: INT-MAT-001)
    float occlusion = positionData.a;

    // P10E-S17: Read emissive data early (needed for Legacy/PBR branching in Lo loop)
    // emissive alpha encodes material type: 0.0=Legacy, 0.5=PBR, 1.0=fullbright
    vec4 emissiveData = texture(gbufEmissive, fragTexCoord);
    vec3 emissive = emissiveData.rgb;
    float matFlag = emissiveData.a;
    bool legacyS1b=legacySpecularMaterial(matFlag);
    vec4 clearcoatData = texture(gbufClearcoat, fragTexCoord);
    float clearcoatFactor = legacyS1b ? 0.0:clearcoatData.z;
    vec3 clearcoatN = N;
    if (pbrEvaluateClearcoat(clearcoatFactor)) clearcoatN = octDecode(clearcoatData.xy);
    float clearcoatRoughness = max(clearcoatData.w, 0.04);
    LegacySpecular legacySpec;
    legacySpec.color=clearcoatData.rgb;
    legacySpec.gloss=legacyS1b?albedoMetallic.a:0.0;
    legacySpec.environment=legacyS1b?clearcoatData.a:0.0;
    if(legacyS1b) {metallic=0.0;roughness=legacySpecularRoughness(legacySpec.gloss);}
    // Tagged gloss is never physical metallic. The separate normal-alpha
    // carrier remains unchanged for the pre-existing generic RT consumer.


    // Background detection: G-buffer cleared to zero, normals will be zero-length
    if (length(N) < 0.01) {
        // P7a: EEP-driven procedural sky (replaces M7b hardcoded sky)
        vec2 ndc = fragTexCoord * 2.0 - 1.0;
        vec4 farClip = scene.invViewProj * vec4(ndc, 1.0, 1.0);
        vec3 rayDir = normalize(farClip.xyz / farClip.w - scene.cameraPos.xyz);

        vec3 skyColor = computeEEPSky(rayDir);

        // M9: Output raw HDR sky (tone mapping moved to composite pass)
        outColor = vec4(skyColor, 1.0);
        return;
    }

    N = normalize(N);

    vec3 V = normalize(scene.cameraPos.xyz - worldPos);
    float NdotV = max(dot(N, V), 0.001);

    // P10E-S17: Legacy vs PBR material branching (computed once before loop)
    float isPBR = (matFlag > 0.25 && matFlag < 0.75) ? 1.0 : 0.0;
    // KHR_materials_ior is encoded into the existing PBR material flag by
    // the one CPU UBO packer.  Default IOR 1.5 is still exactly matFlag 0.5.
    float dielectricF0 = isPBR > 0.5
        ? clamp(0.04 + (matFlag - 0.5) / 0.24, 0.0, 1.0) : 0.04;
    vec3 F0 = mix(vec3(dielectricF0), albedo, metallic);

    // ── One-atmosphere direct luminary (replaces Lever-1's kSunWarm) ──
    // RELATIVE extinction: EEP sunlight_color is defined as the NOON ground-level
    // sun, so apply exp(-(τ(χ) - τ_noon)) — midday is exactly invariant, a low
    // luminary warms AND dims physically, and the Earth-shadow test zeroes it
    // below the horizon. cosChi comes from the ACTIVE directional light
    // (light[0]) — the sun by day, the MOON at night — so moonlight gets the
    // same atmosphere and moonlight shadows light correctly.
    vec3 sunTrans;
    if (ATM_HOISTED) {
        sunTrans = scene.frameAtm.rgb;
    } else {
        float cosChi = (lightBuf.lightCount > 0u && lightBuf.lights[0].positionAndType.w < 0.5)
                     ? normalize(lightBuf.lights[0].positionAndType.xyz).y
                     : normalize(scene.skyParam0.xyz).y;
        vec3 tau     = atmSunTau(ATM_CAM_ALT, cosChi);
        vec3 tauNoon = atmSunTau(ATM_CAM_ALT, 1.0);
        sunTrans = exp(-max(tau - tauNoon, vec3(0.0)));
    }

    // P3: Multi-light loop
    vec3 Lo = vec3(0.0);
    // SHADOW-CONTRAST (2026-07-05, yeuph eyes-gate: "shadows need higher contrast —
    // universal"): capture the sun's shadow factor so the AMBIENT term can be
    // attenuated in shadow too. Previously only direct light was shadowed, so
    // shaded ground kept full sky ambient and washed out.
    float sunShadow = 0.0;
    // [LLAW] diagnostic only (spec constant LLAW_DIAG, OPENGIRL_LIGHT_DIAG=incident):
    // per-pixel local incident sums, R = active law incl. cone, G = legacy law,
    // B = provisional law without cone. Compiled out of production pipelines.
    vec3 llawDiag = vec3(0.0);
    // [LLAW r3.1] projector ambiance's diffuse colour is per-pixel, not per-light: hoisted.
    vec3 ambDiffuse = isPBR > 0.5 ? (1.0 - metallic) * albedo / PI : albedo;
    for (uint i = 0; i < lightBuf.lightCount; i++) {
        GPULight light = GPULight(lightBuf.lights[i].positionAndType,
                                  lightBuf.lights[i].colorAndIntensity,
                                  lightBuf.lights[i].params);
        vec3 L;
        float attenuation = 1.0;

        if (light.positionAndType.w < 0.5) {
            // Directional light
            L = normalize(light.positionAndType.xyz);
        } else {
            // Point light
            vec3 toLight = light.positionAndType.xyz - worldPos;
            float dist = length(toLight);
            L = toLight / max(dist, 0.001);
            float radius = light.params.x;
            // [LLAW 2026-10-01] local-light law (engine/shaders/local_light.glsl).
            // Legacy = the 1 m near-field clamp law (Shinda white-ball class,
            // 2026-07-05: raw 1/d² blew a lamp's own globe up ~100x and bloom
            // repainted it white). Provisional = the authored radius window,
            // bounded by 1 at the source, so that class stays closed.
            if (lightBuf._pad0 == 0u) {
                attenuation = slLegacyAttenuation(dist, radius);
            } else {
                attenuation = slLawAttenuation(dist, radius);   // [LAW 2026-12-07]
            }
            if (LLAW_DIAG) {
                float grey = dot(light.colorAndIntensity.rgb, vec3(1.0 / 3.0));
                float toAuthored = lightBuf._pad0 == 0u ? 0.5 : 1.0;
                llawDiag += vec3(grey * attenuation,
                                 grey * toAuthored * 2.0 * slLegacyAttenuation(dist, radius),
                                 grey * toAuthored * slLocalAttenuation(dist, radius, light.params.y));
            }
            // Out-of-radius early-out (2026-08-01): with 64 lights sent and most
            // pixels outside most radii, a zero-falloff light still paid the full
            // Cook-Torrance below while contributing exactly 0 (radiance scales by
            // attenuation everywhere it is used). Pixel-identical skip. Only the
            // point-light branch — the i==0 directional sun/shadow path never
            // reaches here. [LLAW] also skips a projector outside its cone.
            if (attenuation <= 0.0) { continue; }
            // [LLAW r3.1] the projector cone after the radius early-out (params.w is 0 in legacy):
            // same product, same skip; this shape compiles ~0.5 ms cheaper on NVIDIA at TestVenue.
            if (light.params.w > 0.0) {
                float cone = slProjectorCone(L, lightBuf.lights[i].spot, light.params.w);
                if (cone <= 0.0) { continue; }
                attenuation *= cone;
            }
        }

        vec3 H = normalize(V + L);
        float NdotL = max(dot(N, L), 0.0);
        float NdotH = max(dot(N, H), 0.0);
        float HdotV = max(dot(H, V), 0.0);

        // Cook-Torrance specular BRDF
        float D = D_GGX(NdotH, roughness);
        float G = G_Smith(NdotV, NdotL, roughness);
        vec3  F = F_Schlick(HdotV, F0);

        vec3 specular = (D * G * F) / max(4.0 * NdotV * NdotL, 0.001);
        if(legacyS1b)specular=legacyDirectSpecular(legacySpec,D,G,NdotV,NdotL);
        vec3 kD = (vec3(1.0) - F) * (1.0 - metallic);

        // Shadow: only light[0] if directional
        // dj-panel: directional shadows RE-ENABLED (yeuph 2026-06-21). This is the
        // single tight-frustum (±48m) hard shadow map, softened by calcShadow's
        // boundary edge-fade + 5x5 PCF. Known limitation: hard cutoffs can still read
        // worse than cascaded soft shadows in some scenes — that proper fix is future
        // work; yeuph wants them on now regardless (eyes-test the result). NOTE: the
        // "blue film" artifact is confirmed NOT the shadow term — it persists with
        // shadows off — so that artifact is still open, tracked separately
        // (terrain/foliage lighting suspected).
        const bool SHADOWS_ENABLED = true;
        float shadow = 0.0;
        // [DECIM-PROBE] split mode 1 = sun shadow off (scene.shadowAtlasSize.w; always 0 outside a probe frame).
        const bool probeShadowOff = abs(scene.shadowAtlasSize.w - 1.0) < 0.25;
        if (SHADOWS_ENABLED && !probeShadowOff && i == 0 && light.positionAndType.w < 0.5) {
            vec4 lightSpacePos = scene.lightSpaceVP * vec4(worldPos, 1.0);
            shadow = calcShadow(lightSpacePos, scene.cascadeVP[1] * vec4(worldPos, 1.0));
            sunShadow = shadow;   // SHADOW-CONTRAST: exported for the ambient term
        }

        vec3 radiance = light.colorAndIntensity.rgb * attenuation;
        // One-atmosphere: physical sun transmittance on the directional sun only.
        if (i == 0 && light.positionAndType.w < 0.5) {
            radiance *= sunTrans;
        }

        // P10E-S17: Legacy materials skip /PI (matches stock viewer's softenLightF.glsl)
        vec3 diffuse = isPBR > 0.5 ? (kD * albedo / PI) : albedo;
        // Indirect-lighting P0 (2026-07-05): PRIM lights use energy-conserving
        // WRAP diffuse — saturate((N·L + w)/(1+w)²), McAuley normalization
        // (GPU Gems 3 ch.16 / half-Lambert lineage) — so a lamp fills its room
        // with a soft gradient instead of dying at the terminator. NOT a flat
        // ambient fill (documented milky failure). Directional sun/moon keeps
        // pure Lambert; its shadow map does the terminator work. Specular keeps
        // true N·L for both (wrapped highlights read as varnish smear).
        // [LAW 2026-12-07] prim lights: S x G(N.L) (local_light.glsl slLawDiffuse); the legacy
        // opt-out keeps the WRAP expression, unchanged.
        const float WRAP = 0.35;
        float NdotLd = (light.positionAndType.w < 0.5)
                     ? NdotL
                     : (lightBuf._pad0 == 0u)
                     ? clamp((dot(N, L) + WRAP) / ((1.0 + WRAP) * (1.0 + WRAP)), 0.0, 1.0)
                     : slLawDiffuse(dot(N, L));
        vec3 baseDirect = diffuse * NdotLd + specular * NdotL;
        vec3 layeredDirect = baseDirect;
        if (pbrEvaluateClearcoat(clearcoatFactor)) {
            vec3 ccH = normalize(V + L);
            float ccNdotV = max(abs(dot(clearcoatN, V)), 0.001);
            float ccNdotL = max(dot(clearcoatN, L), 0.0);
            float ccNdotH = max(dot(clearcoatN, ccH), 0.0);
            vec3 ccF = F_Schlick(abs(dot(clearcoatN, V)), vec3(0.04));
            float ccD = D_GGX(ccNdotH, clearcoatRoughness);
            float ccG = G_Smith(ccNdotV, ccNdotL, clearcoatRoughness);
            vec3 ccSpec = (ccD * ccG * ccF)
                        / max(4.0 * ccNdotV * ccNdotL, 0.001);
            layeredDirect = baseDirect * (vec3(1.0) - ccF * clearcoatFactor)
                               + ccSpec * ccNdotL * clearcoatFactor;
        }
        Lo += layeredDirect * radiance * (1.0 - shadow);
        // [LLAW] projector ambiance: direction-free fill inside the cone (radiance
        // already carries the cone); params.z is 0 for omni lights and in legacy.
        Lo += ambDiffuse * radiance * slProjectorAmbiance(light.params.z);   // [LLAW r3.1] branch-free, exactly 0 for omni
    }

    // M10: IBL ambient lighting (split-sum approximation)
    vec3 kS_ambient = F_Schlick(NdotV, F0);
    vec3 kD_ambient = (vec3(1.0) - kS_ambient) * (1.0 - metallic);

    // Diffuse IBL
    vec3 irradiance = sampledIrradiance(worldPos, N);
    vec3 diffuseIBL = kD_ambient * albedo * irradiance;

    // Specular IBL (split-sum)
    vec3 R = reflect(-V, N);
    const float MAX_REFLECTION_LOD = 4.0;
    vec3 prefilteredColor = sampledPrefiltered(worldPos, R, roughness * MAX_REFLECTION_LOD);
    vec2 brdf = texture(brdfLUT, vec2(NdotV, roughness)).rg;
    vec3 specularIBL = prefilteredColor * (F0 * brdf.x + brdf.y);
    // FOLIAGE-ALPHA arc (2026-07-05): stock-viewer parity — LEGACY materials have NO
    // environment-specular reflection (only explicit legacy "shiny" does, unwired).
    // The split-sum brdf.y additive term put a whitish sky sheen on every legacy
    // face (foliage, terrain-adjacent prims) — a chunk of the pale-vs-Firestorm cast
    // (and a suspect for the long-open "blue film"). PBR faces keep full IBL spec.
    specularIBL *= isPBR;
    if(legacyS1b)specularIBL=legacyEnvironmentSpecular(legacySpec,prefilteredColor,
        diffuseIrradianceAvailable(worldPos));
    vec3 ccFibl = vec3(0.0);
    if (pbrEvaluateClearcoat(clearcoatFactor)) {
        float ccNdotV = max(abs(dot(clearcoatN, V)), 0.001);
        vec2 ccBrdf = pbrClearcoatBrdf(vec2(ccNdotV, clearcoatRoughness));
        vec3 ccR = reflect(-V, clearcoatN);
        vec3 ccPrefiltered = sampledPrefiltered(worldPos, ccR, clearcoatRoughness * MAX_REFLECTION_LOD);
        ccFibl = F_Schlick(ccNdotV, vec3(0.04));
        vec3 clearcoatIBL = ccPrefiltered * (vec3(0.04) * ccBrdf.x + ccBrdf.y)
                          * clearcoatFactor;
        diffuseIBL *= vec3(1.0) - ccFibl * clearcoatFactor;
        specularIBL *= vec3(1.0) - ccFibl * clearcoatFactor;
        specularIBL += clearcoatIBL;
    }

    // P10E-S13: Sky-direction ambient irradiance
    //
    // Research synthesis (BRIEF-018) found the root cause: the stock viewer's
    // reflection probe system provides 2-5x more irradiance than bare atmospheric
    // ambient. Our cubemaps are 1x1 black. The flat skyParam3-based ambient was
    // too dim at night for linearized dark textures (sRGB 0.25 -> linear 0.051).
    //
    // Fix: evaluate the sky in the surface normal's direction, approximating what
    // the stock viewer's default probe captures. Use the EEP sky parameters
    // (blue_density, blue_horizon, ambient_color) to build a hemisphere of light.
    //
    // Stock viewer Legacy formula (softenLightF.glsl:224-240):
    //   color = (irradiance + sun) * linear_albedo  [no PI, no kD]
    // We match this approach for the ambient term.

    vec3 sunDir = normalize(scene.skyParam0.xyz);
    vec3 skyAmbient = scene.skyParam3.xyz;   // EEP ambient_color
    vec3 skyZenith  = scene.skyParam4.xyz;   // blue_density (zenith color)
    vec3 skyHorizon = scene.skyParam5.xyz;   // blue_horizon (horizon color)
    vec3 sunColor   = scene.skyParam2.xyz;   // sunlight_color

    // Normal elevation — engine is Y-up (model matrix remaps SL Z → engine Y)
    float nElev = max(N.y, 0.0);

    // Hemisphere irradiance: blend zenith/horizon based on surface normal direction
    // Normals facing up see zenith color; horizontal normals see horizon color
    vec3 skyIrradiance = mix(skyHorizon, skyZenith, sqrt(nElev));

    // Ensure ambient_color is always a floor (handles dark/unusual skies)
    skyIrradiance = max(skyIrradiance, skyAmbient);

    // Attenuate like stock viewer: pow(0.9) tames extreme HDR values
    skyIrradiance = pow(max(skyIrradiance, vec3(0.0)), vec3(0.9));

    // UP-hemisphere modulation (fable 2026-07-05): the old stock formula keyed
    // ambient to abs(dot(N, lightDir)) — an AXIS-symmetric darkening along the
    // sun line that read as a fake static shadow "cast toward the sun" and was
    // invariant under sunrise<->sunset flips (same axis!) — yeuph's dock demo.
    // Skylight isn't sun-axis-keyed: up-facing surfaces see sky, down-facing
    // see ground. Simple physical hemisphere instead.
    float hemiMod = mix(0.55, 1.0, clamp(N.y * 0.5 + 0.5, 0.0, 1.0));

    // ── One-atmosphere ambient: sky irradiance tracks the still-sunlit UPPER
    // atmosphere (25 km transmittance) — daylight ~1.0, fading through civil
    // twilight, ~0 in the Earth shadow. At night a MOONLIT floor takes over
    // (brighter when the moon is up) and the ambient hue shifts moon-blue.
    float cosChiAmb = normalize(scene.skyParam0.xyz).y;
    float duskAmb;
    if (ATM_HOISTED) {
        duskAmb = scene.frameAtm.a;
    } else {
        vec3 ambTrans = exp(-atmSunTau(25.0, cosChiAmb));
        duskAmb = dot(ambTrans, vec3(0.2126, 0.7152, 0.0722));
    }
    float moonUpF   = clamp(normalize(scene.skyParam1.xyz).y * 3.0, 0.0, 1.0);
    float nightF    = 1.0 - smoothstep(-0.10, 0.02, cosChiAmb);
    float ambientScale = 1.5 * mix(0.05 + 0.10 * moonUpF, 1.0, duskAmb);

    // Apply scaling (matches stock's sky_ambient_scale + probe contribution)
    vec3 totalIrradiance = skyIrradiance * hemiMod * ambientScale;
    totalIrradiance *= mix(vec3(1.0), vec3(0.62, 0.72, 1.08), nightF);  // moonlight-blue night ambient

    // Use linear albedo directly (matches stock viewer's Legacy formula).
    // Stock: color = irradiance * srgb_to_linear(baseColor)
    // No perceptual lift, no division by PI, no kD energy conservation.
    // Legacy terrain and foliage retain their authored EEP ambient. A completed
    // sky capture replaces the fallback only in the PBR material path.
    vec3 flatAmbient = isPBR > 0.5 && diffuseIrradianceAvailable(worldPos)
        ? vec3(0.0) : albedo * totalIrradiance;
    // [INDOOR] GAP row e: inside an authored box probe the sky is mostly roofed off.
    // L0: the legacy hemisphere takes k_hemi (0). L1+S: every sky-cube term (diffuse, base spec,
    // S1b env, clearcoat) takes k_sky, only where no local probe was picked. Outside every
    // box (n = 0 included) no expression changes: a branch, never a x1.0.
    int indoorBox = indoorBoxIndex(worldPos);
    if (indoorBox >= 0) {
        flatAmbient *= reflectionProbe.indoorK.y;
        // [INDOOR-FILL] F2: the box's one-bounce fill from its own lamps (Viewer/IndoorVolumes.hs), after k_hemi.
        flatAmbient += albedo * reflectionProbe.indoorBoxes[indoorBox].fill.rgb;
        if (reflectionProbeIndex(worldPos) < 0) {
            diffuseIBL *= reflectionProbe.indoorK.x;
            specularIBL *= reflectionProbe.indoorK.x;
        }
    }

    // P5a: Apply ORM occlusion to ambient/IBL term
    float ao = texture(ssaoTex, fragTexCoord).r;  // SSAO AO factor (1.0 when disabled)
    vec3 ambient = (diffuseIBL + specularIBL + flatAmbient) * occlusion * ao;
    // dj-panel: white-balance the BLUE CAST out by cutting the ambient's blue channel
    // (the frozen-blue IBL + EEP-blue sky tint cool the shadows). Unlike desaturating
    // toward gray (which dulled the whole image — yeuph), this keeps R/G saturation.
    ambient *= vec3(1.0, 0.90, 0.90) * 0.80;  // -20% ambient + gentle blue trim. (yeuph 2026-06-21: the prior vec3(1.05,1.0,0.58) blue-cut over-warmed the image → greenish/yellow hue on grass; neutralized red 1.05→1.0 and raised blue 0.58→0.82 to dial the green back while still trimming the frozen-blue IBL cast.) (yeuph 2026-06-23: two further equal dial-back steps toward neutral — green 1.0→0.95→0.90, blue 0.82→0.86→0.90; green now == blue so the green-over-blue cast is gone, leaving only a faint warm red bias.)
    // SHADOW-CONTRAST (2026-07-05): darken ambient in sun-shadowed areas. Factor comes
    // from scene.skyParam9.y (env OPENGIRL_SHADOW_AMBIENT, default 1.0, live-tunable
    // via relaunch); guard treats <=0 (older DLL writing zeroed pads) as OFF (1.0).
    float shadowAmb = scene.skyParam9.y > 0.0 ? scene.skyParam9.y : 1.0;
    ambient *= mix(1.0, shadowAmb, sunShadow);

    // M7f: Add emissive contribution
    // P10E-S17: Decode material type from emissive alpha (already read above)
    float isFullbright = matFlag > 0.75 ? 1.0 : 0.0;

    // Indirect-lighting arc (2026-07-05): hue-preserving emissive knee. Glow-
    // boosted fullbright emissive reaches several HDR units; ACES + the bloom
    // screen-blend repaint any such pixel flat WHITE (the moon-disc lesson) —
    // every neon/lamp fixture read as a white blob while Firestorm kept them
    // saturated. Soft-compress the emissive's PEAK channel toward C=1.35 (just
    // over the bloom threshold: a gentle halo survives) with hue kept exact.
    vec3 color;
    if (isPBR > 0.5) {
        vec3 coatedEmissive = emissive * (vec3(1.0) - ccFibl * clearcoatFactor);
        color = pbrComposeLitEmission(Lo, ambient, coatedEmissive);
    } else {
        // Preserve the local legacy/fullbright knee and composition byte-for-byte.
        {
            const float EK_S = 0.75, EK_C = 1.35;
            float ekM = max(emissive.r, max(emissive.g, emissive.b));
            if (ekM > EK_S) {
                float ekD = EK_C - EK_S;
                float ekNew = EK_S + ekD * (ekM - EK_S) / ((ekM - EK_S) + ekD);
                emissive *= ekNew / ekM;
            }
        }
        // Fullbright objects bypass lighting: emissive only, no Lo or ambient.
        color = Lo * (1.0 - isFullbright)
              + ambient * (1.0 - isFullbright) + emissive;
        float legacyMask=legacyEmissionMask(matFlag);
        if(legacyMask>0.0)
            color=(Lo+ambient)*(1.0-legacyMask)+emissive+albedo*legacyMask;
    }

    // [DECIM-PROBE] lighting split, probe frames only (scene.shadowAtlasSize.w, 0 in production): show ONE input
    // of this pixel's lighting so a decimated-vs-HIGH difference can be attributed to it. 2 = albedo, 3 = world
    // normal, 4 = lit-by-sun factor (1 - sunShadow), 5 = ORM occlusion. Mode 1 (sun shadow off) is applied above.
    const float probeMode = scene.shadowAtlasSize.w;
    if (probeMode > 1.5) {
        vec3 dbg = probeMode < 2.5 ? albedo
                 : probeMode < 3.5 ? N * 0.5 + 0.5
                 : probeMode < 4.5 ? vec3(1.0 - sunShadow)
                 : vec3(occlusion);
        outColor = vec4(dbg, 1.0);
        return;
    }

    // M9: Output raw HDR (tone mapping moved to composite pass)
    outColor = vec4(color, 1.0);
    // [LLAW] diagnostic readback mode (default off): replace shading with the
    // local incident sums so a G-buffer+HDR capture reads them per pixel.
    if (LLAW_DIAG) {
        outColor = vec4(llawDiag, 1.0);
    }
}
