#version 450
#extension GL_GOOGLE_include_directive : require

// volumetric.frag — VOLUMETRIC LIGHT BEAMS V1 ("unshadowed V1"): the half-resolution
// in-scatter march. [VOLUMETRIC V1 2026-10-03, lane L]
//
// One fragment per half-res texel. Texel j follows the camera ray through full-res
// pixel 2j (its top-left child) from the camera to that pixel's opaque surface; the sky
// (reversed-Z depth 0) and anything farther end at the far bound pc.farM (4096 m: the
// scene UBO carries no far-plane value). [r2] No 64 m cap: each beam light bounds its
// own work. The engine hands the shader up to pc.beamCount light indices (the CPU-side
// beam-light cap, VolumetricSystem::selectBeams: projectors whose radius sphere meets
// the view frustum, nearest first). For each, only its radius-sphere segment [t0, t1] of
// the ray is sampled: n = clamp(ceil((t1 - t0) / 0.5 m), 8, pc.maxSamples) samples, step
// = (t1 - t0) / n, t = t0 + (s + jitter) * step, with the 4x4 Bayer jitter. Each sample adds
//     colour*intensity * window(d) * cone * HG(cos, g) * density * step * exp(-density * t)
// where window and cone are the LLAW functions the lighting pass uses
// (local_light.glsl, reused, not re-derived) and density is
//     pc.densityBase * hazeDensity * densityMultiplier     (scene skyParam4.w, skyParam7.w)
// clamped to pc.maxDensity (0.25 /m, a safety bound; see VolumetricSystem): the sky's
// fog sets the beams (no fog, no cones; lots of fog, lots of cone). V1/r2 adds the
// in-scatter only; it never attenuates the scene behind the beam.
// Output: rgb = in-scattered radiance, a = the march length in metres (the upsample's
// bilateral key, <= farM, so finite in RGBA16F). volumetric_upsample.frag adds it into
// the HDR target before the forward pass, so creator-made beam prims still draw as
// authored on top.
//
// V1 LIMITS — both are V2, and both are deliberate:
//   * UNSHADOWED on the light side. Local lights have no shadow maps, so a beam is not
//     blocked by geometry between the projector and the sample: it passes through
//     walls, ceilings and avatars that stand in the cone.
//   * NO projector-texture modulation. The beam carries the light's colour, shaped by
//     the cone and the radius window only, not by the projected image.
// Only projectors make beams: an omni lamp scattering uniformly reads as fog around
// every light, not as a beam, so V1 skips omni and directional lights entirely.
//
// Sampling outside a light's radius sphere would add exactly 0 (the window is 0 there),
// so stepping only its segment loses nothing and puts every sample where the beam is.

#include "volumetric_common.glsl"

// Light SSBO (set 0, binding 5) — mirror of GPULightData / LightBufferData (vk_context.h),
// as lighting.frag declares it.
struct GPULightSSBO {
    vec4 positionAndType;   // xyz = pos/dir, w = type (0=dir, 1=point)
    vec4 colorAndIntensity; // rgb = color * intensity, a = intensity
    vec4 params;            // x = radius, y = authored falloff, z = projector ambiance,
                            // w = projector cone edge scale (0 = omni)
    vec4 spot;              // xyz = projector axis, w = cos(FOV/2); w <= -1.5 = omni
};
layout(std430, set = 0, binding = 5) readonly buffer LightBuffer {
    uint lightCount;
    uint _pad0, _pad1, _pad2;   // _pad0 = local-light law (0 legacy, 1 provisional)
    GPULightSSBO lights[];
} lightBuf;
#include "local_light.glsl"

// Full-res depth (reversed-Z, 0 = far), read with texelFetch only.
layout(set = 1, binding = 0) uniform sampler2D depthTex;

layout(push_constant) uniform VolumetricPC {
    float densityBase;  // BASE (VolumetricSystem, OPENGIRL_VOLUMETRIC_DENSITY)
    uint  maxSamples;   // per-light sample cap (OPENGIRL_VOLUMETRIC_STEPS, default 32)
    float farM;         // march bound for the sky and anything farther, metres
    float phaseG;       // Henyey-Greenstein asymmetry
    float maxDensity;   // safety clamp on the final density (kVolumetricMaxDensity, 0.25 /m)
    uint  jitterFrame;  // gate NEGCTL only (OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL=1); 0 otherwise
    uint  beamCount;    // beam lights selected this frame (<= the cap, <= 64)
    uint  _pad0;
    uvec4 beamIdx[4];   // their light-SSBO indices, 8 bits each, 4 per uint
} pc;

// Segment sampling: target spacing along a light's segment, and the minimum sample count.
const float VOL_SEG_STEP_M  = 0.5;
const uint  VOL_SEG_MIN_SMP = 8u;

layout(location = 0) in vec2 fragTexCoord;   // unused: fetches are pixel-exact via gl_FragCoord

layout(location = 0) out vec4 outScatter;

// 4x4 Bayer matrix (row-major), values 0..15.
const float BAYER4[16] = float[16]( 0.0,  8.0,  2.0, 10.0,
                                   12.0,  4.0, 14.0,  6.0,
                                    3.0, 11.0,  1.0,  9.0,
                                   15.0,  7.0, 13.0,  5.0);

// Henyey-Greenstein phase function, normalised over the sphere (1/sr). cosTheta is the
// cosine between the light's travel direction and the direction toward the camera.
float henyeyGreenstein(float cosTheta, float g) {
    float g2 = g * g;
    float denom = max(1.0 + g2 - 2.0 * g * cosTheta, 1e-4);
    return (1.0 - g2) / (4.0 * VOL_PI * denom * sqrt(denom));
}

void main() {
    ivec2 fullSize = textureSize(depthTex, 0);
    ivec2 halfPix  = ivec2(gl_FragCoord.xy);
    ivec2 fullPix  = min(halfPix * 2, fullSize - 1);
    float depth    = texelFetch(depthTex, fullPix, 0).r;

    float rayLen;
    vec3 rayDir = volCameraRay(fullPix, fullSize, depth, pc.farM, rayLen);
    vec3 cam = scene.cameraPos.xyz;

    // Clamped so a caller that never set the sky (densityMultiplier left at 1.0) cannot
    // fog the frame; inert at every EEP-authorable value (see VolumetricSystem).
    float density = min(pc.densityBase * scene.skyParam4.w * scene.skyParam7.w, pc.maxDensity);
    uint  maxS    = max(pc.maxSamples, 1u);
    uint  minS    = min(VOL_SEG_MIN_SMP, maxS);
    vec3  inScatter = vec3(0.0);

    if (density > 0.0 && rayLen > 1e-3 && pc.beamCount > 0u) {
        // jitterFrame shifts the 4x4 pattern for the NEGCTL arm only; at 0 (production)
        // this is exactly the static V1 pattern.
        ivec2 jOff    = ivec2(int(pc.jitterFrame & 3u), int((pc.jitterFrame >> 2) & 3u));
        ivec2 jPix    = (halfPix + jOff) & 3;
        float jitter  = (BAYER4[jPix.y * 4 + jPix.x] + 0.5) / 16.0;

        uint beams = min(pc.beamCount, 64u);
        for (uint j = 0u; j < beams; j++) {
            // The j-th selected light: 8-bit SSBO index, four per uint.
            uint i = (pc.beamIdx[j >> 4u][(j >> 2u) & 3u] >> ((j & 3u) * 8u)) & 0xFFu;
            if (i >= lightBuf.lightCount) { continue; }
            // The CPU selected projectors only; the same tests stay here as a guard.
            // params.w is the engine's projector marker (0 for omni and directional lights,
            // and for every light under the legacy law); the spot test is the packing's own
            // definition (cos(FOV/2) > -1.5, non-zero axis).
            vec4 params = lightBuf.lights[i].params;
            if (params.w <= 0.0) { continue; }
            vec4 spot = lightBuf.lights[i].spot;
            if (spot.w <= -1.5 || dot(spot.xyz, spot.xyz) < 1e-12) { continue; }

            // Radius reach: the part [t0, t1] of the march inside the light's radius sphere.
            vec3  lightPos = lightBuf.lights[i].positionAndType.xyz;
            float radius   = params.x;
            vec3  oc = lightPos - cam;
            float b  = dot(oc, rayDir);
            float h2 = radius * radius - (dot(oc, oc) - b * b);
            if (h2 <= 0.0) { continue; }
            float h  = sqrt(h2);
            float t0 = max(b - h, 0.0);
            float t1 = min(b + h, rayLen);
            if (t0 >= t1) { continue; }

            // Per-light segment stepping: n samples over [t0, t1] only.
            float segLen = t1 - t0;
            uint  n      = clamp(uint(ceil(segLen / VOL_SEG_STEP_M)), minS, maxS);
            float segStep = segLen / float(n);

            // colorAndIntensity.rgb is ALREADY colour * intensity (updateLightSSBO);
            // .a repeats the intensity and must not be applied a second time.
            vec3 lightRGB = lightBuf.lights[i].colorAndIntensity.rgb;
            float acc = 0.0;
            for (uint s = 0u; s < n; s++) {
                float t = t0 + (float(s) + jitter) * segStep;
                vec3  x = cam + rayDir * t;
                vec3  toLight = lightPos - x;
                float dist = length(toLight);
                vec3  L = toLight / max(dist, 0.001);
                // Projectors exist only under the provisional law (legacy packs params.w = 0
                // and was rejected above), so its window is the active falloff here.
                float att = slLocalAttenuation(dist, radius, params.y);
                if (att <= 0.0) { continue; }
                // L points from the sample to the light, as slProjectorCone expects.
                float cone = slProjectorCone(L, spot, params.w);
                if (cone <= 0.0) { continue; }
                // Light travels along -L; the camera receives along -rayDir: cos = dot(L, rayDir).
                float phase = henyeyGreenstein(dot(L, rayDir), pc.phaseG);
                acc += att * cone * phase * exp(-density * t);
            }
            inScatter += lightRGB * (acc * segStep);   // per light: its own step length
        }
        inScatter *= density;
    }

    outScatter = vec4(inScatter, rayLen);
}
