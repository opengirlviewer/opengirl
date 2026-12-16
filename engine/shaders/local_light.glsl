// local_light.glsl — the LOCAL (prim) light law, shared by lighting.frag and
// forward.frag. [LLAW 2026-10-01, lane L]
//
// Selected per frame by the light-buffer header (lightBuf._pad0, packed by
// VulkanEngine::updateLightSSBO from OPENGIRL_LOCAL_LIGHT_LAW):
//   0 = LEGACY (opt-out):  window^2 / max(d^2, 1) on x2 intensity, every light omni.
//   1 = PROVISIONAL (default): window^2 on AUTHORED intensity, projector cone + ambiance.
//
// Why the provisional law. The legacy law multiplies the authored radius window
// by an absolute 1/d^2 whose unit nobody stated, so a light authored with radius
// 10 m effectively reached 1.5-3 m: at TestVenue the 18 lamps hanging 6-8 m over the
// floor delivered 0.0002-0.004 each (_OPUS55_ON1_LIGHTING_REVIEW_2026-10-01.md).
// The window alone honours the authored reach and is bounded by 1 at the source,
// so the near-field blow-up the 1 m clamp was added for (the 2026-07-05 "green
// orbs blown out" class) cannot come back: at a lamp's own globe the provisional
// value is <= half the legacy one.
//
// PROVISIONAL until calibrated against rendered measurements (tool party, data
// only): the curve shape, the use of the authored 'falloff' (params.y, carried
// but unused here), the ambiance scale and the cone edge.

#ifndef LOCAL_LIGHT_GLSL
#define LOCAL_LIGHT_GLSL

// Diagnostic incident readback (OPENGIRL_LIGHT_DIAG=incident). A SPECIALIZATION
// constant, not a runtime flag: production pipelines are created with it false,
// so the driver compiles every diagnostic line out (no registers, no branches).
layout(constant_id = 33) const bool LLAW_DIAG = false;

// Pre-LLAW law, expression-for-expression (the opt-out arm must stay bit-identical).
float slLegacyAttenuation(float dist, float radius) {
    float falloff = clamp(1.0 - (dist * dist) / (radius * radius), 0.0, 1.0);
    return (falloff * falloff) / max(dist * dist, 1.0);
}

// The PROVISIONAL radius window. Lit surfaces use slLawAttenuation below; this one stays, unchanged,
// for the volumetric beams (their march segment and beam cull are the r sphere; the law was measured
// on lit floors, not beams) and for the LLAW_DIAG readback.
float slLocalAttenuation(float dist, float radius, float authoredFalloff) {
    float w = clamp(1.0 - (dist * dist) / (radius * radius), 0.0, 1.0);
    return w * w;
}

// [LAW 2026-12-07] The local-light law, fitted on rendered floors (M7a / M7d, 17 rows) and confirmed
// on held-out data (M7e), lane-WATER law paper 071bccd0 + verdict ac09b838:
//   L = S x I x g(falloff) x F(d / r) x G(N.L)
//   F(x) = (1 - x / XC)^2 for x < XC, else 0      (reach XC x the authored radius)
//   G(c) = (c + K) / (1 + K)                       (prim-light diffuse; specular keeps N.L)
// g(falloff) is the intensity gain the engine packs (VulkanEngine::updateLightSSBO, falloffGain).
// S anchors the normal-incidence peak at today's 1 / 1.35 (the old WRAP 0.35 normalisation).
// Mirror: src/Viewer/IndoorVolumes.hs lawXC / lawK / lawS (the F2 lamp fill); same literals.
// Default ON; OPENGIRL_LOCAL_LIGHT_LAW=legacy keeps the pre-LLAW law (slLegacyAttenuation, WRAP 0.35).
const float SL_LAW_XC = 1.490;
const float SL_LAW_K  = 0.010;
const float SL_LAW_S  = 0.7407;

// F(d / r). 1 at the source (bounded like the window it replaces), 0 from XC x r on: the shaders'
// attenuation <= 0 early-out is the law's range cut.
float slLawAttenuation(float dist, float radius) {
    float f = clamp(1.0 - dist / (SL_LAW_XC * radius), 0.0, 1.0);
    return f * f;
}

// S x G(N.L) for a prim light's diffuse term.
float slLawDiffuse(float NdotLraw) {
    return SL_LAW_S * clamp((NdotLraw + SL_LAW_K) / (1.0 + SL_LAW_K), 0.0, 1.0);
}

// Projector cone (public LIGHT_IMAGE semantics: light leaves along the prim's
// local -Z, FOV is the full cone angle). 'spot.xyz' is that emission axis in
// engine space and 'spot.w' = cos(FOV/2); 'edgeScale' (light params.w, packed by
// the engine) = 50 / max(1 - cos(FOV/2), 1e-4), and 0 marks an omni light, whose
// spot vec4 is then never loaded. L points from the surface to the light. Outside
// the cone the result is exactly 0 (behind the light included); a zero FOV gives
// 0 everywhere. A thin edge band (2 % of the cone's cos-width) keeps the
// untextured edge from aliasing; the projector texture, a later rung, will own the
// real footprint.
float slProjectorCone(vec3 L, vec4 spot, float edgeScale) {
    float cosTheta = dot(-L, spot.xyz);
    return clamp((cosTheta - spot.w) * edgeScale, 0.0, 1.0);
}

// Projector ambiance (public: a blurred fill of the projected image on every
// face inside the cone, regardless of facing or shadow, proportional to the
// value). Faithful by default: the AUTHORED value, clamped to [0, 1] only as a
// sanity bound. PROVISIONAL scale (radiance at the surface x ambiance) until the
// tool party measures it; the same public page reports values above 0.5 adding
// nothing visible, which that measurement settles, not us.
float slProjectorAmbiance(float ambiance) {
    return clamp(ambiance, 0.0, 1.0);
}

#endif
