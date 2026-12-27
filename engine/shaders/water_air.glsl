// Copied by script from the pinned water.frag (our own code): the shared one-atmosphere terms.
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

// High water only, from here on: the light on level land beside the water, as lighting.frag makes it (sun + the region's sky colours), and what share of it reaches what lies under water.
// The sky colours last until the sun is well down, the sky picture darkens long before, and everything the water mirrors and glows comes from the picture. Sand lit like the land then
// shone turquoise out of a dark evening sea. So its light falls with the sky picture, half way (the land beside it keeps its own). How far both have fallen is measured against the region's
// own midday: regions choose their sky colours freely, and the picture does not follow them. 1 while the sun stands high (from 30 degrees up); wind.w = 1 keeps the evening shine.
void landAndWet(Light l, out vec3 land, out vec3 wet) {
  const vec3 LUM = vec3(0.2126, 0.7152, 0.0722); float sunY = normalize(scene.skyParam0.xyz).y, dusk = dot(exp(-atmSunTau(25.0, sunY)), LUM), moonUp = clamp(normalize(scene.skyParam1.xyz).y*3.0, 0.0, 1.0);
  vec3 sun = l.sun*max(l.L.y, 0.0)/3.14159265, sky = pow(max(max(scene.skyParam4.xyz, scene.skyParam3.xyz), vec3(1e-4)), vec3(0.9))*vec3(1.2, 1.08, 1.08);
  land = sun + sky*mix(0.05 + 0.10*moonUp, 1.0, dusk)*mix(vec3(1.0), vec3(0.62, 0.72, 1.08), 1.0 - smoothstep(-0.10, 0.02, sunY));
  // the midday: the sun straight above (twice its colour, as vk_engine.cpp updateSceneUBO makes it), with the sky colours on land, with the sky picture of a clear midday on the water
  vec3 noon = max(scene.skyParam2.xyz, vec3(0.6))*(2.0/3.14159265), r = (sun + l.amb*0.9)/(noon*(1.0 + min(scene.skyParam4.xyz, vec3(0.8))*vec3(0.66, 0.55, 0.73)))*(noon + sky)/land;
  wet = mix(clamp(pow(mix(vec3(dot(r, LUM)), r, 0.50), vec3(0.55)), 0.2, 1.0), vec3(1.0), max(nw.wind.w, smoothstep(0.14, 0.50, sunY)));
}
