// Shared by the High water's shaders: the scene's numbers, what lies behind the water, the waves, the waves that run up the beach.
#ifndef SSR_STEPS
#define SSR_STEPS 16
#define SSR_GROW 1.45
#endif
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
// Set 1, all of it made in water_high.cpp: the picture and the exact depth behind the water, a half-size depth picture for the mirror, the live sky, the waves.
layout(set = 1, binding = 20) uniform samplerCube skyCube;
layout(set = 1, binding = 21) uniform sampler2D sceneCopy;
layout(set = 1, binding = 22) uniform sampler2D sceneDepth;   // depth of every solid thing, exact, reversed: 0 = nothing there
// tile: 1/size of the three wave tiles, wave time (s); amp: slope scale x, z, height scale, gust depth; misc: foam, light patterns on the floor, mirror, run-up;
// wind: direction the foam goes (xz), water height, 1 = what lies under water keeps the light of the land in the evening (landAndWet)
layout(set = 1, binding = 28) uniform NewWater { vec4 tile; vec4 amp; vec4 misc; vec4 wind; mat4 invVP; vec4 viewZ; } nw;
vec4 posAt(vec2 uv) {   // world position of what is drawn there, w = 0 where nothing was drawn
  float z = textureLod(sceneDepth, uv, 0.0).r; if (z <= 0.0) return vec4(0.0);
  vec4 h = nw.invVP*vec4(uv*2.0 - 1.0, z, 1.0); return vec4(h.xyz/h.w, 1.0);
}
vec4 projUV(vec3 q) { vec4 c = scene.proj*scene.view*vec4(q, 1.0); return vec4(c.xy/c.w*0.5 + 0.5, c.w, 1.0); }  // xy = uv, z = view depth
float viewDepth(vec3 p) { return -(scene.view*vec4(p, 1.0)).z; }
layout(set = 1, binding = 24) uniform sampler2D standDepth;   // half size, from water_high_stand.comp: distance along the view, below zero for what lies under the water
float standAt(vec2 uv, float side) { float d = textureLod(standDepth, uv, 0.0).r*side; return d > 0.0 ? d : 1e6; }   // side 1: what stands above the water, -1: what lies under it
float ssrHit = 0.0, ssrMax = 1e6;   // how far away the last mirrored thing was, how far to look (m)
// Screen-space reflection: rgb = reflected colour, a = how much to trust it. One multiply-add and one small fetch per step.
// rough = spread of the slopes this pixel can't show: the further the mirrored thing, the softer it gets
vec4 ssr(vec3 P, vec3 R, float rough, float side) {
  mat4 M = scene.proj*scene.view; vec4 a = M*vec4(P, 1.0), b = M*vec4(R, 0.0); float t = 0.15, dt = 0.20, pt = 0.0;
  for (int i = 0; i < SSR_STEPS; ++i) {
    vec4 c = a + b*t; vec2 uv = c.xy/c.w*0.5 + 0.5; bool last = c.w < 0.05 || any(greaterThan(abs(uv - 0.5), vec2(0.5)));
    if (last) {   // this step leaves the picture: look once more where it does, or what stands just before the edge is cut off in hard patches
      float lo = pt, hi = t; for (int k = 0; k < 5; ++k) { float m = 0.5*(lo + hi); c = a + b*m; if (c.w < 0.05 || any(greaterThan(abs(c.xy), vec2(c.w)))) hi = m; else lo = m; }
      t = lo; c = a + b*t; uv = c.xy/c.w*0.5 + 0.5; }
    float gap = c.w - standAt(uv, side);
    if (gap > 0.0 && gap < max(0.6, dt*2.0)) {
      float lo = pt, hi = t; for (int k = 0; k < 5; ++k) { float m = 0.5*(lo + hi); c = a + b*m; if (c.w > standAt(c.xy/c.w*0.5 + 0.5, side)) hi = m; else lo = m; }
      c = a + b*hi; uv = c.xy/c.w*0.5 + 0.5; ssrHit = hi;
      if (abs(c.w - standAt(uv, side)) < max(0.35, 0.03*c.w)) { vec2 e = smoothstep(vec2(0.0), vec2(0.07), min(uv, 1.0 - uv)); return vec4(textureLod(sceneCopy, uv, clamp(log2(max(hi/c.w*rough*0.8*float(textureSize(sceneCopy, 0).y), 1.0)), 0.0, 5.0)).rgb, e.x*e.y); }
    }
    if (last || t > ssrMax) break; pt = t; t += dt; dt *= SSR_GROW;
  }
  return vec4(0.0);
}
layout(set = 1, binding = 26) uniform sampler2DArray longWaves;   // the two tiles of long waves need only 128 x 128 points
layout(set = 1, binding = 23) uniform sampler2D shortWaves;       // 256 x 256
vec4 waveLod(vec2 uv, int c, float l) { return c < 2 ? textureLod(longWaves, vec3(uv, float(c)), max(l - 1.0, 0.0)) : textureLod(shortWaves, uv, l); }
#define WAVE_BIAS(uv, c, b) (c < 2 ? texture(longWaves, vec3(uv, float(c)), b) : texture(shortWaves, uv, b))
const vec2 ROT[3] = vec2[3](vec2(1.0, 0.0), vec2(0.802096, 0.597195), vec2(0.257790, 0.966200));  // cos, sin: tiles lie at odd angles so repeats never line up
vec2 tileUV(vec2 xz, int c) { vec2 r = ROT[c]; return vec2(r.x*xz.x - r.y*xz.y, r.y*xz.x + r.x*xz.y)*nw.tile[c]; }
vec2 unrot(vec2 s, int c) { vec2 r = ROT[c]; return vec2(r.x*s.x + r.y*s.y, -r.y*s.x + r.x*s.y); }
layout(set = 1, binding = 27) uniform sampler2D foamTex;   // r = lace, g = slow noise
layout(set = 1, binding = 25) uniform sampler2D floorLight;       // from water_high_light.comp: the sun through the short waves at 0.25, 0.7, 1.8 and 5 m, 1 = still sea
// The net of light the waves draw on what lies under water: p = the place, dp = its depth (m), L = towards the sun, gx gy = one pixel there (m).
// Mean 1 at every depth, so it moves light around and adds none.
float sunNet(vec3 p, float dp, vec3 L, float gust, vec2 gx, vec2 gy) {
  vec2 h = 0.75*L.xz; h /= sqrt(max(1.0 - dot(h, h), 0.2)); vec2 q = p.xz + h*dp;       // where the light that lands here came in
  vec4 w = waveLod(tileUV(q, 1), 1, 1.0); q -= 0.5*dp*unrot(w.yz, 1)*nw.amp.xy;          // the longer waves sway the whole net
  float d = dp*gust, x = clamp(log2(max(d, 0.01)/0.25)/1.44, 0.0, 3.0);
  // the tile repeats after 3.7 m: slow noise takes another piece of it every few metres, so no repeat can be found
  float k = textureLod(foamTex, q*0.021, 0.0).g*9.0, i = floor(k); vec2 u = tileUV(q, 2), gu = tileUV(gx, 2)*1.5, gv = tileUV(gy, 2)*1.5, o = vec2(0.618, 0.755);
  vec4 n = mix(textureGrad(floorLight, u + i*o, gu, gv), textureGrad(floorLight, u + (i + 1.0)*o, gu, gv), smoothstep(0.3, 0.7, k - i));
  // lines hardly wider than a pixel read as noise: the further off, the calmer (a pixel of 1 cm keeps 80 %, 3 cm 31 %, 10 cm 4 %)
  float px = min(dot(gx, gx), dot(gy, gy)), near = 1.0/(1.0 + 2500.0*px);
  float f = dot(n, max(1.0 - abs(vec4(0.0, 1.0, 2.0, 3.0) - x), 0.0)); f = mix(1.0, f, near*min(d/0.25, 1.0)*exp(-0.3*max(dp - 5.0, 0.0)));
  return min(f, 6.0)*mix(1.0, clamp(1.0 + 12.0*min(dp, 3.0)*w.x*nw.amp.z, 0.5, 2.0), near);        // and are brighter under their crests
}

vec3 rnd3(ivec2 c, int k) {   // pcg3d hash (Jarzynski + Olano 2020)
    uvec3 v = uvec3(ivec3(c, k)) * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return vec3(v >> 8u) / 16777216.0;
}

// Depth of the still water straight below a place on the sea (m), from the picture of the sea floor. The eye looks at a slant, so one look lands further
// out; a second look half way down gives the line, and the line gives the answer. seen = 0: the floor under it is off the picture or behind something.
float stillDepth(vec2 xz, float kmin, out float seen) {
  float lv = scene.waterParam0.x; seen = 0.0; vec3 a = projUV(vec3(xz.x, lv, xz.y)).xyz;
  if (a.z < 0.05 || any(greaterThan(abs(a.xy - 0.5), vec2(0.5)))) return 60.0;
  vec4 f = posAt(a.xy); if (f.w < 0.5) { seen = 1.0; return 60.0; }
  float g0 = f.y - lv; if (g0 > 0.0) { seen = step(distance(f.xz, xz), 0.5 + 8.0*g0); return 0.0; }      // the beach itself lies over it, or something stands in front
  seen = 1.0; if (g0 < -4.0) return -g0;
  a = projUV(vec3(xz.x, lv + 0.5*g0, xz.y)).xyz; f = posAt(clamp(a.xy, vec2(0.001), vec2(0.999))); float g1 = f.y - lv;
  if (f.w < 0.5 || g1 > 0.0) return -g0;
  float k = clamp((g1 - g0)/(0.5*min(g0, -1e-4)), kmin, 0.8); return -g0/(1.0 - k);
}

// One wave of set e that runs up the beach at place p: seconds since it began to break here, how deep it starts, how long it runs, how strong it is here, how long its foam lasts.
struct ShoreWave { float age, depth, run, force, fade; };
ShoreWave shoreWave(vec2 p, float t, int e) {
  vec2 wind = nw.wind.xy;
  float T = e == 0 ? 8.3 : e == 1 ? 11.9 : 16.1, k = t/T - dot(p, wind)/(T*6.2) + 0.43*float(e), n = floor(k), age = (k - n)*T;
  vec3 r = rnd3(ivec2(int(n), e), 77), h = rnd3(ivec2(int(n), e), 131); ShoreWave w;
  w.age = age - 3.0*r.y; w.depth = mix(0.18, 0.66, r.x); w.run = mix(2.4, 3.8, r.z); w.fade = mix(1.6, 3.4, h.z);
  w.force = smoothstep(0.36, 0.62, textureLod(foamTex, p*0.013 + h.xy*7.0, 0.0).g)*(1.0 - smoothstep(T - 2.0, T, age));
  return w;
}
// how far those waves lift the edge of the water (m): up within a second as the front arrives, back down over several
float runUp(vec2 p, float t) {
  float s = 0.0;
  for (int e = 0; e < 3; ++e) { ShoreWave w = shoreWave(p, t, e); float a = w.age - w.run; s = max(s, w.force*mix(0.022, 0.060, (w.depth - 0.18)/0.48)*smoothstep(-1.3, 0.5, a)*exp(-max(a - 0.3, 0.0)/2.0)); }
  return s;
}

vec3 toLin(vec3 c) { return mix(c/12.92, pow((c + 0.055)/1.055, vec3(2.4)), step(0.04045, c)); }
#ifndef NIGHT_LIGHT
#define NIGHT_LIGHT vec3(0.0095, 0.0135, 0.0225)
#endif
struct Light { vec3 L, sun, amb, night; bool moon; };   // towards the sun or the moon, its colour, the light of the whole sky, the least light of a night
Light lightNow(vec3 sunTr, vec3 skyAmb) {               // same atmosphere as sky.frag
  Light l; l.moon = normalize(scene.skyParam0.xyz).y <= 0.0; l.L = normalize(scene.lightDir.xyz);
  l.sun = scene.lightColor.xyz*(l.moon ? vec3(0.0135, 0.0110, 0.0074)*clamp(scene.skyParam1.w*0.5, 0.0, 1.0) : sunTr);
  // a night sea is dark, never black: starlight, and moonlight from the whole sky while the moon is up
  l.night = NIGHT_LIGHT*(0.45 + 0.55*clamp(scene.skyParam1.w*0.5, 0.0, 1.0)*smoothstep(-0.02, 0.25, normalize(scene.skyParam1.xyz).y)); l.amb = max(skyAmb, l.night);
  return l;
}
// The light on what lies under water, depth metres down: c = as the engine lit it, like land. At the edge as it is, from about a metre down with all that the water keeps from it (landAndWet).
// What is brighter than the light on land shines by itself, or a lamp stands over it: that part stays.
vec3 sunk(vec3 c, float depth, vec3 land, vec3 wet) { return c - min(c, land)*(1.0 - wet)*(1.0 - exp(-2.0*max(depth, 0.0))); }
struct Body { vec3 ext, glow, hue; };                   // the creator's colour: hue decides which light the water eats, density how fast; glow = the light it gives back
Body bodyNow(Light l, bool below) {
  vec3 fogC = toLin(scene.waterParam0.yzw); float mx = max(max(fogC.r, fogC.g), max(fogC.b, 1e-4)); Body w; w.hue = fogC/mx;
  float dens = max(scene.waterParam1.x, 0.0); if (below) dens = pow(max(dens, 1e-3), clamp(scene.waterParam4.z > 0.0 ? scene.waterParam4.z : 1.0, 0.0, 10.0));
  w.ext = 0.0202*dens*(0.6 + 5.2*pow(max(1.0 - w.hue, 0.0), vec3(2.5)));
  w.glow = (fogC*1.15 + 0.010*w.hue)*(l.sun*max(l.L.y, 0.06)*0.55 + l.amb*1.3);
  return w;
}
// The eye under water: what is seen through len metres of it. Far things sink into the creator's colour, darker further down; under the sun the net of light shows in the water itself, as shafts.
// shafts = how much of that light shows, 0..1.
vec3 throughWater(vec3 col, vec3 cam, vec3 d, float len, Light l, Body w, float shafts) {
  vec3 T = exp(-w.ext*len); float deep = scene.waterParam0.x - cam.y, shaft = 1.0;
  vec2 h = 0.75*l.L.xz; float hy = sqrt(max(1.0 - dot(h, h), 0.2)); vec3 sun = normalize(vec3(h.x, hy, h.y)); h /= hy;       // where the sun stands, seen from under water
  float to = max(dot(d, sun), 0.0), up = mix(0.55, 1.45, smoothstep(-0.7, 1.0, d.y)) + (l.moon ? 0.0 : 1.1*to*to*to*to);        // water glows most towards the light
  if (nw.misc.y*shafts > 0.0 && !l.moon) {
    float far = min(len, 26.0), sum = 0.0, all = 0.0, e = dot(w.ext, vec3(0.333));
    for (int i = 0; i < 12; ++i) {                                                                                             // the longer waves gather the light into beams
      float a = (float(i) + 0.5)/12.0, t = far*a*a, step = far*a/6.0; vec3 p = cam + d*t; float z = scene.waterParam0.x - p.y; if (z < 0.0) break;
      float n = waveLod(tileUV(p.xz + h*z, 1), 1, 1.0 + clamp(log2(step*length(d.xz - h*d.y)*7.4), 0.0, 4.0)).x*nw.amp.z*2.0/0.024, q = step*exp(-e*t);
      sum += q*(exp(0.9*n) - 1.4)*min(z, 1.0)*exp(-0.08*z); all += q;
    }
    shaft = max(1.0 + nw.misc.y*shafts*sum/max(all, 1e-4)*(0.25 + 1.0*to*to), 0.25);
  }
  return col*T + w.glow*1.4*up*exp(-w.ext*0.7*max(deep - d.y*min(len, 10.0)*0.5, 0.0))*shaft*(1.0 - T);
}
