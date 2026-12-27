#version 450
#extension GL_GOOGLE_include_directive : require
// The High water (Settings > Water quality). It draws over the finished picture and mixes that picture in by itself: clear shallows, dark depths,
// the floor bent by the waves, the scene and the live sky in the mirror. Standard water = water.vert + water.frag.
#include "water_high.glsl"
#include "water_own_waves.glsl"
struct GPULight { vec4 positionAndType; vec4 colorAndIntensity; vec4 params; vec4 spot; };
layout(std430, set = 0, binding = 5) readonly buffer LightBuffer { uint lightCount; uint _p0, _p1, _p2; GPULight lights[]; } lightBuf;
layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) flat in vec3 sunTr;     // sunlight left after the air
layout(location = 2) flat in vec3 skyAmb;    // light of the whole sky
layout(location = 3) flat in vec3 land;       // for sunk()
layout(location = 4) flat in vec3 wet;
layout(location = 5) flat in vec4 edgeFloor[3];   // the sea floor along the lower edge of the picture (water_high.vert), only while the eye is under water
layout(location = 8) flat in float edgeHigh;
layout(location = 9) flat in float moonless;      // the same for the water's own glow
layout(location = 0) out vec4 outColor;
const float PI = 3.14159265;
float gustAt(vec2 xz) { return 1.0 + nw.amp.w*((texture(foamTex, xz*0.0117 + nw.tile.w*(34.0/16384.0)).g + texture(foamTex, xz.yx*0.031 - nw.tile.w*(56.0/16384.0)).g) - 1.0)*2.0; }
// mean slope of the waves inside this pixel, and the mean square of what the pixel can't resolve
vec3 surface(vec2 xz, float gust, float bias) {
  vec2 s = vec2(0.0); float v = 0.0, own = ownShare(), swell = swellShare();   // a region's own wave picture stands in for the two smaller tiles
  float px = length(fwidth(xz)); for (int c = 0; c < (own < 1.0 ? 3 : 1); ++c) {   // a tile finer than the pixel has no slope left, only roughness: read its last mip
    vec4 w = px*nw.tile[c] > 0.30 ? waveLod(vec2(0.5), c, 8.0) : WAVE_BIAS(tileUV(xz, c), c, bias); float g = c == 0 ? swell : gust*(1.0 - own); s += unrot(w.yz, c)*g; v += max(w.w - dot(w.yz, w.yz), 0.0)*g*g; }
  vec3 r = vec3(s*nw.amp.xy, v*0.5*dot(nw.amp.xy, nw.amp.xy)); if (own > 0.0) r += ownWaves(xz)*own; return r;
}
vec2 cs(vec2 q, float b) { return unrot(waveLod(tileUV(q, 1), 1, b).yz, 1)*nw.amp.xy*1.35*swellShare(); }
float mirrorLL(float mu, float fs, float fo) { float a = max(fo - fs*mu, 0.0); return min(1.0, 3.0*a*a); }
float glint(vec3 n, vec3 V, vec3 L, float a2) { vec3 H = normalize(V + L); float nh = max(dot(n, H), 0.0), nl = max(dot(n, L), 0.0), nv = max(dot(n, V), 0.04), q = nh*nh*(a2 - 1.0) + 1.0;
  float f = 0.02 + 0.98*pow(1.0 - max(dot(V, H), 0.0), 5.0); return nl > 0.0 ? min(a2/(PI*q*q)*f/(4.0*max(nv, nl)), 60.0) : 0.0; }
float hash(vec2 p) { return fract(sin(dot(p, vec2(127.1, 311.7)))*43758.5453); }
float noise(vec2 p) { vec2 i = floor(p), f = fract(p); f = f*f*(3.0 - 2.0*f); return mix(mix(hash(i), hash(i + vec2(1, 0)), f.x), mix(hash(i + vec2(0, 1)), hash(i + vec2(1, 1)), f.x), f.y); }
// == Whitecaps (2026-12-21: less foam, more erratic, never a grid). ==
// Each whitecap is its own event: random place, size, heading, birth and life, drawn anew every time it ends. It follows no wave train, no mesh
// corner and no common clock, so there is no pattern to find. A slow gust map decides where they may live, with open water between.
const float FOAM_CHANCE = 0.38;                 // share of the places that hold a whitecap inside a gust: the one "how much foam" number
const vec2  FOAM_GUST   = vec2(0.44, 0.70);     // gust map value where whitecaps start / are at full chance

// x = foam cover 0..1, y = the part of it that is breaking right now. p = place on the sea in metres, t = seconds.
vec2 whitecaps(vec2 p, float t) {
    vec2 wind = nw.wind.xy;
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

// Foam at the shore. Every wave that runs in is one event of its own: its own strength, start depth, delay and stretch of beach. Its front climbs
// the sand the way shallow water does (square root of the depth is even in time) and leaves a sheet of lace that tears open and fades.
// p = place, dv = depth of the still water here (m), steep = slope of the floor, t = seconds. x = cover 0..1, y = the breaking front.
vec2 shoreFoam(vec2 p, float dv, float film, float wall, float t, vec2 slope) {
  if (dv > 0.80 && film > 0.05) return vec2(0.0);
  float rag = texture(foamTex, p*0.071 + 0.37).g - 0.5, fine = texture(foamTex, p.yx*0.31).g - 0.5; vec2 res = vec2(0.0); float web = -1.0;
  for (int e = 0; e < 3; ++e) {
    ShoreWave w = shoreWave(p, t, e); float a = w.age + rag*1.5 + fine*0.45, D = w.depth;       // seconds since this wave began to break here
    if (dv > D || a < 0.0) continue;
    float tau = a - w.run*(1.0 - sqrt(clamp(dv/D, 0.0, 1.0)));                                   // seconds since its front passed this point
    if (tau <= 0.0) continue;
    float place = w.force*(1.0 - smoothstep(D*0.72, D, dv));
    float front = smoothstep(0.0, 0.12, tau)*exp(-tau/0.45), sheet = smoothstep(0.0, 0.12, tau)*exp(-tau/w.fade);
    float c = place*max(front, 0.78*sheet); if (c < 0.02) continue;
    if (web < 0.0) {                                                                             // lace, worked out once: two sizes at odd angles, bent, carried a little by the waves
      vec2 q = p + 0.55*vec2(rag, fine) + slope*0.6; web = max(texture(foamTex, mat2(0.86, 0.51, -0.51, 0.86)*q*0.19).r, 0.94*texture(foamTex, mat2(0.34, -0.94, 0.94, 0.34)*q*0.53).r) + 0.35*fine; }
    res = max(res, vec2(smoothstep(0.0, 1.10, web + 1.5*c - 0.95)*mix(0.55, 1.0, c), front*place));     // thin lace lets the sand through
  }
  // where water touches a pole or a rock: a short piece of foam here and there, never a closed ring
  float edge = (1.0 - smoothstep(0.0, 0.035, film))*wall*smoothstep(0.50, 0.74, texture(foamTex, p*0.17 + vec2(100.0, -70.0)*(t/16384.0)).g)*smoothstep(0.46, 0.62, texture(foamTex, p.yx*2.3 - t*(279.0/16384.0)).g); res.x = max(res.x, edge*0.6);
  return res;
}
void main() {
  vec2 gx = dFdx(fragWorldPos.xz), gy = dFdy(fragWorldPos.xz);
  vec3 cam = scene.cameraPos.xyz, P = fragWorldPos, rel = P - cam; float dist = length(rel); vec3 vw = rel/dist, V = -vw; bool below = cam.y < scene.waterParam0.x;
  float t = nw.tile.w; float gust = clamp(gustAt(P.xz), 0.25, 2.0); vec3 sf = surface(P.xz, gust, below ? 0.7 : -0.4); vec2 S = sf.xy; float var = sf.z + 0.0005, sig = sqrt(var);
  Light li = lightNow(sunTr, skyAmb); vec3 L = li.L, sunC = li.sun, amb = li.amb, nightLight = li.night; bool moonlit = li.moon;
  Body wb = bodyNow(li, below); vec3 ext = wb.ext, body = wb.glow, hue = wb.hue;
  body *= moonless; vec2 uv = projUV(P).xy; vec3 col;
  if (!below) {
    // the sea floor behind this pixel, and how deep the water stands right here; at the edge the film is thin and lies still as glass
    vec4 s0 = posAt(uv); float thick = s0.w > 0.5 ? max(length(s0.xyz) > 0.0 ? distance(s0.xyz, P) : 0.0, 0.0) : 400.0, dv = s0.w > 0.5 ? max(P.y - s0.y, 0.0) : 60.0;
    vec3 fn = cross(dFdx(s0.xyz), dFdy(s0.xyz)); float wall = 1.0 - smoothstep(0.35, 0.60, abs(fn.y)/max(length(fn), 1e-9));   // 1 = what stands behind is upright: a pole, a leg
    float sn, dd = dv;
    if (dv < 1.5) {
      if (wall < 0.5) dd = stillDepth(P.xz, -2.5, sn);
      else { vec2 sd = 0.6*normalize(vec2(-rel.z, rel.x)); dd = max(stillDepth(P.xz + sd, -2.5, sn), stillDepth(P.xz - sd, -2.5, sn)); }   // look past it, on both sides
      dd = max(dd + P.y - scene.waterParam0.x, 0.0);
    }
    float calm = smoothstep(0.0, 0.35, dd);
    S *= mix(0.25, 1.0, calm); var = mix(0.0008, var, calm); sig = sqrt(var);
    // far, low view: only slopes that face the eye can be seen
    vec2 Vh = normalize(V.xz + 1e-6); float tanE = V.y/max(length(V.xz), 1e-4), a = dot(S, Vh), s1 = sig*0.7071; a -= s1*0.95*exp(-0.9*max(tanE, 0.0)/max(s1, 1e-3)); a = min(a, tanE*0.96); S += Vh*(a - dot(S, Vh));
    vec3 n = normalize(vec3(-S.x, 1.0, -S.y)); float mu = clamp(dot(n, V), 0.0, 1.0);
    float F = 0.02 + 0.98*pow(1.0 - mu, 5.0*exp(-2.69*sig))/(1.0 + 22.7*pow(sig, 1.5));
    float fs = scene.waterParam2.x, fo = scene.waterParam2.y; F = clamp(F*clamp((mirrorLL(mu, fs, fo) + 0.08)/(mirrorLL(mu, 0.4, 0.5) + 0.08), 0.0, 3.0), 0.0, 1.0);
    // what is mirrored: live sky, then the scene itself
    vec3 R = reflect(vw, n); if (R.y < 0.0) R.y = -0.6*R.y; R = normalize(R + vec3(0.0, 0.002, 0.0)); float al = sig + scene.waterParam2.w*0.35, lod = clamp(log2(max(al, 1e-4)*150.0), 0.0, 6.5);
    vec3 rad = max(min(textureLod(skyCube, R, lod).rgb, vec3(6.0)), nightLight*(1.0 + 0.8*(1.0 - R.y))); vec4 sr = nw.misc.z > 0.5 && F > 0.035 ? ssr(P, R, al, 1.0) : vec4(0.0); rad = mix(rad, sr.rgb, sr.a);
    // what lies under: bent only by the waves, so still water shows no jump at the edge
    vec3 nb = normalize(vec3(-S.x, 1.0, -S.y)), T0 = refract(vw, vec3(0,1,0), 0.75), T1 = refract(vw, nb, 0.75); float reach = min(dv/max(-T0.y, 0.25), 7.0)*clamp(0.6 + scene.waterParam4.x, 0.0, 1.6);
    vec2 uv2 = uv + projUV(P + T1*reach).xy - projUV(P + T0*reach).xy; uv2 = clamp(uv2, vec2(0.001), vec2(0.999)); vec4 sp = posAt(uv2);
    if (sp.w > 0.5 && (sp.y > scene.waterParam0.x + 0.02 || viewDepth(sp.xyz) < viewDepth(P) - 0.02)) { uv2 = uv; sp = s0; }
    vec3 floorC = textureLod(sceneCopy, uv2, 0.0).rgb; float len = sp.w > 0.5 ? distance(sp.xyz, P) : 400.0, dp = sp.w > 0.5 ? max(scene.waterParam0.x - sp.y, 0.0) : 60.0;
    floorC = sunk(floorC, dp, land, wet);
    if (nw.misc.y > 0.0 && dp > 0.0 && dp < 14.0 && !moonlit) {   // the waves gather the sunlight: only the sun's share of the light moves
      vec3 sunF = sunC*max(L.y, 0.0)/PI; float r = 1.0 + len/dist;
      floorC *= 1.0 + nw.misc.y*(sunF/(sunF + amb*0.9 + 1e-5))*swellShare()*(sunNet(sp.xyz, dp, L, gust, gx*r, gy*r) - 1.0); }
    vec3 Tr = exp(-ext*(len + dp*0.7)); vec3 under = floorC*Tr + body*(1.0 - exp(-ext*(len + 0.4*dp)));
    under += hue*sunC*0.045*pow(max(dot(vw, L), 0.0), 3.0)*smoothstep(0.0, 0.35, dot(S, normalize(L.xz + 1e-5)))*(1.0 - mu);   // light through the crests
    col = mix(under, rad, F);
    float a2 = clamp(var, 0.0009, 0.25); col += sunC*glint(n, V, L, a2)*PI*0.8;
    vec3 lamp = vec3(0.0);
    // a lamp's streak fades out at 1.6 times the radius its maker gave it
    for (uint i = 0u; i < min(lightBuf.lightCount, 16u); ++i) { vec3 d = lightBuf.lights[i].positionAndType.xyz - P; float r2 = dot(d, d), rg = lightBuf.lights[i].params.x*1.6, w = 1.0 - r2/(rg*rg); if (w <= 0.0) continue; vec3 li = lightBuf.lights[i].colorAndIntensity.rgb*1.6*w*w/(r2 + 2.0);   // rgb holds the strength already
      if (lightBuf.lights[i].params.w > 0.0) li *= clamp((dot(-d*inversesqrt(r2), lightBuf.lights[i].spot.xyz) - lightBuf.lights[i].spot.w)*lightBuf.lights[i].params.w, 0.0, 1.0);   // a spotlight: only inside its cone
      col += (1.0 - sr.a)*li*glint(n, V, d*inversesqrt(r2), max(a2, 0.004)); lamp += li*(0.25 + 0.75*max(d.y, 0.0)*inversesqrt(r2)); }
    // foam: waves running up the beach, whitecaps out at sea, no pattern in either
    vec2 wc = nw.misc.x > 0.0 ? whitecaps(P.xz, t)*smoothstep(0.6, 1.6, dv) : vec2(0.0), sh = nw.misc.x > 0.0 ? shoreFoam(P.xz, dd, dv, wall, t, S) : vec2(0.0); float fm = clamp(max(wc.x*0.9, sh.x)*nw.misc.x*swellShare(), 0.0, 1.0);
    // its light: out at sea that of the water, from the sky picture; on the sand that of the land, or it lies there as dark purple lace at sunset (wind.w = 1: as it was)
    // A night without a moon (moonless = 0.3): the land's light is blue, sand hides that, white foam would show it and be the brightest thing in sight. There it is a dim gray, no brighter than pale sand
    vec3 foamLand = mix(land, mix(land, vec3(dot(land, vec3(0.2126, 0.7152, 0.0722))), 0.8)*0.45, (1.0 - moonless)/0.7);
    vec3 foamLit = mix(foamLand, sunC*mix(0.30, 1.0, clamp(L.y, 0.0, 1.0))/PI + amb*0.9, max(smoothstep(0.0, 1.5, dv), nw.wind.w));
    col = mix(col, vec3(0.80)*(foamLit + lamp/PI), fm*0.92);
    col = mix(textureLod(sceneCopy, uv, 0.0).rgb, col, smoothstep(0.0, 0.045, dv));
    vec3 hz = min(textureLod(skyCube, normalize(vec3(vw.x, 0.012, vw.z)), 3.0).rgb, vec3(2.0)); col = mix(col, hz, 1.0 - exp(-dist*0.00022));
  } else {
    vec3 n = -normalize(vec3(-S.x, 1.0, -S.y)); vec3 T = refract(vw, n, 1.333), inner = body*1.4; float F = dot(T, T) > 0.01 ? 0.02 + 0.98*pow(1.0 - max(dot(T, -n), 0.0), 5.0) : 1.0;   // F = how much of a mirror
    vec3 R = reflect(vw, n);
    if (R.y < -0.01 && nw.misc.z > 0.5) {   // past the edge of the window to the sky the surface mirrors the sea floor. Most of that floor is off the picture or behind a
      // ridge, and a search in the picture then breaks into patches: take the floor as the lower edge of the picture shows it, in three wide means (water_high.vert), and open water where no floor is
      float tb = max(P.y - edgeHigh, 0.0)/max(-R.y, 0.02); vec3 a = projUV(P + R*tb).xyz, q = max(1.0 - abs(clamp(a.z > 0.1 ? a.x : uv.x, 0.0, 1.0)*2.0 - vec3(0.0, 1.0, 2.0)), 0.0), Tb = exp(-ext*tb);
      vec4 e = q.x*edgeFloor[0] + q.y*edgeFloor[1] + q.z*edgeFloor[2]; inner = body*1.4*(1.0 - Tb*e.a) + e.rgb*Tb;
      // poles, hulls and rocks standing in the water are mirrored too. Only steep things count: the floor itself is the line above
      vec4 st = vec4(0.0); if (F > 0.1) { ssrMax = min(1.5*max(P.y - edgeHigh, 1.0)/max(-R.y, 0.02), 25.0); st = ssr(P, R, 0.0, -1.0); ssrMax = 1e6; }
      if (st.a > 0.0) { vec2 u0 = projUV(P + R*ssrHit).xy, px = 2.0/vec2(textureSize(sceneDepth, 0)); vec3 q0 = posAt(u0).xyz, nq = cross(posAt(u0 + vec2(px.x, 0.0)).xyz - q0, posAt(u0 + vec2(0.0, px.y)).xyz - q0), Ts = exp(-ext*ssrHit);
        inner = mix(inner, sunk(st.rgb, scene.waterParam0.x - q0.y, land, wet)*exp(-ext*max(scene.waterParam0.x - q0.y, 0.0)*0.5)*Ts + body*1.4*(1.0 - Ts), st.a*smoothstep(0.3, 0.6, 1.0 - abs(nq.y)/max(length(nq), 1e-6))); } }
    if (F < 1.0) { vec3 sky = min(textureLod(skyCube, normalize(T), clamp(log2(sig*110.0), 0.0, 5.0)).rgb, vec3(8.0)); float up = smoothstep(0.08, 0.3, T.y);   // nearly level: the whole horizon in a few pixels at the rim, only dots
      if (up > 0.0) { vec4 sr = ssr(P, normalize(T), 0.0, 1.0); sky = mix(sky, sr.rgb, sr.a*up); }
      vec3 H = normalize(T); sky += sunC*2.2*pow(max(dot(H, L), 0.0), 900.0)*8.0; col = mix(sky, inner, F); } else col = inner;
    col = throughWater(col, cam, vw, dist, li, wb, swellShare());
  }
  outColor = vec4(col, 1.0);
#ifdef WATER_WHITE
  outColor = vec4(50.0);   // lab only: which pixels are water
#endif
}
