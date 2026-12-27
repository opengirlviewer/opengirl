// A creator's own wave picture (the region's normal_map). Both waters include this; the scene block must stand above it.
// Three layers of the picture make the surface. How big, how fast and how strong each one is, and the bend that keeps the repeats from
// lining up, are the Second Life viewer's (class1/environment/waterV.glsl and waterF.glsl, Copyright (C) 2005-2023 Linden Research, Inc.,
// LGPL 2.1): the pattern then has the size and the drift its maker saw.
layout(set = 0, binding = 12) uniform sampler2D skyPics[3];   // 0 and 1 = the sky's moon and sun, 2 = the wave picture
float ownShare() { return scene.lightDir.w; }              // 0 = the region brings none, our own waves; 1 = the picture makes them; between = on its way
// Second Life counts v from the picture's lower edge; here its top row lies at v = 0.
vec3 ownPic(vec2 uv) { return texture(skyPics[2], vec2(uv.x, -uv.y)).xyz*2.0 - 1.0; }
// Way moved by now. Whole turns in one day of the wave clock (16384 s), so nothing jumps when the clock starts over.
vec2 ownDrift(vec2 perSecond) { return fract(round(perSecond*16384.0)*(scene.waterParam2.z/16384.0)); }
// How rough the picture is, 0..1: a blank one means still water. 1 = as rough as Second Life's standard picture, or more.
// From the mean of the whole picture: its last size, one point. A picture that a prim shows as well may have come packed, with six sizes only: then 16 scattered places of the last one.
float ownRoughness() {
  int last = textureQueryLevels(skyPics[2]) - 1, k = textureSize(skyPics[2], last).x > 1 ? 16 : 1; vec3 m = vec3(0.0);
  for (int i = 0; i < k; ++i) m += textureLod(skyPics[2], vec2(0.5) + float(i)*vec2(0.7548777, 0.5698403), float(last)).xyz;
  m = m*(2.0/float(k)) - 1.0; return clamp(sqrt(max(1.0 - dot(m, m) - 0.004, 0.0)/0.036), 0.0, 1.0);
}
// What such a picture leaves of the High water's own long swell, foam and light on the floor: as much as the picture is rough.
float swellShare() { return ownShare() > 0.0 ? mix(1.0, ownRoughness(), ownShare()) : 1.0; }
// sea = engine x, z (m). Out: tilt of the surface along x and z, and the mean square of the tilt too fine for this pixel.
vec3 ownWaves(vec2 sea) {
  vec2 p = vec2(-sea.y, -sea.x); p.x += (cos(p.x*0.08) + sin(p.y*0.02))*6.0;             // east, north
  vec4 d = scene.waterParam3; vec3 ns = scene.waterParam1.yzw;
  vec3 a = ownPic(p*0.04 + ownDrift(d.xy*0.0275)), b = ownPic(p*vec2(0.45, 0.9) + ownDrift(d.zw*0.065)), c = ownPic(p*vec2(0.1, 0.2) + ownDrift(d.xy*0.05));
  vec3 n = 0.5*a + 0.2*b + 0.3*c, lost = clamp(1.0 - vec3(dot(a, a), dot(b, b), dot(c, c)), 0.0, 0.3);
  vec2 k = min(abs(ns.xy)/max(abs(ns.z), 1e-3), 3.0)/max(2.0*n.z, 0.3);
  vec2 s = clamp(n.xy*k, -1.2, 1.2);
  return vec3(s.y, s.x, dot(lost, vec3(0.25, 0.04, 0.09))*0.5*dot(k, k));
}
