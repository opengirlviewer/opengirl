#version 450
#extension GL_GOOGLE_include_directive : require
#include "water_high.glsl"
#include "water_own_waves.glsl"
#include "water_air.glsl"
layout(location = 0) out vec3 fragWorldPos;
layout(location = 1) flat out vec3 sunTr;     // the same for the whole picture: worked out in the corners, not in every pixel
layout(location = 2) flat out vec3 skyAmb;
layout(location = 3) flat out vec3 land;      // the light on level land, and the share of it that reaches what lies under water
layout(location = 4) flat out vec3 wet;
// Only while the eye is under water: the sea floor as the lower edge of the picture shows it, for the mirror in the surface above (most of that floor is off the picture).
// Three wide means along the edge, left, middle, right: its colour times how much of the edge is floor there, and that share; and how high the floor lies.
layout(location = 5) flat out vec4 edgeFloor[3];
layout(location = 8) flat out float edgeHigh;
layout(location = 9) flat out float moonless;   // 1, and 0.3 in a night without a moon, seen from above
void lowerEdge(vec3 ext) {
  vec3 ahead = scene.cameraPos.xyz - 10.0*nw.viewZ.xyz; float ey = projUV(ahead - vec3(0.0, 0.5, 0.0)).y > projUV(ahead).y ? 0.94 : 0.06, found = 0.0; vec3 all = vec3(0.0);
  for (int i = 0; i < 10; ++i) {
    float x = (float(i) + 0.5)/10.0; vec4 b = posAt(vec2(x, ey)); vec3 g = vec3(x) - vec3(0.0, 0.5, 1.0); g = exp(-g*g*12.0); all += g; float deep = scene.waterParam0.x - b.y; if (b.w < 0.5 || deep < 0.0) continue;
    vec4 c = vec4(sunk(textureLod(sceneCopy, vec2(x, ey), 4.0).rgb, deep, land, wet)*exp(-ext*deep*0.5), 1.0); for (int k = 0; k < 3; ++k) edgeFloor[k] += g[k]*c; edgeHigh += b.y; found += 1.0;
  }
  for (int k = 0; k < 3; ++k) edgeFloor[k] /= all[k]; edgeHigh = found > 0.0 ? edgeHigh/found : scene.waterParam0.x - 8.0;
}
const int SEG = 192;   // corners around; water_high.cpp draws the same 299 rings, 10 cm apart at the eye, 3.5 % wider each further out, to 30 km
void main() {
  float sunY = normalize(scene.skyParam0.xyz).y; sunTr = exp(-max(atmSunTau(ATM_CAM_ALT, sunY) - atmSunTau(ATM_CAM_ALT, 1.0), vec3(0.0))); skyAmb = textureLod(skyCube, vec3(0.0, 1.0, 0.0), 6.0).rgb;
  landAndWet(lightNow(sunTr, skyAmb), land, wet);
  // A night without a moon sends nothing down into the water. The land keeps a little light of its own, so that it can be seen; lit by that, the shallows stood out blue beside dark sand.
  // Only from above: a diver still sees the floor.
  moonless = scene.cameraPos.y > scene.waterParam0.x && nw.wind.w < 0.5 ? mix(1.0, 0.3, (1.0 - clamp(normalize(scene.skyParam1.xyz).y*3.0, 0.0, 1.0))*(1.0 - smoothstep(-0.10, 0.02, sunY))) : 1.0; wet *= moonless;
  for (int k = 0; k < 3; ++k) edgeFloor[k] = vec4(0.0); edgeHigh = 0.0; if (scene.cameraPos.y < scene.waterParam0.x + 1.0) lowerEdge(bodyNow(lightNow(sunTr, skyAmb), true).ext);
  int ring = gl_VertexIndex/(SEG + 1); vec2 inPolar = vec2(ring < 30 ? 0.1*float(ring) : 2.9*pow(1.035, float(ring - 29)), float(gl_VertexIndex - ring*(SEG + 1))*(6.28318530718/float(SEG)));
  vec2 xz = scene.cameraPos.xz + inPolar.x*vec2(cos(inPolar.y), sin(inPolar.y));
  float cell = inPolar.x*0.035 + 0.02; float h = 0.0;
  h += swellShare()*waveLod(tileUV(xz, 0), 0, max(log2(cell*256.0*nw.tile.x), 0.0)).x;
  h += (1.0 - ownShare())*waveLod(tileUV(xz, 1), 1, max(log2(cell*256.0*nw.tile.y), 0.0)).x;
  float seen, d = stillDepth(xz, -12.0, seen), calm = seen > 0.5 ? clamp(d/0.9, 0.0, 1.0) : 0.3;      // waves die out toward the beach: only the run-up moves the edge
  fragWorldPos = vec3(xz.x, scene.waterParam0.x + h*nw.amp.z*calm + (inPolar.x < 250.0 ? nw.misc.w*swellShare()*runUp(xz, nw.tile.w) : 0.0), xz.y);
  gl_Position = scene.proj*scene.view*vec4(fragWorldPos, 1.0);
  gl_Position.z = max(gl_Position.z, 1e-7*gl_Position.w);       // past the far plane: keep it, so the sea reaches the horizon
}
