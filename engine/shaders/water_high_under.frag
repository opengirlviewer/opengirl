#version 450
#extension GL_GOOGLE_include_directive : require
// The eye is under water: everything it sees through water, drawn over the whole picture before the surface. The surface then draws itself.
#include "water_high.glsl"
#include "water_own_waves.glsl"
layout(location = 0) in vec2 uv;
layout(location = 1) flat in vec3 sunTr;
layout(location = 2) flat in vec3 skyAmb;
layout(location = 3) flat in vec3 land;       // for sunk()
layout(location = 4) flat in vec3 wet;
layout(location = 0) out vec4 outColor;
void main() {
  vec3 cam = scene.cameraPos.xyz; vec4 s = posAt(uv), h = nw.invVP*vec4(uv*2.0 - 1.0, 0.001, 1.0); vec3 d = normalize(h.xyz/h.w - cam); vec2 gx = dFdx(s.xz), gy = dFdy(s.xz);
  float len = s.w > 0.5 ? distance(s.xyz, cam) : 400.0, dp = s.w > 0.5 ? max(scene.waterParam0.x - s.y, 0.0) : 0.0; if (d.y > 0.001) len = min(len, (scene.waterParam0.x - cam.y)/d.y);
  Light l = lightNow(sunTr, skyAmb); Body w = bodyNow(l, true); vec3 c = textureLod(sceneCopy, uv, 0.0).rgb;
  if (dp > 0.0) {
    c = sunk(c, dp, land, wet);
    if (nw.misc.y > 0.0 && dp < 14.0 && !l.moon) { vec3 sunF = l.sun*max(l.L.y, 0.0)/3.14159265; c *= 1.0 + nw.misc.y*(sunF/(sunF + l.amb*0.9 + 1e-5))*swellShare()*(sunNet(s.xyz, dp, l.L, 1.0, gx, gy) - 1.0); }
    c *= exp(-w.ext*dp*0.5);                             // the light lost on its way down
  }
  outColor = vec4(throughWater(c, cam, d, len, l, w, swellShare()), 1.0);
}
