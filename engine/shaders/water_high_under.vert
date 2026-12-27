#version 450
#extension GL_GOOGLE_include_directive : require
// One triangle over the whole picture, for water_high_under.frag. None at all while the eye is above the water: that is decided here and not
// when the pass is recorded, because the viewer can draw a recorded pass again while the eye goes in or out of the water.
#include "water_high.glsl"
#include "water_air.glsl"
layout(location = 0) out vec2 uv;
layout(location = 1) flat out vec3 sunTr;     // as in water_high.vert
layout(location = 2) flat out vec3 skyAmb;
layout(location = 3) flat out vec3 land;      // the light on level land, and the share of it that reaches what lies under water
layout(location = 4) flat out vec3 wet;
void main() {
  float sunY = normalize(scene.skyParam0.xyz).y; sunTr = exp(-max(atmSunTau(ATM_CAM_ALT, sunY) - atmSunTau(ATM_CAM_ALT, 1.0), vec3(0.0))); skyAmb = textureLod(skyCube, vec3(0.0, 1.0, 0.0), 6.0).rgb;
  landAndWet(lightNow(sunTr, skyAmb), land, wet);
  uv = vec2(float((gl_VertexIndex << 1) & 2), float(gl_VertexIndex & 2)); gl_Position = vec4(uv*2.0 - 1.0, 0.5, 1.0);
  if (scene.cameraPos.y >= scene.waterParam0.x) gl_Position = vec4(2.0, 2.0, 0.5, 1.0);
}
