#version 450
// Equirectangular (latitude-longitude) panorama -> one cube face (OpenGirl, written 2026-12-13 from the
// projection's definition only). For the unit direction d through this texel:
//   longitude = atan2(d.z, d.x) in (-pi, pi]   -> u = 0.5 + longitude / (2 pi)
//   latitude  = asin(d.y)       in [-pi/2, pi/2] -> v = 0.5 - latitude / pi   (image row 0 = straight up, +y)
// NOTE: no engine path loads this shader at train tail 1a4c12f0a (only engine/CMakeLists.txt names it); it is
// kept so the shader set and interface stay unchanged.
//
// Interface (unchanged): fullscreen pass over one cube face; location 0 in = face texture coordinate in
// [0,1]^2; push block = the face's view-projection (eye at the origin); set 0 binding 0 = the panorama;
// location 0 out = RGBA (a = 1).

layout(push_constant) uniform Params {
    mat4 faceViewProj;
} u;

layout(set = 0, binding = 0) uniform sampler2D panorama;

layout(location = 0) in vec2 vUv;
layout(location = 0) out vec4 fragOut;

const float kPi = 3.141592653589793;

vec3 texelDirection(vec2 uv) {
    vec4 p = inverse(u.faceViewProj) * vec4(uv * 2.0 - 1.0, 1.0, 1.0);
    return normalize(p.xyz / p.w);
}

void main() {
    vec3 d = texelDirection(vUv);
    float longitude = atan(d.z, d.x);
    float latitude = asin(clamp(d.y, -1.0, 1.0));
    vec2 panoUv = vec2(0.5 + longitude / (2.0 * kPi), 0.5 - latitude / kPi);
    fragOut = vec4(textureLod(panorama, panoUv, 0.0).rgb, 1.0);
}
