#version 450
// Diffuse irradiance cube (OpenGirl, written 2026-12-13 from the published math only).
// Stores E(n) / pi = (1/pi) * integral over the hemisphere of L(w) max(0, n.w) dw, i.e. the Lambertian
// outgoing radiance for albedo 1 (a constant sky of radiance L stores exactly L). Estimated by Monte Carlo
// with cosine-weighted directions (pdf = cos(theta) / pi, so every sample has weight 1), using a
// low-discrepancy (radical-inverse base 2) point set. Source mip per sample from the pdf vs the texel solid
// angle: M. Colbert, J. Krivanek, "GPU-Based Importance Sampling", GPU Gems 3 ch. 20 (2007).
// Tangent frame: T. Duff et al., "Building an Orthonormal Basis, Revisited", JCGT 6(1) 2017.
//
// Interface (unchanged): fullscreen pass over one cube face; location 0 in = face texture coordinate in
// [0,1]^2; push block = the face's view-projection (eye at the origin); set 0 binding 0 = source radiance
// cube; location 0 out = RGBA16F (a = 1).

layout(push_constant) uniform Params {
    mat4 faceViewProj;
} u;

layout(set = 0, binding = 0) uniform samplerCube srcCube;

layout(location = 0) in vec2 vUv;
layout(location = 0) out vec4 fragOut;

const float kPi = 3.141592653589793;
const float kTwoPi = 6.283185307179586;
const uint  kDirCount = 1024u;

vec3 texelDirection(vec2 uv) {
    vec4 p = inverse(u.faceViewProj) * vec4(uv * 2.0 - 1.0, 1.0, 1.0);
    return normalize(p.xyz / p.w);
}

void tangentFrame(vec3 n, out vec3 t, out vec3 b) {
    float s = n.z >= 0.0 ? 1.0 : -1.0;
    float a = -1.0 / (s + n.z);
    float c = n.x * n.y * a;
    t = vec3(1.0 + s * n.x * n.x * a, s * c, -s * n.x);
    b = vec3(c, s + n.y * n.y * a, -n.y);
}

vec2 lowDiscrepancyPoint(uint i, uint n) {
    float reversed = float(bitfieldReverse(i)) * 2.3283064365386963e-10; // / 2^32
    return vec2(float(i) / float(n), reversed);
}

void main() {
    vec3 n = texelDirection(vUv);
    vec3 t, b;
    tangentFrame(n, t, b);

    float srcRes = float(textureSize(srcCube, 0).x);
    float texelSolidAngle = 4.0 * kPi / (6.0 * srcRes * srcRes);

    vec3 sum = vec3(0.0);
    for (uint i = 0u; i < kDirCount; ++i) {
        vec2 xi = lowDiscrepancyPoint(i, kDirCount);
        // Cosine-weighted hemisphere direction (Malley's method): r = sqrt(xi.y) on the unit disk.
        float phi = kTwoPi * xi.x;
        float sinT = sqrt(xi.y);
        float cosT = sqrt(max(0.0, 1.0 - xi.y));
        vec3 l = t * (sinT * cos(phi)) + b * (sinT * sin(phi)) + n * cosT;
        float pdf = max(cosT / kPi, 1.0e-6);
        float sampleSolidAngle = 1.0 / (float(kDirCount) * pdf);
        float lod = max(0.5 * log2(sampleSolidAngle / texelSolidAngle) + 1.0, 0.0);
        sum += textureLod(srcCube, l, lod).rgb;
    }
    fragOut = vec4(sum / float(kDirCount), 1.0);
}
