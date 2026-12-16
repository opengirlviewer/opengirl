// [FRAMEFIX] probe (lane-MAT 2026-10-17; Envy ruling 20:35): a transformed normal map's bump lighting must turn
// with the map. Ground truth is GEOMETRY, not the formula under test: a flat quad (world x = u, y = -v; T = +x,
// B = +y = image up, N = +z) displaced by a tilted plane h(u', v') = gu*u' + gv*v' defined in the MAP's own UV,
// seen through the engine's real transform packing (uv_transform_matrix.h). The true normal of z = eps*h(A*uv)
// is compared with what the shader does: the map's stored tangent-space normal (green-up: x' = u', y' = -v')
// read through pbrMapFrameAxes (the C++ mirror of pbr_tangent_frame.glsl pbrMapTangentFrame).
//
// Judged: orthogonal transforms (rotations, mirrored repeats, both) = full normal within 1e-5; uniform repeats =
// the xy direction within 1e-4 rad (strength stays as authored by design). Non-uniform rotated repeats are printed
// as INFO (the frame keeps rotation + mirror sign only; ruling scope).
// NEG (planted): the UNFIXED raw frame must FAIL every judged case that is not the identity.
// The probe also locks the GLSL text of the helper against this mirror (PBR_TANGENT_FRAME_GLSL_PATH).
#include "../pbr_tangent_frame.h"
#include "../uv_transform_matrix.h"

#include <cmath>
#include <cstdio>
#include <fstream>
#include <sstream>
#include <string>

namespace {

struct V3 { double x, y, z; };

V3 norm3(V3 v) {
    const double l = std::sqrt(v.x * v.x + v.y * v.y + v.z * v.z);
    return {v.x / l, v.y / l, v.z / l};
}

// The shader's view: stored map normal (green-up) through the map frame (a), then N = normalize(Tm*x + Bm*y + N*z).
V3 shaderNormal(const PbrMapFrameAxes& a, double gu, double gv, double eps) {
    const double tx = -eps * gu, ty = eps * gv, tz = 1.0;   // map tangent-space normal, x' = u', y' = -v'
    // T = (1,0,0), B = (0,1,0), N = (0,0,1): Tm = (tT, tB, 0), Bm = (bT, bB, 0)
    return norm3({a.tT * tx + a.bT * ty, a.tB * tx + a.bB * ty, tz});
}

// Ground truth: z(x, y) = eps * h(A*(u - .5, v - .5) + c), u = x, v = -y; A rows (m[0], m[1]), (m[2], m[3]).
V3 trueNormal(const float m[4], double gu, double gv, double eps) {
    const double dhdu = gu * m[0] + gv * m[2];
    const double dhdv = gu * m[1] + gv * m[3];
    const double dzdx = eps * dhdu, dzdy = -eps * dhdv;
    return norm3({-dzdx, -dzdy, 1.0});
}

double xyAngle(const V3& a, const V3& b) {
    const double la = std::hypot(a.x, a.y), lb = std::hypot(b.x, b.y);
    if (la < 1e-12 || lb < 1e-12) return 0.0;
    double c = (a.x * b.x + a.y * b.y) / (la * lb);
    c = c > 1.0 ? 1.0 : (c < -1.0 ? -1.0 : c);
    return std::acos(c);
}

struct Case { const char* name; float sx, sy, rotDeg; bool khr; int judge; };   // judge 0 = full, 1 = direction, 2 = info

int failures = 0;
void check(bool ok, const char* what) {
    if (!ok) { ++failures; std::printf("CHECK FAIL: %s\n", what); }
}

bool glslLocked(const char* overridePath) {
#ifndef PBR_TANGENT_FRAME_GLSL_PATH
    const char* path = overridePath;
#else
    const char* path = overridePath ? overridePath : PBR_TANGENT_FRAME_GLSL_PATH;
#endif
    if (!path) return false;
    std::ifstream in(path);
    if (!in) { std::printf("GLSL LOCK cannot open %s\n", path); return false; }
    std::stringstream ss; ss << in.rdbuf();
    const std::string s = ss.str();
    const char* need[] = {
        "float det = xform.x * xform.w - xform.y * xform.z;",
        "if (abs(det) < 1.0e-8) return mat3(T, B, N);",
        "float s = det < 0.0 ? -1.0 : 1.0;",
        "vec2 ax = normalize(vec2(xform.w, -xform.z) * s);",
        "vec2 av = normalize(vec2(-xform.y, xform.x) * s);",
        "return mat3(T * ax.x - B * ax.y,",
        "B * av.y - T * av.x,",
    };
    for (const char* n : need)
        if (s.find(n) == std::string::npos) { std::printf("GLSL LOCK missing: %s\n", n); return false; }
    return true;
}

}  // namespace

int main(int argc, char** argv) {
    const char* glslOverride = argc > 1 ? argv[1] : nullptr;   // optional: path to pbr_tangent_frame.glsl
    const double kPi = 3.14159265358979323846;
    const Case cases[] = {
        {"identity",            1.0f,  1.0f,    0.0f, false, 0},
        {"rot90",               1.0f,  1.0f,   90.0f, false, 0},
        {"rot30",               1.0f,  1.0f,   30.0f, false, 0},
        {"rot-135",             1.0f,  1.0f, -135.0f, false, 0},
        {"mirrorU",            -1.0f,  1.0f,    0.0f, false, 0},
        {"mirrorV",             1.0f, -1.0f,    0.0f, false, 0},
        {"mirrorU+rot45",      -1.0f,  1.0f,   45.0f, false, 0},
        {"khr rot30",           1.0f,  1.0f,   30.0f, true,  0},
        {"khr mirrorV+rot60",   1.0f, -1.0f,   60.0f, true,  0},
        {"repeat2 rot60",       2.0f,  2.0f,   60.0f, false, 1},
        {"repeat3 mirrorU rot20", -3.0f, 3.0f, 20.0f, false, 1},
        {"khr repeat4 rot75",   4.0f,  4.0f,   75.0f, true,  1},
        {"INFO nonuniform 2x1 rot30", 2.0f, 1.0f, 30.0f, false, 2},
    };
    const double grads[][2] = {{1.0, 0.0}, {0.0, 1.0}, {0.6, -0.8}, {-0.3, 0.45}};
    const double eps = 0.35;
    const PbrMapFrameAxes unfixed{};   // the raw frame (identity axes) = the planted NEG

    int judged = 0, fixedPass = 0, negJudged = 0, negFail = 0;
    for (const Case& c : cases) {
        float m[4];
        packUvTransformMatrix(c.sx, c.sy, float(c.rotDeg * kPi / 180.0), c.khr, m);
        const PbrMapFrameAxes fixedAxes = pbrMapFrameAxes(m[0], m[1], m[2], m[3]);
        double worstFixed = 0.0, worstNeg = 0.0;
        for (const auto& g : grads) {
            const V3 truth = trueNormal(m, g[0], g[1], eps);
            const V3 fx = shaderNormal(fixedAxes, g[0], g[1], eps);
            const V3 ng = shaderNormal(unfixed, g[0], g[1], eps);
            double ef, en;
            if (c.judge == 0) {
                ef = std::fmax(std::fabs(fx.x - truth.x), std::fmax(std::fabs(fx.y - truth.y), std::fabs(fx.z - truth.z)));
                en = std::fmax(std::fabs(ng.x - truth.x), std::fmax(std::fabs(ng.y - truth.y), std::fabs(ng.z - truth.z)));
            } else {
                ef = xyAngle(fx, truth);
                en = xyAngle(ng, truth);
            }
            worstFixed = std::fmax(worstFixed, ef);
            worstNeg = std::fmax(worstNeg, en);
        }
        const double tol = c.judge == 0 ? 1e-5 : 1e-4;
        const bool isIdentity = c.judge == 0 && c.sx == 1.0f && c.sy == 1.0f && c.rotDeg == 0.0f;
        if (c.judge == 2) {
            std::printf("INFO  %-26s fixed xyAngle=%.4f rad  unfixed=%.4f rad (not judged: rotation+mirror sign only)\n",
                        c.name, worstFixed, worstNeg);
            continue;
        }
        ++judged;
        const bool okFixed = worstFixed <= tol;
        if (okFixed) ++fixedPass;
        const char* negVerdict = "n/a";
        if (!isIdentity) {
            ++negJudged;
            if (worstNeg > tol) { ++negFail; negVerdict = "FAILS (fired)"; } else negVerdict = "PASSES (did NOT fire)";
        }
        std::printf("%-5s %-26s %s err=%.3g (tol %.0e)  NEG unfixed err=%.3g %s\n", okFixed ? "PASS" : "FAIL", c.name,
                    c.judge == 0 ? "full" : "xyDir", worstFixed, tol, worstNeg, negVerdict);
    }

    const bool lock = glslLocked(glslOverride);
    std::printf("GLSL LOCK %s (pbr_tangent_frame.glsl pbrMapTangentFrame == pbrMapFrameAxes)\n", lock ? "OK" : "FAIL");
    check(lock, "GLSL helper text matches the C++ mirror");
    check(fixedPass == judged, "fixed frame matches geometric truth on every judged case");
    check(negJudged > 0 && negFail == negJudged, "planted NEG (unfixed frame) fails every non-identity judged case");
    std::printf("[FRAMEFIX-PROBE] judged=%d fixedPass=%d negJudged=%d negFired=%d glslLock=%d -> %s\n", judged,
                fixedPass, negJudged, negFail, lock ? 1 : 0, failures == 0 ? "PASS" : "FAIL");
    return failures == 0 ? 0 : 1;
}
