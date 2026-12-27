/* worn_normals_test.cpp -- [WORNNRM] (lane-LOOK 2026-12-22) are a worn mesh's normals and tangents where its geometry is?
 *
 * A mesh file stores worn vertices in a squashed, sometimes turned box; the bind shape brings the POSITIONS back. Until this
 * change the normal and the tangent were copied raw. The files (tools/make_worn_normal_fixtures.py) hold one shape in nine
 * boxes. The truth is taken from what the loader itself draws: positions, indices and texture coordinates after the decode.
 *
 *   turn stretch skew mirror            every vertex: normal = the drawn triangle's own normal, tangent = its dP/du, the
 *                                       bitangent the shader builds (cross(N, T) * w) along image-up, all unit length
 *   plain uniform flat crushed nan      no direction may change: normals + tangents bit for bit those of `plain`
 *
 * Run:  worn-normals-selftest <fixture dir> [dump.bin]         exit 0 = PASS; the dump is for worn-normals-hs-selftest
 *       worn-normals-selftest --neg-raw-copy <fixture dir>     OPENGIRL_WORN_NORMALS=0 (the old code): must FAIL, 4 files off
 *       worn-normals-selftest time <dir of *.mesh> [rounds]    the wall time of decoding every worn mesh there; run it once
 *                                                             plain and once with OPENGIRL_WORN_NORMALS=0 */
#include "mesh_decode.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

// Link-only, never called here: the engine library names these three, the files that define them (draw_builder.cpp, avatar_wait.cpp)
// are part of the DLL alone.
extern "C" void lod_cheapmed_emit_final() {}
void avatarWaitAtlasHeld(uint64_t& frame, uint32_t& heldAv) { frame = 0; heldAv = 0; }
void avDemandSetActive(bool) {}

int mesh_asset_is_rigged_impl(const unsigned char* asset, unsigned int len);   /* mesh_decode.cpp (renderer_c_api.cpp declares it the same way) */

namespace {

struct D3 { double x, y, z; };
D3 operator-(D3 a, D3 b) { return { a.x - b.x, a.y - b.y, a.z - b.z }; }
D3 operator*(double s, D3 a) { return { s * a.x, s * a.y, s * a.z }; }
double dot(D3 a, D3 b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
D3 cross(D3 a, D3 b) { return { a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x }; }
D3 unit(D3 a) { return (1.0 / std::sqrt(dot(a, a))) * a; }
D3 of(const float* f) { return { f[0], f[1], f[2] }; }
double degrees(D3 a, D3 b) { return std::acos(std::clamp(dot(unit(a), unit(b)), -1.0, 1.0)) * 57.29577951308232; }

std::vector<unsigned char> readFile(const std::string& p) {
    std::ifstream f(p, std::ios::binary);
    return std::vector<unsigned char>(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}
bool decode(const std::string& p, CpuMesh& m) {
    const std::vector<unsigned char> b = readFile(p);
    return !b.empty() && decode_asset_to_cpu(b.data(), (unsigned)b.size(), LOD_FIRST_AVAILABLE, -1, m) && m.isRigged;
}

struct Off { double normal = 0.0, tangent = 0.0; int hand = 0, length = 0, checked = 0; };   // the worst angles; counts
Off against(const CpuMesh& m) {
    Off o;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        const SkinnedPBRVertex* v[3] = { &m.rigVerts[m.idx[t]], &m.rigVerts[m.idx[t + 1]], &m.rigVerts[m.idx[t + 2]] };
        const D3 e1 = of(v[1]->pos) - of(v[0]->pos), e2 = of(v[2]->pos) - of(v[0]->pos);
        const D3 n = unit(cross(e1, e2));
        const double du1 = (double)v[1]->texCoord[0] - v[0]->texCoord[0], dv1 = (double)v[1]->texCoord[1] - v[0]->texCoord[1];
        const double du2 = (double)v[2]->texCoord[0] - v[0]->texCoord[0], dv2 = (double)v[2]->texCoord[1] - v[0]->texCoord[1];
        const double r = 1.0 / (du1 * dv2 - du2 * dv1);
        const D3 dPdu = r * (dv2 * e1 - dv1 * e2), dPdv = r * (du1 * e2 - du2 * e1);
        for (const SkinnedPBRVertex* w : v) {
            const D3 N = of(w->normal), T = of(w->tangent);
            o.normal = std::max(o.normal, degrees(N, n));
            o.tangent = std::max(o.tangent, degrees(T, dPdu));
            if (!(dot((double)w->tangent[3] * cross(N, T), dPdv) < 0.0)) ++o.hand;      // v grows downwards in the picture
            if (!(std::fabs(dot(N, N) - 1.0) < 1e-5 && std::fabs(dot(T, T) - 1.0) < 1e-5)) ++o.length;
            ++o.checked;
        }
    }
    return o;
}
const char* const kTruth[] = { "turn", "stretch", "skew", "mirror" };
const char* const kKept[]  = { "plain", "uniform", "flat", "crushed", "nan" };

std::vector<float> directions(const CpuMesh& m) {
    std::vector<float> f;
    for (const SkinnedPBRVertex& v : m.rigVerts) { f.insert(f.end(), v.normal, v.normal + 3); f.insert(f.end(), v.tangent, v.tangent + 4); }
    return f;
}

int timeDir(const std::string& dir, int rounds) {
    std::vector<std::vector<unsigned char>> files;
    for (const auto& e : std::filesystem::directory_iterator(dir)) {
        if (e.path().extension() != ".mesh") continue;
        std::vector<unsigned char> b = readFile(e.path().string());
        if (!b.empty() && mesh_asset_is_rigged_impl(b.data(), (unsigned)b.size()) == 1) files.push_back(std::move(b));
    }
    std::vector<double> ms;
    size_t verts = 0, ok = 0;
    for (int r = 0; r < rounds; ++r) {
        verts = ok = 0;
        const auto t0 = std::chrono::steady_clock::now();
        for (const auto& b : files) {
            CpuMesh m;
            if (decode_asset_to_cpu(b.data(), (unsigned)b.size(), LOD_FIRST_AVAILABLE, -1, m)) { ++ok; verts += m.rigVerts.size(); }
        }
        ms.push_back(std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count());
    }
    std::sort(ms.begin(), ms.end());
    if (ms.empty() || ok == 0) { std::printf("WORN-NORMALS time: nothing to decode in %s\n", dir.c_str()); return 1; }
    std::printf("WORN-NORMALS time: %zu worn meshes, %zu vertices, %d rounds: least %.1f ms, middle %.1f ms (convention %08x)\n",
                ok, verts, rounds, ms.front(), ms[ms.size() / 2], mesh_decode_worn_normal_convention());
    return 0;
}

} // namespace

int main(int argc, char** argv) {
    std::vector<const char*> bones;                          // as the viewer does at startup: until it has their names the loader refuses every worn mesh
    for (unsigned i = 0; i < kFgSkeletonCount; ++i) bones.push_back(kFgSkeleton[i].name);
    mesh_decode_set_skeleton_impl(bones.data(), (unsigned)bones.size());
    if (argc >= 3 && std::strcmp(argv[1], "time") == 0) return timeDir(argv[2], argc > 3 ? std::max(1, std::atoi(argv[3])) : 5);
    const bool neg = argc >= 3 && std::strcmp(argv[1], "--neg-raw-copy") == 0;
    if (argc < 2) { std::printf("usage: worn-normals-selftest [--neg-raw-copy|time] <dir> [dump.bin | rounds]\n"); return 2; }
#ifdef _WIN32
    if (neg) _putenv_s("OPENGIRL_WORN_NORMALS", "0");        // before the first decode: the loader reads it once
#else
    if (neg) setenv("OPENGIRL_WORN_NORMALS", "0", 1);
#endif
    const std::string dir = std::string(argv[neg ? 2 : 1]) + "/";
    std::ofstream dump;
    if (!neg && argc > 2) dump.open(argv[2], std::ios::binary);
    const auto put = [&](const CpuMesh& m) {
        if (!dump.is_open()) return;
        const std::vector<float> f = directions(m);
        const uint32_t n = (uint32_t)m.rigVerts.size();
        dump.write(reinterpret_cast<const char*>(&n), 4);
        dump.write(reinterpret_cast<const char*>(f.data()), (std::streamsize)(f.size() * 4));
    };
    int bad = 0, offFiles = 0;
    for (const char* name : kTruth) {
        CpuMesh m;
        if (!decode(dir + name + ".mesh", m)) { std::printf("FAIL %s: not decoded\n", name); ++bad; continue; }
        const Off o = against(m);
        const bool right = o.checked == 24 && o.normal < 0.2 && o.tangent < 0.2 && o.hand == 0 && o.length == 0;
        std::printf("%s %-8s normal off by at most %.3f deg, tangent %.3f deg, bitangent the wrong way %d of %d, length wrong %d\n",
                    right ? "ok  " : "OFF ", name, o.normal, o.tangent, o.hand, o.checked, o.length);
        if (!right) ++offFiles;
        put(m);
    }
    CpuMesh plain;
    if (!decode(dir + "plain.mesh", plain)) { std::printf("FAIL plain: not decoded\n"); return 1; }
    const std::vector<float> want = directions(plain);
    for (const char* name : kKept) {
        CpuMesh m;
        if (!decode(dir + name + ".mesh", m)) { std::printf("FAIL %s: not decoded\n", name); ++bad; continue; }
        const std::vector<float> got = directions(m);
        const bool same = got.size() == want.size() && std::memcmp(got.data(), want.data(), want.size() * 4) == 0;
        std::printf("%s %-8s normals + tangents %s\n", same ? "ok  " : "FAIL", name, same ? "kept bit for bit" : "CHANGED");
        if (!same) ++bad;
        put(m);
    }
    const bool pass = bad == 0 && offFiles == 0;
    std::printf("WORN-NORMALS-SELFTEST %s (files off: %d of 4, kept files changed or unread: %d)\n", pass ? "PASS" : "FAIL", offFiles, bad);
    return pass ? 0 : 1;
}
