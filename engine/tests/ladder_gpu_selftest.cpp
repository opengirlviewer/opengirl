/* ladder_gpu_selftest.cpp -- [lane M GI2 r2 10-10] the builder-GPU service (ladder_gpu.h) against Envy's GI1 review
 * (lanes/lane-M_GI1_REVIEW_2026-10-10.md). Every check prints PASS / FAIL, every negative control FIRED / SILENT:
 *   F1a  Envy's crafted face (float cross product exactly 0 without FMA) routes to the CPU; an ordinary face does not.
 *        NEG: the r1 rule (CPU only for an exactly-zero double normal) sends it to the GPU.
 *   F1b  a face whose vertices round to collinear floats (float normal exactly 0 on every driver) over a coherent,
 *        opposite-facing source: flip_route_cpu takes it. NEG (route off = the face on the GPU): a CERTAIN verdict that
 *        differs from the CPU's double one.
 *   F1c  an all-sliver ball (members' float areas exactly 0, double area > 0): UNCERTAIN. NEG 4 (the rule off): certain + wrong.
 *   F2   close() with jobs queued: every ticket completes (queued ones "service closed"); jobs after close: ok = false at once.
 *   F5   a height-field mesh + a coarser level, both directions: GPU cert in [CPU, CPU + cert_gate_excess] vs a brute-force
 *        double reference (the CPU's definition). NEG 1 (rho x 0.97): below the CPU.
 *   F5b  (r3) points just beyond the tips of needle triangles (tip angle 1e-2 / 1e-3, random rotations): the stored value
 *        (float + cert_margin) never below the exact double distance. NEG 5 (the r2 kernel's plain inside test): below it.
 *   F3   64-item slices (hundreds of submissions) vs adaptive: flip bit-identical, cert within cert_margin.
 *   F7   a cancelled job: ok = false, "cancelled", fast, counted as cancelled, not as a failure.
 *   G7   [lane-QD 10-17j, Envy Q2] the arena is not resident once the work drains: idle = the create-time floor within 6.5 s; a
 *        request_trim with jobs queued waits for the drain (the deferred-trim caveat, printed as measured), then trims at once.
 *   G8   [GQWIT land 12-04, Envy] a mocked device loss: a child calls note_device_lost() (the engine's call at its first -4)
 *        with no engine service, then with a live one on its own device: the "service=none" line, one [LADDER-GPU-LOST] line
 *        per slot, and NO checkpoint text (the PIXCKPT dump is trimmed). NEG: the checker flags the old dump's line.
 * Exit 0 = every check PASS and every NEG FIRED.  Usage: ladder-gpu-selftest [deviceIndex] */
#ifdef _WIN32   /* G2c's NEG child: GetModuleFileNameA + SetErrorMode */
#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif
#include "ladder_gpu.h"
#include "fidelity_raster.h"
#include "mesh_decode.h"   /* [review #2] F6: CpuMesh for ladder_build */
#include "mesh_ladder.h"

#include <algorithm>
#include <atomic>
#include <cctype>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <string>
#include <random>
#include <thread>
#include <vector>

/* [GQWIT land 12-04, link fix] the 35c39e4b3 build (BoxName 07:43) failed to link this test on ONE undefined symbol,
 * lod_cheapmed_emit_final ("referenced by libsl-engine-lib.a(renderer_api.cpp.obj):(Renderer_Shutdown())"): its Renderer_Shutdown calls
 * lod_cheapmed_emit_final (renderer_api.cpp:184/190), which only draw_builder.cpp defines (sl-engine-dll, not the lib);
 * tests/bridge_stubs.cpp has no stub for it. This test never calls Renderer_Shutdown, so the no-op is exact. Same stub as
 * tests/ladder_start_unlocked_selftest.cpp. If bridge_stubs.cpp gains it (the master-wide fix), delete this one in the same
 * commit, or the link sees a duplicate symbol. */
extern "C" void lod_cheapmed_emit_final() {}

namespace lg = ladder_gpu;
namespace fr = fidelity_raster;

namespace {

int g_fail = 0;
/* [PIXOFF 12-10, Envy] both builder-queue switches off in code (kPixelGpu + kBuilderGpu): there is no engine Service, so
 * G2c and G8 have nothing to test. They print [N/A] loudly and are listed at the end; never counted as a pass. With
 * either switch on (a compile-time constant), every gate runs exactly as before. */
constexpr bool kBothOffInCode = !lg::kPixelGpu && !lg::kBuilderGpu;
void check(bool ok, const char* what) {
    std::printf("[%s] %s\n", ok ? "PASS" : "FAIL", what);
    if (!ok) ++g_fail;
}
void negFired(bool fired, const char* what) {
    std::printf("[%s] NEG %s\n", fired ? "FIRED" : "SILENT", what);
    if (!fired) ++g_fail;
}
double msSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}
double maxAbs(const std::vector<double>& v) { double s = 0; for (double x : v) s = std::max(s, std::fabs(x)); return s; }
double faceR(const double* P, const double* Q, const double* R) {
    return 0.5 * std::sqrt(std::max(fr::ptSegDist2(P, Q, Q), std::max(fr::ptSegDist2(Q, R, R), fr::ptSegDist2(R, P, P))));
}
/* r1's rule: only an exactly-zero double normal stayed on the CPU */
bool r1RoutesCpu(const double* P, const double* Q, const double* R) {
    const double u[3] = { Q[0] - P[0], Q[1] - P[1], Q[2] - P[2] }, w[3] = { R[0] - P[0], R[1] - P[1], R[2] - P[2] };
    const double n[3] = { u[1] * w[2] - u[2] * w[1], u[2] * w[0] - u[0] * w[2], u[0] * w[1] - u[1] * w[0] };
    return !(std::sqrt(n[0] * n[0] + n[1] * n[1] + n[2] * n[2]) > 0.0);
}

struct FlipCase { std::vector<double> v; std::vector<int> srcT, q; std::vector<double> r; };
lg::FlipIn flipIn(const FlipCase& c) {
    lg::FlipIn in;
    in.v = c.v.data(); in.nV = (uint32_t)(c.v.size() / 3); in.srcT = c.srcT.data(); in.nSrcT = (uint32_t)(c.srcT.size() / 3);
    in.q = c.q.data(); in.r = c.r.data(); in.nQ = (uint32_t)c.r.size();
    return in;
}
std::shared_ptr<lg::FlipOut> flipRun(lg::Service* s, const FlipCase& c) {
    lg::FlipTicket t = lg::flip_async(s, flipIn(c));
    if (t.done.wait_for(std::chrono::seconds(60)) != std::future_status::ready) { std::printf("[FAIL] flip job hung (60 s)\n"); std::exit(3); }
    return t.out;
}

/* a height field on [0,1]^2 (n x n vertices) and the level = the same field's every-other-vertex triangulation */
struct Mesh { std::vector<double> v; std::vector<int> src, lvl; std::vector<uint8_t> nsLS, nsSL; };
Mesh heightField(int n) {
    Mesh m;
    for (int y = 0; y < n; ++y)
        for (int x = 0; x < n; ++x) {
            const double fx = (double)x / (n - 1), fy = (double)y / (n - 1);
            m.v.insert(m.v.end(), { fx, fy, 0.08 * std::sin(7.0 * fx) * std::cos(5.0 * fy) + 0.02 * fx * fy });
        }
    auto grid = [&](int step, std::vector<int>& T) {
        for (int y = 0; y + step < n; y += step)
            for (int x = 0; x + step < n; x += step) {
                const int a = y * n + x, b = a + step, c = a + step * n, d = c + step;
                T.insert(T.end(), { a, b, d, a, d, c });
            }
    };
    grid(1, m.src);
    grid(2, m.lvl);
    m.nsLS.assign(m.lvl.size() / 3, 2);
    m.nsSL.assign(m.src.size() / 3, 2);
    return m;
}
/* the CPU's certificate, brute force in double: max over A's lattice points of (distance to B + rho) */
double cpuCert(const std::vector<double>& v, const std::vector<int>& A, const std::vector<uint8_t>& ns, const std::vector<int>& B) {
    double cert = 0.0;
    for (size_t f = 0; f < A.size() / 3; ++f) {
        const double* a = &v[3 * (size_t)A[3 * f]]; const double* b = &v[3 * (size_t)A[3 * f + 1]]; const double* c = &v[3 * (size_t)A[3 * f + 2]];
        const double edge = std::sqrt(std::max(fr::ptSegDist2(a, b, b), std::max(fr::ptSegDist2(b, c, c), fr::ptSegDist2(c, a, a))));
        const int n = ns[f];
        const double rho = (edge / (double)n) / std::sqrt(3.0);
        for (int i = 0; i <= n; ++i)
            for (int j = 0; j <= n - i; ++j) {
                const int k = n - i - j;
                double p[3];
                for (int e = 0; e < 3; ++e) p[e] = (a[e] * i + b[e] * j + c[e] * k) / (double)n;
                double best = 1e300;
                for (size_t g = 0; g < B.size() / 3; ++g)
                    best = std::min(best, fr::ptTriDist2(p, &v[3 * (size_t)B[3 * g]], &v[3 * (size_t)B[3 * g + 1]], &v[3 * (size_t)B[3 * g + 2]]));
                cert = std::max(cert, std::sqrt(best) + rho);
            }
    }
    return cert;
}
lg::CertIn certIn(const Mesh& m) {
    lg::CertIn ci;
    ci.v = m.v.data(); ci.nV = (uint32_t)(m.v.size() / 3); ci.srcT = m.src.data(); ci.nSrcT = (uint32_t)(m.src.size() / 3);
    lg::CertLevel cl; cl.t = m.lvl.data(); cl.nT = (uint32_t)(m.lvl.size() / 3); cl.nsLS = m.nsLS.data(); cl.nsSL = m.nsSL.data();
    ci.levels.push_back(cl);
    return ci;
}
std::shared_ptr<lg::CertOut> certRun(lg::Service* s, const Mesh& m) {
    lg::CertTicket t = lg::cert_async(s, certIn(m));
    if (t.done.wait_for(std::chrono::seconds(60)) != std::future_status::ready) { std::printf("[FAIL] cert job hung (60 s)\n"); std::exit(3); }
    return t.out;
}

}  // namespace

int main(int argc, char** argv) {
    std::setvbuf(stdout, nullptr, _IONBF, 0);   /* a crash keeps every line printed before it (OPEN 1 b9 lost G2b..G2c) */
    if (argc > 1 && std::strcmp(argv[1], "--g8-lost-child") == 0) {   /* G8: the mocked loss runs here; the parent reads the text */
        lg::note_device_lost();   /* (i) no engine service published yet */
        VkInstance inst = VK_NULL_HANDLE; VkDevice dev = VK_NULL_HANDLE; VkQueue q = VK_NULL_HANDLE;
        VkApplicationInfo app{ VK_STRUCTURE_TYPE_APPLICATION_INFO }; app.apiVersion = VK_API_VERSION_1_2;
        VkInstanceCreateInfo ic{ VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO }; ic.pApplicationInfo = &app;
        if (vkCreateInstance(&ic, nullptr, &inst) != VK_SUCCESS) { std::printf("g8-child: no instance\n"); return 7; }
        uint32_t n = 0; vkEnumeratePhysicalDevices(inst, &n, nullptr);
        std::vector<VkPhysicalDevice> pds(n); if (n) vkEnumeratePhysicalDevices(inst, &n, pds.data());
        int pick = argc > 2 ? std::atoi(argv[2]) : -1;   /* as create_standalone: the index, else the first discrete GPU */
        for (uint32_t i = 0; pick < 0 && i < n; ++i) {
            VkPhysicalDeviceProperties p; vkGetPhysicalDeviceProperties(pds[i], &p);
            if (p.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) pick = (int)i;
        }
        if (pick < 0) pick = 0;
        if (pick >= (int)n) { std::printf("g8-child: no device\n"); vkDestroyInstance(inst, nullptr); return 7; }
        const VkPhysicalDevice pd = pds[(size_t)pick];
        uint32_t nf = 0; vkGetPhysicalDeviceQueueFamilyProperties(pd, &nf, nullptr);
        std::vector<VkQueueFamilyProperties> fams(nf); vkGetPhysicalDeviceQueueFamilyProperties(pd, &nf, fams.data());
        uint32_t fam = 0; while (fam < nf && !(fams[fam].queueFlags & VK_QUEUE_COMPUTE_BIT)) ++fam;
        if (fam == nf) { std::printf("g8-child: no compute queue\n"); vkDestroyInstance(inst, nullptr); return 7; }
        float prio = 1;
        VkDeviceQueueCreateInfo qi{ VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO }; qi.queueFamilyIndex = fam; qi.queueCount = 1; qi.pQueuePriorities = &prio;
        VkDeviceCreateInfo dc{ VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO }; dc.queueCreateInfoCount = 1; dc.pQueueCreateInfos = &qi;
        if (vkCreateDevice(pd, &dc, nullptr, &dev) != VK_SUCCESS) { std::printf("g8-child: no device\n"); vkDestroyInstance(inst, nullptr); return 7; }
        vkGetDeviceQueue(dev, fam, 0, &q);
        lg::engine_publish(pd, dev, fam, q, "");
        /* [G8 fix, BoxName 07:56] engine_service() is the cert / flip user's accessor: with kBuilderGpu=false (off in code) it is
         * null while the ONE engine Service is live for the pixel screen ([LADDER-PIXGPU] ON), and note_device_lost() walks that
         * Service's slots either way. Both accessors return the same Service (engineServiceDecide), so take whichever is on. */
        lg::Service* es = lg::engine_service();
        if (!es) es = lg::engine_pixel_service();
        std::printf("g8-child: engine service %s slots=%d\n", es ? "ON" : "OFF", es ? lg::slot_count(es) : 0);
        lg::note_device_lost();   /* (ii) a live engine service: one line per slot */
        lg::engine_close();
        vkDestroyDevice(dev, nullptr); vkDestroyInstance(inst, nullptr);
        return es ? 0 : 8;
    }
    if (argc > 1 && std::strcmp(argv[1], "--g2c-neg-child") == 0) {   /* G2c's NEG: the guard is off (env), so this must die */
#ifdef _WIN32
        SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);   /* no WER dialog: the parent reads the exit code */
#endif
        lg::test_disable_null_guard(true);   /* test-only setter: no env var can turn the guard off */
        lg::engine_publish(VK_NULL_HANDLE, VK_NULL_HANDLE, 0, reinterpret_cast<VkQueue>(std::uintptr_t(1)), "");
        const bool off = lg::engine_service() == nullptr;
        lg::engine_close();
        std::printf("g2c-neg-child: survived, engine_service() %s\n", off ? "= nullptr (the guard was NOT off)" : "!= nullptr");
        return off ? 0 : 6;
    }
    const int devIndex = argc > 1 ? std::atoi(argv[1]) : -1;
    std::string why;
    lg::Service* s = lg::create_standalone(nullptr, devIndex, &why);
    if (!s) { std::printf("[FAIL] create_standalone: %s\n", why.c_str()); return 2; }
    std::printf("device: %s\n", lg::device_name(s));
    /* G7: the service's own allocations at create (the flip kernel's 16 B dummy binding, freed at destroy) = the arena floor */
    const lg::Totals arenaFloor = lg::totals(s);

    /* ---- F1a ---- */
    {
        const double s14 = std::ldexp(1.0, -14);
        const double A[3] = { 0, 0, 0 }, B[3] = { 4097 * s14, 4096 * s14, 0 }, C[3] = { 4098 * s14, 4097 * s14, 0 };
        volatile float bx = (float)B[0], by = (float)B[1], cx = (float)C[0], cy = (float)C[1];
        volatile float p1 = bx * cy, p2 = by * cx;
        const float zf = p1 - p2;
        const double zd = B[0] * C[1] - B[1] * C[0];
        std::printf("F1a crafted face: double normal z = %.4g, float normal z without FMA = %.4g\n", zd, (double)zf);
        check(zd > 0.0 && zf == 0.0f, "F1a the crafted face: float normal exactly 0 without FMA, double normal non-zero");
        check(lg::flip_route_cpu(A, B, C, 4098 * s14), "F1a flip_route_cpu takes the crafted face (the CPU decides it)");
        negFired(!r1RoutesCpu(A, B, C), "F1a the r1 rule sends the crafted face to the GPU");
        const double P[3] = { 0, 0, 0 }, Q[3] = { 1, 0, 0 }, R[3] = { 0, 1, 0 };
        check(!lg::flip_route_cpu(P, Q, R, 1.0), "F1a an ordinary face stays on the GPU");
    }
    /* ---- F1b ---- */
    {
        const double d = std::ldexp(1.0, -30);
        FlipCase c;
        c.v = { 0, 0, 0, 1, 1, 0, 2, 2 + d, 0, -5, -5, -0.01, -5, 15, -0.01, 15, -5, -0.01 };
        c.srcT = { 3, 4, 5 };   /* normal -z, 0.01 below the face's centroid (1, 1) and covering it: the only member, coherent */
        c.q = { 0, 1, 2 };      /* double normal (0, 0, d): +z, so the CPU's verdict is a flip */
        c.r = { faceR(&c.v[0], &c.v[3], &c.v[6]) };
        const bool cpuFlip = true;
        check((float)(2 + d) == 2.0f && d > 0.0, "F1b the face's vertices round to collinear floats (float normal 0 on every driver)");
        check(lg::flip_route_cpu(&c.v[0], &c.v[3], &c.v[6], maxAbs(c.v)), "F1b flip_route_cpu takes it");
        const auto o = flipRun(s, c);
        check(o->ok, "F1b the GPU job ran");
        std::printf("F1b route off: GPU res = %u (bit 0 verdict, bit 1 UNCERTAIN), CPU verdict = %d\n", o->ok ? (unsigned)o->res[0] : 99u, cpuFlip ? 1 : 0);
        negFired(o->ok && !(o->res[0] & 2u) && (o->res[0] & 1u) != (cpuFlip ? 1u : 0u),
                 "F1b route off: the GPU's verdict is CERTAIN and differs from the CPU's (the hazard the route removes)");
    }
    /* ---- F1c ---- */
    {
        const double d = std::ldexp(1.0, -30);
        FlipCase c;
        c.v = { -1, -1, 0, -1, 1, 0, 1, -1, 0, -2, -2, 0, -1, -1, 0, 2, 2 + d, 0 };
        c.srcT = { 3, 4, 5 };   /* a sliver through the ball's centre: float-collinear (area 0), double normal +z */
        c.q = { 0, 1, 2 };      /* an ordinary face, normal -z: the CPU's verdict is a flip (the sliver is coherent, opposite) */
        c.r = { faceR(&c.v[0], &c.v[3], &c.v[6]) };
        const auto o = flipRun(s, c);
        std::printf("F1c GPU res = %u sliverBalls = %u\n", o->ok ? (unsigned)o->res[0] : 99u, o->sliverBalls);
        check(o->ok && (o->res[0] & 2u) && o->sliverBalls == 1, "F1c the all-sliver ball is UNCERTAIN (the CPU's double code decides it)");
        lg::set_neg(s, 4);
        const auto on = flipRun(s, c);
        lg::set_neg(s, 0);
        negFired(on->ok && !(on->res[0] & 2u) && (on->res[0] & 1u) != 1u, "F1c rule off (NEG 4): certain and differs from the CPU's flip");
    }
    /* ---- F5 + F3 + F7 on a height field ---- */
    const Mesh m = heightField(41);
    const double scale = maxAbs(m.v), margin = lg::cert_margin(scale, 0.0);
    const double cLS = cpuCert(m.v, m.lvl, m.nsLS, m.src), cSL = cpuCert(m.v, m.src, m.nsSL, m.lvl);
    std::printf("mesh: %zu src tris, %zu level tris, scale %.6g, cert_margin %.4g (= %.2f x 1e-6 scale); CPU cert LS %.9g SL %.9g\n",
                m.src.size() / 3, m.lvl.size() / 3, scale, margin, margin / (1e-6 * scale), cLS, cSL);
    {
        const auto o = certRun(s, m);
        check(o->ok, "F5 cert job ran");
        if (o->ok) {
            std::printf("F5 GPU LS %.9g (%+.3g) SL %.9g (%+.3g), submits %u\n", o->dLS[0], o->dLS[0] - cLS, o->dSL[0], o->dSL[0] - cSL, o->submits);
            check(o->dLS[0] >= cLS && o->dLS[0] <= cLS + lg::cert_gate_excess(scale, o->dLS[0]) && o->dSL[0] >= cSL &&
                  o->dSL[0] <= cSL + lg::cert_gate_excess(scale, o->dSL[0]), "F5 GPU certs in [CPU, CPU + cert_gate_excess], both directions");
        }
        lg::set_neg(s, 1);
        const auto on = certRun(s, m);
        lg::set_neg(s, 0);
        negFired(on->ok && (on->dLS[0] < cLS || on->dSL[0] < cSL), "F5 NEG 1 (rho x 0.97): a cert below the CPU's");

        lg::set_max_slice(s, 64);
        const auto os = certRun(s, m);
        FlipCase fc;
        fc.v = m.v; fc.srcT = m.src; fc.q = m.lvl;
        for (size_t f = 0; f < m.lvl.size() / 3; ++f) fc.r.push_back(faceR(&m.v[3 * (size_t)m.lvl[3 * f]], &m.v[3 * (size_t)m.lvl[3 * f + 1]], &m.v[3 * (size_t)m.lvl[3 * f + 2]]));
        const auto fs = flipRun(s, fc);
        lg::set_max_slice(s, 0);
        const auto fa = flipRun(s, fc);
        std::printf("F3 sliced: cert %u submits, flip %u submits; adaptive flip %u submits; sliced LS %.9g SL %.9g\n", os->submits, fs->submits, fa->submits,
                    os->ok ? os->dLS[0] : -1.0, os->ok ? os->dSL[0] : -1.0);
        check(os->ok && o->ok && os->submits > 100 && std::fabs(os->dLS[0] - o->dLS[0]) <= margin && std::fabs(os->dSL[0] - o->dSL[0]) <= margin,
              "F3 cert in 64-point slices (> 100 submissions) within cert_margin of the adaptive run");
        std::printf("F3 cert sliced vs adaptive bitwise: %s\n", os->ok && o->ok && os->dLS[0] == o->dLS[0] && os->dSL[0] == o->dSL[0] ? "equal" : "differs (within the margin)");
        check(fs->ok && fa->ok && fs->submits > 1 && fs->res == fa->res, "F3 flip in 64-query slices bit-identical to the adaptive run");

        const lg::Totals t0 = lg::totals(s);
        lg::set_max_slice(s, 64);
        const auto tk0 = std::chrono::steady_clock::now();
        lg::CertTicket tc = lg::cert_async(s, certIn(m));
        tc.out->cancel = true;
        const bool fast = tc.done.wait_for(std::chrono::seconds(1)) == std::future_status::ready;
        const double ms = msSince(tk0);
        lg::set_max_slice(s, 0);
        const lg::Totals t1 = lg::totals(s);
        std::printf("F7 cancelled job: ready in %.1f ms, ok=%d why=%s\n", ms, (int)tc.out->ok, tc.out->why.c_str());
        check(fast && !tc.out->ok && tc.out->why == "cancelled" && t1.cancelled == t0.cancelled + 1 && t1.failures == t0.failures,
              "F7 a cancelled job: ok = false, 'cancelled', < 1 s, counted as cancelled, not a failure");

        /* ---- G2a [GI2 r4]: device_wait_idle (the engine's vkDeviceWaitIdle, under the queue leaf lock) in a tight loop on
         * another thread while sliced jobs submit: no hang, every idle VK_SUCCESS, results bit-identical to the unsliced runs ---- */
        std::atomic<bool> stopIdle{ false };
        std::atomic<uint32_t> idles{ 0 }, idleBad{ 0 };
        std::thread idler([&] {
            const VkDevice dev = lg::device_handle(s);
            while (!stopIdle.load()) { if (lg::device_wait_idle(dev) == VK_SUCCESS) ++idles; else ++idleBad; }
        });
        lg::set_max_slice(s, 64);
        const auto ws = certRun(s, m);
        const auto wf = flipRun(s, fc);
        lg::set_max_slice(s, 0);
        stopIdle = true;
        idler.join();
        std::printf("G2a device_wait_idle x %u during %u + %u sliced submissions (bad %u)\n", idles.load(), ws->submits, wf->submits, idleBad.load());
        check(ws->ok && wf->ok && idles.load() > 0 && idleBad.load() == 0 && ws->dLS[0] == os->dLS[0] && ws->dSL[0] == os->dSL[0] && wf->res == fs->res,
              "G2a device_wait_idle against live sliced jobs: no hang, all VK_SUCCESS, results bit-identical to the same slicing without it");
    }
    /* ---- G2b [GI2 r4, G2 item 2]: the engine slot published without a private queue: OFF, the CPU path, counted ---- */
    {
        const uint64_t c0 = lg::engine_cpu_routed();
        lg::engine_publish(VK_NULL_HANDLE, VK_NULL_HANDLE, 0, VK_NULL_HANDLE, "selftest: no private compute queue");
        const bool n1 = lg::engine_service() == nullptr, n2 = lg::engine_service() == nullptr;
        const uint64_t c1 = lg::engine_cpu_routed();
        lg::engine_close();
        check(n1 && n2 && c1 == c0 + 2, "G2b no private queue: engine_service() = nullptr on every call (the CPU path), counted per call");
    }
    /* ---- G2c [PLANB lane-OP 10-15; null-handle guard, OPEN 1 b9]: a slot published WITH a (dummy) queue but null pd / device
     * is OFF at the DEFAULT switches: engineServiceDecide's null-handle guard, never a dereference. b9 had no guard and died
     * here (0xC0000005 in vulkan-1.dll): since HYB3 the pixel screen (kPixelGpu) uses the slot even with kBuilderGpu=false.
     * NEG: a child run of this exe with the guard off (lg::test_disable_null_guard, test-only; no env var reaches it) must
     * die or fail loudly. ---- */
    if (kBothOffInCode)
        std::printf("[N/A] G2c both-off: kPixelGpu=false + kBuilderGpu=false in code; engineServiceDecide returns OFF before "
                    "the null-handle guard (the PLANB early return), so the guard and its NEG child are not reachable\n");
    else
    {
        const uint64_t c0 = lg::engine_cpu_routed();
        lg::engine_publish(VK_NULL_HANDLE, VK_NULL_HANDLE, 0, reinterpret_cast<VkQueue>(std::uintptr_t(1)), "");
        const bool n1 = lg::engine_service() == nullptr;
        const uint64_t c1 = lg::engine_cpu_routed();
        lg::engine_close();
        check(n1 && c1 == c0 + 1, "G2c null pd / device with a queue published: engine_service() = nullptr (the guard, the CPU path)");
        int rc = -1;
#ifdef _WIN32
        char self[MAX_PATH] = {};
        if (GetModuleFileNameA(nullptr, self, MAX_PATH) > 0) {
            const std::string cmd = std::string("\"\"") + self + "\" --g2c-neg-child\"";
            rc = std::system(cmd.c_str());
        }
#endif
        std::printf("G2c NEG child (guard off): rc %d%s\n", rc, rc == (int)0xC0000005u ? " = 0xC0000005 (the b9 access violation)" : "");
        negFired(rc != 0 && rc != -1, "G2c guard off (child): the null handles are dereferenced, the child dies or fails loudly");
    }
    /* ---- F5b: needle tips (r3: the kernel's inside test carries a tolerance; NEG 5 = the plain r2 test) ---- */
    {
        std::mt19937 rng(7);
        std::uniform_real_distribution<double> u01(0.0, 1.0);
        std::normal_distribution<double> g01(0.0, 1.0);
        auto f32 = [](double x) { return (double)(float)x; };
        int jobs = 0, low = 0, lowNeg = 0, failed = 0;
        double worst = 0.0, worstNeg = 0.0;   /* largest (exact - stored), in ulp(scale) */
        for (double alpha : { 1e-2, 1e-3 })
            for (int trial = 0; trial < 150; ++trial) {
                double q[4], qn = 0.0;
                for (double& x : q) { x = g01(rng); qn += x * x; }
                qn = std::sqrt(qn);
                for (double& x : q) x /= qn;
                const double w = q[0], x = q[1], y = q[2], z = q[3];
                const double R[9] = { 1 - 2 * (y * y + z * z), 2 * (x * y - w * z), 2 * (x * z + w * y),
                                      2 * (x * y + w * z), 1 - 2 * (x * x + z * z), 2 * (y * z - w * x),
                                      2 * (x * z - w * y), 2 * (y * z + w * x), 1 - 2 * (x * x + y * y) };
                double off[3];
                for (double& o3 : off) o3 = -0.3 + 0.6 * u01(rng);
                auto place = [&](double lx, double ly, double lz, std::vector<double>& v) {
                    for (int e = 0; e < 3; ++e) v.push_back(f32(R[3 * e] * lx + R[3 * e + 1] * ly + R[3 * e + 2] * lz + off[e]));
                };
                std::vector<double> v;
                const double L = 1.0, wd = L * alpha;
                place(0, 0, 0, v); place(L, -wd / 2, 0, v); place(L, wd / 2, 0, v);   /* the needle: tip at vertex 0 */
                std::vector<int> src = { 0, 1, 2 };
                const int nPts = 12;
                std::vector<std::vector<int>> lt(nPts);
                std::vector<uint8_t> one(1, 1);
                for (int k = 0; k < nPts; ++k) {   /* a point just beyond the tip, as a degenerate level triangle (rho = 0) */
                    const double t = u01(rng) * 12 * 6e-8 * L / alpha, yy = (2 * u01(rng) - 1) * t * alpha;
                    const double hh = u01(rng) < 0.5 ? 0.0 : (2 * u01(rng) - 1) * t;
                    const int b = (int)(v.size() / 3);
                    for (int c = 0; c < 3; ++c) place(-t, yy, hh, v);
                    lt[k] = { b, b + 1, b + 2 };
                }
                lg::CertIn ci;
                ci.v = v.data(); ci.nV = (uint32_t)(v.size() / 3); ci.srcT = src.data(); ci.nSrcT = 1;
                for (int k = 0; k < nPts; ++k) {
                    lg::CertLevel cl; cl.t = lt[k].data(); cl.nT = 1; cl.nsLS = one.data(); cl.nsSL = one.data();
                    ci.levels.push_back(cl);
                }
                const double sc = maxAbs(v), U = std::ldexp(1.0, std::ilogb(sc) - 23);
                for (int pass = 0; pass < 2; ++pass) {
                    lg::set_neg(s, pass == 0 ? 0 : 5);
                    lg::CertTicket tk = lg::cert_async(s, ci);
                    if (tk.done.wait_for(std::chrono::seconds(60)) != std::future_status::ready) { std::printf("[FAIL] F5b job hung\n"); std::exit(3); }
                    if (!tk.out->ok) { ++failed; continue; }
                    ++jobs;
                    for (int k = 0; k < nPts; ++k) {
                        const double* pp = &v[3 * (size_t)lt[k][0]];
                        const double exact = std::sqrt(fr::ptTriDist2(pp, &v[0], &v[3], &v[6]));
                        const double under = (exact - tk.out->dLS[(size_t)k]) / U;
                        if (pass == 0) { worst = std::max(worst, under); if (under > 0) ++low; }
                        else { worstNeg = std::max(worstNeg, under); if (under > 0) ++lowNeg; }
                    }
                }
                lg::set_neg(s, 0);
            }
        std::printf("F5b needles: %d jobs (%d failed); stored below exact: %d points (worst %.2f U); NEG 5: %d points (worst %.1f U)\n",
                    jobs, failed, low, worst, lowNeg, worstNeg);
        check(failed == 0 && jobs == 600 && low == 0, "F5b points beyond needle tips: stored cert never below the exact distance");
        negFired(lowNeg > 0, "F5b NEG 5 (the plain inside test): a stored cert below the exact distance beyond a needle tip");
    }
    /* ---- F2 ---- */
    {
        lg::Service* s2 = lg::create_standalone(nullptr, devIndex, &why);
        check(s2 != nullptr, "F2 a second standalone service");
        if (s2) {
            lg::set_max_slice(s2, 64);   /* long jobs: some are still queued when close() runs */
            std::vector<lg::CertTicket> q;
            for (int i = 0; i < 8; ++i) q.push_back(lg::cert_async(s2, certIn(m)));
            lg::close(s2);
            int ready = 0, closedN = 0, okN = 0;
            for (lg::CertTicket& t : q) {
                if (t.done.wait_for(std::chrono::seconds(0)) == std::future_status::ready) ++ready;
                if (t.out->why == "service closed") ++closedN;
                if (t.out->ok) ++okN;
            }
            std::printf("F2 close with 8 jobs queued: %d ready at return, %d failed 'service closed', %d ran\n", ready, closedN, okN);
            check(ready == 8 && closedN >= 1 && closedN + okN == 8, "F2 close(): every ticket complete, queued ones failed without running");
            const auto ta = std::chrono::steady_clock::now();
            lg::CertTicket tc = lg::cert_async(s2, certIn(m));
            FlipCase fc1;
            fc1.v = m.v; fc1.srcT = m.src; fc1.q = { m.lvl[0], m.lvl[1], m.lvl[2] }; fc1.r = { 0.01 };
            lg::FlipTicket tf = lg::flip_async(s2, flipIn(fc1));
            const bool rc = tc.done.wait_for(std::chrono::seconds(1)) == std::future_status::ready;
            const bool rf = tf.done.wait_for(std::chrono::seconds(1)) == std::future_status::ready;
            const double ms = msSince(ta);
            check(rc && rf && !tc.out->ok && !tf.out->ok && tc.out->why == "service closed" && tf.out->why == "service closed" && ms < 1000.0,
                  "F2 jobs after close: ok = false, 'service closed', ready < 1 s (no hang)");
            lg::close(s2);
            lg::destroy(s2);
            check(true, "F2 close twice + destroy returned");
        }
    }
    /* ---- F6 (review #2): an exception on the GPU path takes the CPU fallback, never std::terminate. The injection is
     * set_fault (this selftest only; no env knob). A smooth rigged height field (one joint) builds > 1 level on both paths;
     * with a fault at build_src_topo / packCert / enqueue the build must return BUILD_OK on gpuPath 2 with the CPU build's
     * ladderHash AND certHash. A slot-1 thread-start fault: create_standalone returns null; the started slot 0 is joined
     * (deleting a joinable std::thread would terminate the selftest). ---- */
    {
        CpuMesh cm;
        cm.isRigged = true;
        cm.jointNames.assign(1, "mPelvis");
        const int N = 48;
        for (int j = 0; j < N; ++j)
            for (int i = 0; i < N; ++i) {
                SkinnedPBRVertex v{};
                const float x = (float)i / (float)(N - 1), y = (float)j / (float)(N - 1);
                v.pos[0] = x; v.pos[1] = y; v.pos[2] = 0.05f * std::sin(6.0f * x) * std::cos(5.0f * y);
                v.normal[2] = 1.0f; v.texCoord[0] = x; v.texCoord[1] = y;
                v.tangent[0] = 1.0f; v.tangent[3] = 1.0f;
                v.jointWeights[0] = 1.0f;
                cm.rigVerts.push_back(v);
            }
        for (int j = 0; j + 1 < N; ++j)
            for (int i = 0; i + 1 < N; ++i) {
                const uint16_t a = (uint16_t)(j * N + i), b = (uint16_t)(a + 1), c = (uint16_t)(a + N), d = (uint16_t)(c + 1);
                cm.idx.insert(cm.idx.end(), { a, b, d, a, d, c });
            }
        const ladder::LadderParams P{};
        ladder::Ladder Lc, Lg;
        ladder::BuildInfo bc, bg;
        ladder::ladder_set_thread_gpu(nullptr);
        const int32_t sc = ladder::ladder_build_v5(cm, P, Lc, &bc);
        ladder::ladder_set_thread_gpu(s);
        const int32_t sg = ladder::ladder_build_v5(cm, P, Lg, &bg);
        std::printf("F6 height field: %zu verts %zu tris; CPU status %d levels %u; GPU status %d levels %u gpuPath %u\n",
                    cm.rigVerts.size(), cm.idx.size() / 3, sc, (unsigned)Lc.hdr.nLevels, sg, (unsigned)Lg.hdr.nLevels, (unsigned)bg.gpuPath);
        const bool usable = sc == ladder::BUILD_OK && sg == ladder::BUILD_OK && Lc.hdr.nLevels > 1 && bg.gpuPath == 1;
        check(usable, "F6 control: > 1 level on both paths and the GPU path ran (else F6 refuses)");
        check(usable && Lg.hdr.ladderHash == Lc.hdr.ladderHash, "F6 control: GPU ladderHash == CPU ladderHash");
        if (usable) {
            const struct { int site; const char* name; } sites[3] = {
                { lg::FAULT_SRC_TOPO, "build_src_topo" }, { lg::FAULT_PACK_CERT, "packCert" }, { lg::FAULT_ENQUEUE, "enqueue push_back" } };
            for (const auto& f : sites) {
                const uint32_t h0 = lg::fault_hits();
                lg::set_fault(f.site);
                ladder::Ladder Lf;
                ladder::BuildInfo bf;
                int32_t sf = -1;
                bool threw = false;
                try { sf = ladder::ladder_build_v5(cm, P, Lf, &bf); } catch (...) { threw = true; }
                lg::set_fault(lg::FAULT_OFF);
                char msg[256];
                std::snprintf(msg, sizeof msg, "F6 fault in %s: injected (%u throws)", f.name, lg::fault_hits() - h0);
                negFired(lg::fault_hits() > h0, msg);
                std::snprintf(msg, sizeof msg, "F6 fault in %s: nothing escapes, BUILD_OK on gpuPath 2 (CPU fallback), ladderHash + certHash == CPU", f.name);
                check(!threw && sf == ladder::BUILD_OK && bf.gpuPath == 2 && Lf.hdr.ladderHash == Lc.hdr.ladderHash &&
                      Lf.hdr.certHash == Lc.hdr.certHash, msg);
            }
        }
        ladder::ladder_set_thread_gpu(nullptr);
        const uint32_t h0 = lg::fault_hits();
        lg::set_fault(lg::FAULT_THREAD_START);
        std::string w;
        bool threw = false;
        lg::Service* s3 = nullptr;
        try { s3 = lg::create_standalone(nullptr, devIndex, &w); } catch (...) { threw = true; }
        lg::set_fault(lg::FAULT_OFF);
        negFired(lg::fault_hits() > h0, "F6 fault in startThreads (slot 1): injected");
        check(!threw && s3 == nullptr && w == "thread start", "F6 thread-start fault: create_standalone returns null 'thread start', slot 0 joined");
        if (s3) lg::destroy(s3);
    }
    /* ---- G7 [lane-QD 10-17j, Envy Q2]: (a) idle: a slot holding an arena releases it 5 s after its last job (both slots: 0 by
     * 6.5 s, idleTrims grows). (b) trim under load: request_trim with 8 long jobs queued; the resident MB while the queue is busy
     * is the deferred-trim caveat (printed, not barred); after the drain the pending request trims at once (< 1.5 s, not 5 s). ---- */
    {
        auto waitArenaZero = [&](double capMs) {
            const auto t0 = std::chrono::steady_clock::now();
            while (lg::totals(s).arenaNowMB > arenaFloor.arenaNowMB && msSince(t0) <= capMs) std::this_thread::sleep_for(std::chrono::milliseconds(20));
            return msSince(t0);
        };
        (void)certRun(s, m);
        const lg::Totals a0 = lg::totals(s);
        const double relMs = waitArenaZero(6500.0);
        const lg::Totals a1 = lg::totals(s);
        std::printf("G7a idle: arena after the job %.2f MB (device-local %.2f); at the floor (%.4f MB) after %.0f ms; idleTrims %llu -> %llu; peak %.1f MB (device-local %.1f)\n",
                    a0.arenaNowMB, a0.arenaDevNowMB, arenaFloor.arenaNowMB, relMs, (unsigned long long)a0.idleTrims, (unsigned long long)a1.idleTrims, a1.arenaPeakMB, a1.arenaDevPeakMB);
        check(a0.arenaNowMB > arenaFloor.arenaNowMB && a1.arenaNowMB <= arenaFloor.arenaNowMB && a1.arenaDevNowMB <= arenaFloor.arenaDevNowMB && a1.idleTrims > a0.idleTrims,
              "G7a idle: every slot's arena (device-local + staging) released to the floor within 6.5 s of the last job");
        lg::set_max_slice(s, 64);   /* long jobs: the queue is still busy after the trim request */
        std::vector<lg::CertTicket> q;
        for (int i = 0; i < 8; ++i) q.push_back(lg::cert_async(s, certIn(m)));
        lg::request_trim(s);
        int okN = 0;
        lg::Totals b0;
        for (size_t i = 0; i < q.size(); ++i) {
            if (q[i].done.wait_for(std::chrono::seconds(60)) != std::future_status::ready) { std::printf("[FAIL] G7b job hung (60 s)\n"); std::exit(3); }
            if (i == 0) b0 = lg::totals(s);
            if (q[i].out->ok) ++okN;
        }
        const double drainMs = waitArenaZero(6500.0);
        lg::set_max_slice(s, 0);
        std::printf("G7b trim under load: %.2f MB resident (device-local %.2f) after request_trim, 7 jobs not done (deferred, measured); "
                    "%d/8 jobs ok; arena at the floor %.0f ms after the drain\n", b0.arenaNowMB, b0.arenaDevNowMB, okN, drainMs);
        check(okN == 8 && drainMs < 1500.0, "G7b trim under load: every job ran; the pending request trims at the drain (< 1.5 s, not the 5 s idle path)");
    }
    /* ---- G8 [GQWIT land 12-04, Envy]: a mocked device loss. A child of this exe (stdout + stderr captured; every
     * [LADDER-GPU-LOST] line goes to both, so each shows twice) calls note_device_lost() with no engine service, then with
     * a live engine service on its own device. Pass: rc 0, the "service=none" line, a line for every slot 0..k-1, and NO
     * checkpoint text: the land trims the PIXCKPT dump, whose lines ("[GPUFX-PIX] no pix-queue checkpoint data (...)" when
     * NV checkpoints are not armed, "... QUEUE CHECKPOINTS (n) ..." when they are) all carry "checkpoint" in some case.
     * NEG: the same checker on the old dump's not-armed line must flag it. ---- */
    if (kBothOffInCode)
        std::printf("[N/A] G8 both-off: kPixelGpu=false + kBuilderGpu=false in code; no engine Service exists, so there are "
                    "no engine slots for note_device_lost() to walk\n");
    else
    {
        auto ckptText = [](const std::string& txt) {
            std::string lo = txt;
            for (char& ch : lo) ch = (char)std::tolower((unsigned char)ch);
            return lo.find("checkpoint") != std::string::npos || txt.find("GPUFX-PIX") != std::string::npos;
        };
        std::string out; int rc = -1;
#ifdef _WIN32
        char self[MAX_PATH] = {};
        if (GetModuleFileNameA(nullptr, self, MAX_PATH) > 0) {
            const std::string cmd = std::string("\"\"") + self + "\" --g8-lost-child " + std::to_string(devIndex) + " 2>&1\"";
            if (FILE* p = _popen(cmd.c_str(), "r")) {
                char b[1024];
                while (std::fgets(b, sizeof b, p)) out += b;
                rc = _pclose(p);
            }
        }
#endif
        int slots = -1;
        const size_t at = out.find("g8-child: engine service ON slots=");
        if (at != std::string::npos) slots = std::atoi(out.c_str() + at + std::strlen("g8-child: engine service ON slots="));
        const bool none = out.find("[LADDER-GPU-LOST] qpcMs=") != std::string::npos && out.find(" service=none ") != std::string::npos;
        int slotLines = 0;
        for (int i = 0; i < slots; ++i)
            if (out.find(" slot=" + std::to_string(i) + " inFlight=") != std::string::npos) ++slotLines;
        std::printf("G8 mocked loss child: rc %d, service=none line %s, engine slots %d, slot lines %d, checkpoint text %s\n",
                    rc, none ? "yes" : "NO", slots, slotLines, ckptText(out) ? "PRESENT" : "none");
        check(rc == 0 && none && slots >= 1 && slotLines == slots && !ckptText(out),
              "G8 mocked device loss: [LADDER-GPU-LOST] service=none + one line per engine slot; no checkpoint text (PIXCKPT trimmed)");
        negFired(ckptText("[GPUFX-PIX] no pix-queue checkpoint data (not armed)\n"),
                 "G8 the checker flags the trimmed dump's not-armed line (the assert is not vacuous)");
    }
    const lg::Totals t = lg::totals(s);
    std::printf("totals: certJobs %llu flipJobs %llu failures %llu cancelled %llu oom %llu submits %llu maxSliceMs %.2f arenaPeakMB %.1f arenaDevPeakMB %.1f gpuMsCert %.1f gpuMsFlip %.1f\n",
                (unsigned long long)t.certJobs, (unsigned long long)t.flipJobs, (unsigned long long)t.failures, (unsigned long long)t.cancelled,
                (unsigned long long)t.oom, (unsigned long long)t.submits, t.maxSliceGpuMs, t.arenaPeakMB, t.arenaDevPeakMB, t.gpuMsCert, t.gpuMsFlip);
    check(t.failures == 0 && t.oom == 0, "no job failures, no OOM");
    lg::destroy(s);
    if (kBothOffInCode) std::printf("N/A both-off: G2c, G8 (skipped, NOT passed: both switches off in code)\n");
    std::printf("%s: %d failed\n", g_fail == 0 ? "ALL PASS" : "FAILED", g_fail);
    return g_fail == 0 ? 0 : 1;
}
