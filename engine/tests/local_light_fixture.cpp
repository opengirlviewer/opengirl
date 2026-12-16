// local_light_fixture.cpp — deterministic oracle fixture for the local-light law
// (lane L, 2026-10-01). Drives the PRODUCTION DLL through its C API only, so the
// same exe runs against any sl-engine-dll.dll placed next to it: the candidate
// (LightData = 72 bytes) or the capture-enabled master base (48 bytes). The light
// array stride comes from renderer_sizeof_light_data(); the base DLL receives the
// first 48 bytes of each light, i.e. exactly what master's Haskell sent.
//
// Scene: a white legacy floor (y = 0, engine Y-up), a top-down camera, nine local
// lights laid out so their radius footprints never overlap (one control per
// footprint). No sun, black sky/ambient. At frame kCaptureFrame the G-buffer +
// HDR target are captured (needs OPENGIRL_HDR_CAPTURE=1) to --out, next to a
// lights.json describing exactly what was submitted. tools/llaw_fixture_check.py
// models every pixel and judges.
//
//   local-light-fixture.exe --out <dir> [--lights on|off] [--haze sl] [--stable-frames N]
//   env: OPENGIRL_HDR_CAPTURE=1, OPENGIRL_LOCAL_LIGHT_LAW=legacy (opt-out arm),
//        OPENGIRL_LIGHT_DIAG=incident (incident readback arm)
//
//   --haze sl          [VOL1] submit the viewer's EEP-default haze explicitly:
//                      hazeDensity 0.7, densityMultiplier 0.00018. Without it the sky
//                      keeps SkyParams' C++ defaults (densityMultiplier 1.0), exactly as
//                      the r3.1 fixture did.
//   --stable-frames N  [VOL1 V-STABLE] capture N consecutive frames, kCaptureFrame ..
//                      kCaptureFrame+N-1, each into <out>/fNNN/ (NNN = that frame number,
//                      3 digits, with its own lights.json); nothing is captured into <out>
//                      itself. Exit 0 only if all N captures produced the HDR target.
//   Neither flag given = the r3.1 fixture's behaviour, byte for byte.
#include <windows.h>
#include <shellapi.h>

#include <cstdio>
#include <cstring>
#include <string>
#include <vector>
#include <filesystem>

#include "renderer_c_api.h"
#include "renderer_types.h"
#include "math_types.h"

namespace {

constexpr uint32_t kWidth = 1536;
constexpr uint32_t kHeight = 864;
constexpr int kCaptureFrame = 90;
bool gRunning = true;

LRESULT CALLBACK windowProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam) {
    switch (msg) {
    case WM_CLOSE: gRunning = false; DestroyWindow(hwnd); return 0;
    case WM_DESTROY: gRunning = false; PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(hwnd, msg, wParam, lParam);
}

struct FixtureLight {
    const char* label;
    float pos[3];
    float color[3];
    float intensity;   // authored (0-1)
    float radius;
    float falloff;
    bool projector;
    float axis[3];     // emission direction (engine space)
    float fov;         // full cone angle, radians
    float ambiance;
};

// Footprint layout (top view, x across, z down): row z=-8 tests the cone cases,
// row z=+8 the near field, a TestVenue-like hanging light and two TestVenue-like projectors.
const FixtureLight kLights[] = {
    {"A omni white",          {-28, 3,  -8}, {1, 1, 1},       0.8f,          6,  1.0f, false, {0, -1, 0}, 0.0f, 0.0f},
    {"B proj down fov0.8",    {-14, 3,  -8}, {1, 1, 1},       1.0f,          6,  0.0f, true,  {0, -1, 0}, 0.8f, 0.0f},
    {"C proj UP (behind)",    {  0, 3,  -8}, {1, 1, 1},       1.0f,          6,  0.0f, true,  {0,  1, 0}, 1.5f, 1.0f},
    {"D proj fov0",           { 14, 3,  -8}, {1, 1, 1},       1.0f,          6,  0.0f, true,  {0, -1, 0}, 0.0f, 1.0f},
    {"E proj tilted amb.5",   { 28, 3,  -8}, {0.4f, 0.6f, 1}, 1.0f,          6,  0.0f, true,  {0.70710678f, -0.70710678f, 0}, 1.2f, 0.5f},
    {"F omni red near-field", {-28, 0.5f, 8}, {1, 0, 0},      1.0f,          4,  0.75f, false, {0, -1, 0}, 0.0f, 0.0f},
    {"G omni green 7m r10",   {-12, 7,   8}, {0, 1, 0},       0.5f,          10, 0.0f, false, {0, -1, 0}, 0.0f, 0.0f},
    {"H proj fov0.8 amb1",    { 12, 7,   8}, {1, 0.9f, 0.7f}, 1.0f,          10, 0.0f, true,  {0, -1, 0}, 0.8f, 1.0f},
    {"I proj fov2.8 amb1",    { 28, 7,   8}, {0.8f, 0.5f, 1}, 128.0f/255.0f, 10, 0.0f, true,  {0, -1, 0}, 2.8f, 1.0f},
};
constexpr size_t kLightCount = sizeof(kLights) / sizeof(kLights[0]);

LightData_C packLight(const FixtureLight& f, bool lightsOn) {
    LightData_C l{};
    l.type = 1;
    l.direction[0] = 0; l.direction[1] = -1; l.direction[2] = 0;
    for (int i = 0; i < 3; ++i) { l.position[i] = f.pos[i]; l.color[i] = f.color[i]; }
    l.intensity = lightsOn ? f.intensity : 0.0f;
    l.radius = f.radius;
    l.falloff = f.falloff;
    if (f.projector) {
        l.ambiance = f.ambiance;
        l.coneCos = std::cos(0.5f * f.fov);
        for (int i = 0; i < 3; ++i) l.axis[i] = f.axis[i];
    } else {
        l.ambiance = 0.0f;
        l.coneCos = -2.0f;
        l.axis[0] = 0; l.axis[1] = -1; l.axis[2] = 0;
    }
    return l;
}

// [VOL1] the viewer's EEP-default haze, submitted only under --haze sl.
constexpr float kSlHazeDensity = 0.7f;
constexpr float kSlDensityMultiplier = 0.00018f;

void writeLightsJson(const std::filesystem::path& dir, bool lightsOn, uint32_t stride,
                     const Vec3& eye, float fovY, bool hazeSl) {
    FILE* f = nullptr;
    if (_wfopen_s(&f, (dir / "lights.json").c_str(), L"wb") != 0 || !f) return;
    std::fprintf(f, "{\"schema\":\"llaw-fixture-v1\",\"lightsOn\":%s,\"lightStride\":%u,"
                    "\"width\":%u,\"height\":%u,\"eye\":[%.9g,%.9g,%.9g],\"fovY\":%.9g,",
                 lightsOn ? "true" : "false", stride, kWidth, kHeight, eye.x, eye.y, eye.z, fovY);
    // Only under --haze sl, so the default file stays byte-identical to the r3.1 fixture's.
    if (hazeSl) {
        std::fprintf(f, "\"haze\":\"sl\",\"hazeDensity\":%.9g,\"densityMultiplier\":%.9g,",
                     kSlHazeDensity, kSlDensityMultiplier);
    }
    std::fprintf(f, "\"lights\":[");
    for (size_t i = 0; i < kLightCount; ++i) {
        const auto& L = kLights[i];
        const LightData_C p = packLight(L, lightsOn);
        std::fprintf(f, "%s{\"label\":\"%s\",\"pos\":[%.9g,%.9g,%.9g],\"color\":[%.9g,%.9g,%.9g],"
                        "\"intensity\":%.9g,\"radius\":%.9g,\"falloff\":%.9g,\"projector\":%s,"
                        "\"axis\":[%.9g,%.9g,%.9g],\"fov\":%.9g,\"coneCos\":%.9g,\"ambiance\":%.9g}",
                     i ? "," : "", L.label, L.pos[0], L.pos[1], L.pos[2],
                     L.color[0], L.color[1], L.color[2], p.intensity, L.radius, L.falloff,
                     L.projector ? "true" : "false", L.axis[0], L.axis[1], L.axis[2], L.fov,
                     p.coneCos, p.ambiance);
    }
    std::fprintf(f, "]}\n");
    std::fclose(f);
}

} // namespace

int WINAPI WinMain(HINSTANCE instance, HINSTANCE, LPSTR, int) {
    SetProcessDPIAware();
    std::wstring outDir = L"llaw_fixture_out";
    bool lightsOn = true;
    bool hazeSl = false;       // [VOL1] --haze sl
    int stableFrames = 0;      // [VOL1] --stable-frames N; 0 = the single r3.1 capture
    int argc = 0;
    LPWSTR* argv = CommandLineToArgvW(GetCommandLineW(), &argc);
    for (int i = 1; i < argc; ++i) {
        if (wcscmp(argv[i], L"--out") == 0 && i + 1 < argc) outDir = argv[++i];
        else if (wcscmp(argv[i], L"--lights") == 0 && i + 1 < argc) lightsOn = wcscmp(argv[++i], L"off") != 0;
        else if (wcscmp(argv[i], L"--haze") == 0 && i + 1 < argc) hazeSl = wcscmp(argv[++i], L"sl") == 0;
        else if (wcscmp(argv[i], L"--stable-frames") == 0 && i + 1 < argc) {
            const int n = _wtoi(argv[++i]);
            stableFrames = n < 0 ? 0 : (n > 900 ? 900 : n);   // fNNN stays 3 digits
        }
    }
    LocalFree(argv);
    const std::filesystem::path dir(outDir);
    std::filesystem::create_directories(dir);

    WNDCLASSEXW wc{};
    wc.cbSize = sizeof(wc);
    wc.lpfnWndProc = windowProc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
    wc.lpszClassName = L"OpenGirlLlawFixture";
    if (!RegisterClassExW(&wc)) return 3;
    HWND hwnd = CreateWindowExW(0, wc.lpszClassName, L"LLAW fixture", WS_POPUP,
                                0, 0, kWidth, kHeight, nullptr, nullptr, instance, nullptr);
    if (!hwnd) return 4;
    ShowWindow(hwnd, SW_SHOWNOACTIVATE);

    RendererConfig config;
    config.windowHandle = hwnd;
    config.width = kWidth;
    config.height = kHeight;
    renderer_init(reinterpret_cast<const RendererConfig_C*>(&config));
    if (renderer_is_imgui_enabled()) renderer_toggle_imgui();

    const uint32_t stride = renderer_sizeof_light_data();
    std::fprintf(stdout, "[LLAW-FIXTURE] lightStride=%u lights=%s out=%ls\n", stride,
                 lightsOn ? "on" : "off", outDir.c_str());
    if (stride != 48 && stride != 72) { std::fprintf(stdout, "[LLAW-FIXTURE] REFUSE: unknown LightData size\n"); return 6; }
    // [VOL1] one extra line, printed only when a VOL1 flag was given (default stdout unchanged).
    if (hazeSl || stableFrames > 0) {
        std::fprintf(stdout, "[LLAW-FIXTURE] vol1 haze=%s stableFrames=%d\n",
                     hazeSl ? "sl" : "default", stableFrames);
    }

    const PBRVertex floorVerts[4] = {
        {{-40, 0, -24}, {0, 1, 0}, {0, 0}, {1, 0, 0, 1}},
        {{ 40, 0, -24}, {0, 1, 0}, {1, 0}, {1, 0, 0, 1}},
        {{ 40, 0,  24}, {0, 1, 0}, {1, 1}, {1, 0, 0, 1}},
        {{-40, 0,  24}, {0, 1, 0}, {0, 1}, {1, 0, 0, 1}},
    };
    const uint16_t floorIdx[6] = {0, 2, 1, 0, 3, 2};
    const BufferHandle_C vb = renderer_create_buffer(static_cast<BufferType_C>(0), sizeof(floorVerts), floorVerts);
    const BufferHandle_C ib = renderer_create_buffer(static_cast<BufferType_C>(1), sizeof(floorIdx), floorIdx);

    MaterialParams floorMat;
    floorMat.baseColor[0] = floorMat.baseColor[1] = floorMat.baseColor[2] = 1.0f;
    floorMat.baseColor[3] = 1.0f;
    floorMat.roughness = 0.6f;
    floorMat.metallic = 0.0f;
    floorMat.isPBR = false;
    floorMat.doubleSided = true;
    const MaterialHandle_C mat = renderer_create_material(reinterpret_cast<const MaterialParams_C*>(&floorMat));

    const Vec3 eye{0.0f, 45.0f, 0.0f};
    const float fovY = radians(50.0f);
    const Mat4 view = mat4LookAt(eye, {0.0f, 0.0f, 0.0f}, {0.0f, 0.0f, -1.0f});
    const Mat4 proj = mat4Perspective(fovY, float(kWidth) / float(kHeight), 0.1f, 200.0f);
    CameraParams cam;
    std::memcpy(cam.viewMatrix, view.m, sizeof(view.m));
    std::memcpy(cam.projMatrix, proj.m, sizeof(proj.m));
    cam.position[0] = eye.x; cam.position[1] = eye.y; cam.position[2] = eye.z;

    EnvironmentParams env;
    env.sunColor[0] = env.sunColor[1] = env.sunColor[2] = 0.0f;
    env.ambientIntensity = 0.0f;
    SkyParams sky;
    for (int i = 0; i < 3; ++i) {
        sky.sunlightColor[i] = 0.0f; sky.ambientColor[i] = 0.0f;
        sky.blueDensity[i] = 0.0f; sky.blueHorizon[i] = 0.0f; sky.cloudColor[i] = 0.0f;
    }
    sky.cloudDensity = 0.0f;
    sky.starBrightness = 0.0f;
    sky.moonBrightness = 0.0f;
    if (hazeSl) {
        // [VOL1] The viewer's EEP default, explicitly. SkyParams' C++ default
        // densityMultiplier is 1.0, which the volumetric pass would read as ~5500x the
        // viewer's haze; untouched without the flag, as in r3.1.
        sky.hazeDensity = kSlHazeDensity;
        sky.densityMultiplier = kSlDensityMultiplier;
    }

    std::vector<uint8_t> lightBytes(kLightCount * stride);
    for (size_t i = 0; i < kLightCount; ++i) {
        LightData_C l = packLight(kLights[i], lightsOn);
        // Master's contract (48-byte DLL): the Haskell side sent authored intensity x2.
        // The candidate takes authored intensity and applies x2 in its legacy arm.
        if (stride == 48) l.intensity *= 2.0f;
        std::memcpy(lightBytes.data() + i * stride, &l, stride);
    }
    writeLightsJson(dir, lightsOn, stride, eye, fovY, hazeSl);

    DrawCommand dc;
    dc.vertexBuffer = vb;
    dc.indexBuffer = ib;
    dc.indexCount = 6;
    dc.material = mat;
    const Mat4 ident = Mat4::identity();
    std::memcpy(dc.modelMatrix, ident.m, sizeof(ident.m));
    dc.worldCenter[0] = dc.worldCenter[1] = dc.worldCenter[2] = 0.0f;
    dc.worldRadius = 47.0f;
    dc.renderLayer = RenderLayer::Opaque;

    bool captured = false;
    int frame = 0;
    // [VOL1] --stable-frames keeps the loop running through the last captured frame,
    // with the same +2 tail the single capture has. Without it: kCaptureFrame, as r3.1.
    const int lastCaptureFrame = stableFrames > 0 ? kCaptureFrame + stableFrames - 1 : kCaptureFrame;
    int stableCaptured = 0;
    MSG msg{};
    while (gRunning && frame <= lastCaptureFrame + 2) {
        while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) { TranslateMessage(&msg); DispatchMessageW(&msg); }
        if (!gRunning) break;
        renderer_prepare_frame();
        renderer_begin_frame();
        renderer_clear_draws();
        renderer_set_camera(reinterpret_cast<const CameraParams_C*>(&cam));
        renderer_set_environment(reinterpret_cast<const EnvironmentParams_C*>(&env));
        renderer_set_sky_params(reinterpret_cast<const SkyParams_C*>(&sky));
        renderer_set_lights(reinterpret_cast<const LightData_C*>(lightBytes.data()), uint32_t(kLightCount));
        renderer_submit_draws(reinterpret_cast<const DrawCommand_C*>(&dc), 1);
        renderer_end_frame();
        ++frame;
        if (stableFrames == 0 && frame == kCaptureFrame) {
            const std::string d = dir.string();
            renderer_capture_gbuffer(d.c_str());
            captured = std::filesystem::exists(dir / "gbuf_capture.json") && std::filesystem::exists(dir / "gbuf_hdr.native");
            std::fprintf(stdout, "[LLAW-FIXTURE] capture frame=%d hdr=%d\n", frame, captured ? 1 : 0);
            std::fflush(stdout);
        } else if (stableFrames > 0 && frame >= kCaptureFrame && frame <= lastCaptureFrame) {
            // [VOL1 V-STABLE] one self-contained capture dir per frame: <out>/fNNN/.
            char sub[16];
            std::snprintf(sub, sizeof(sub), "f%03d", frame);
            const std::filesystem::path fd = dir / sub;
            std::filesystem::create_directories(fd);
            writeLightsJson(fd, lightsOn, stride, eye, fovY, hazeSl);
            const std::string d = fd.string();
            renderer_capture_gbuffer(d.c_str());
            const bool ok = std::filesystem::exists(fd / "gbuf_capture.json") && std::filesystem::exists(fd / "gbuf_hdr.native");
            if (ok) ++stableCaptured;
            std::fprintf(stdout, "[LLAW-FIXTURE] capture frame=%d hdr=%d dir=%s\n", frame, ok ? 1 : 0, sub);
            std::fflush(stdout);
        }
    }
    if (stableFrames > 0) captured = stableCaptured == stableFrames;
    renderer_shutdown();
    if (IsWindow(hwnd)) DestroyWindow(hwnd);
    UnregisterClassW(wc.lpszClassName, instance);
    return captured ? 0 : 5;
}
