#include <windows.h>
#include <objidl.h>
#include <gdiplus.h>
#include <dwmapi.h>
#include <shellapi.h>

#include <algorithm>
#include <array>
#include <cstdio>
#include <cstring>
#include <string>
#include <vector>

#include "renderer_api.h"
#include "renderer_types.h"
#include "math_types.h"
#include "imgui.h"

namespace {

constexpr uint32_t kWidth = 1536;
constexpr uint32_t kHeight = 864;
constexpr int kCaptureFrame = 180;
constexpr wchar_t kWindowClass[] = L"OpenGirlM49cEmissiveFixture";

bool gRunning = true;

LRESULT CALLBACK windowProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam) {
    switch (msg) {
    case WM_CLOSE:
        gRunning = false;
        DestroyWindow(hwnd);
        return 0;
    case WM_DESTROY:
        gRunning = false;
        PostQuitMessage(0);
        return 0;
    case WM_SIZE:
        if (wParam != SIZE_MINIMIZED) {
            Renderer_NotifyResize(LOWORD(lParam), HIWORD(lParam));
        }
        return 0;
    case WM_KEYDOWN:
        if (wParam == VK_ESCAPE) {
            gRunning = false;
            return 0;
        }
        break;
    }
    return DefWindowProcW(hwnd, msg, wParam, lParam);
}

int pngEncoderClsid(CLSID* clsid) {
    UINT count = 0;
    UINT bytes = 0;
    Gdiplus::GetImageEncodersSize(&count, &bytes);
    if (bytes == 0) return -1;
    std::vector<unsigned char> storage(bytes);
    auto* codecs = reinterpret_cast<Gdiplus::ImageCodecInfo*>(storage.data());
    if (Gdiplus::GetImageEncoders(count, bytes, codecs) != Gdiplus::Ok) return -1;
    for (UINT i = 0; i < count; ++i) {
        if (wcscmp(codecs[i].MimeType, L"image/png") == 0) {
            *clsid = codecs[i].Clsid;
            return static_cast<int>(i);
        }
    }
    return -1;
}

bool captureClientPng(HWND hwnd, const wchar_t* path) {
    // Capture from the composed desktop rather than GetDC(hwnd): Vulkan
    // swapchains are not guaranteed to support a window-DC BitBlt.
    DwmFlush();
    Sleep(150);
    POINT origin{0, 0};
    ClientToScreen(hwnd, &origin);
    RECT client{};
    GetClientRect(hwnd, &client);
    const int width = client.right - client.left;
    const int height = client.bottom - client.top;

    HDC screen = GetDC(nullptr);
    HDC memory = CreateCompatibleDC(screen);
    HBITMAP bitmap = CreateCompatibleBitmap(screen, width, height);
    HGDIOBJ oldBitmap = SelectObject(memory, bitmap);
    const BOOL copied = BitBlt(memory, 0, 0, width, height, screen,
                              origin.x, origin.y, SRCCOPY | CAPTUREBLT);
    SelectObject(memory, oldBitmap);
    DeleteDC(memory);
    ReleaseDC(nullptr, screen);
    if (!copied) {
        DeleteObject(bitmap);
        return false;
    }

    CLSID png{};
    bool saved = false;
    if (pngEncoderClsid(&png) >= 0) {
        Gdiplus::Bitmap image(bitmap, nullptr);
        saved = image.Save(path, &png, nullptr) == Gdiplus::Ok;
    }
    DeleteObject(bitmap);
    return saved;
}

Mat4 scaledTranslated(float x, float y, float z, float sx, float sy) {
    Mat4 m = Mat4::identity();
    m.m[0] = sx;
    m.m[5] = sy;
    m.m[10] = 1.0f;
    m.m[12] = x;
    m.m[13] = y;
    m.m[14] = z;
    return m;
}

struct FixtureRow {
    const char* label;
    enum class Kind { Legacy, GltfFactor, GltfTexture } kind;
    float intensity;
    bool fullbright;
    bool transparent;
};

constexpr std::array<FixtureRow, 8> kRows{{
    {"TE glow=.25, FB=0", FixtureRow::Kind::Legacy,      0.25f * 1.2f, false, false},
    {"TE glow=1.0, FB=0", FixtureRow::Kind::Legacy,      1.00f * 1.2f, false, false},
    {"TE glow=0, FB=1",   FixtureRow::Kind::Legacy,      1.00f,        true,  false},
    {"TE glow=1.0, FB=1", FixtureRow::Kind::Legacy,      6.00f,        true,  false},
    {"TE alpha=.65 FB+G", FixtureRow::Kind::Legacy,      6.00f,        true,  true },
    {"glTF factor .30",   FixtureRow::Kind::GltfFactor,  0.30f,        false, false},
    {"glTF factor 2.0",   FixtureRow::Kind::GltfFactor,  2.00f,        false, false},
    {"glTF tex x 2.0",    FixtureRow::Kind::GltfTexture, 2.00f,        false, false},
}};

constexpr std::array<const char*, 5> kColumnLabels{{"RED", "GREEN", "BLUE", "MAGENTA", "WHITE NEGCTL"}};
constexpr std::array<std::array<float, 3>, 5> kColors{{
    {{1.0f, 0.0f, 0.0f}},
    {{0.0f, 1.0f, 0.0f}},
    {{0.0f, 0.0f, 1.0f}},
    {{1.0f, 0.0f, 1.0f}},
    {{1.0f, 1.0f, 1.0f}},
}};

void drawFixtureLabels(const char* arm) {
    ImDrawList* dl = ImGui::GetForegroundDrawList();
    dl->AddRectFilled(ImVec2(0, 0), ImVec2(static_cast<float>(kWidth), 54),
                      IM_COL32(7, 9, 14, 235));
    dl->AddRectFilled(ImVec2(0, 54), ImVec2(326, static_cast<float>(kHeight)),
                      IM_COL32(7, 9, 14, 235));
    dl->AddText(ImVec2(18, 10), IM_COL32(255, 255, 255, 255),
                "MISSION 49c - production emissive path fixture");
    std::string armLine = std::string("shader arm: ") + arm;
    dl->AddText(ImVec2(18, 30), IM_COL32(170, 205, 255, 255), armLine.c_str());

    constexpr std::array<float, 5> xPixels{{438, 662, 886, 1110, 1334}};
    for (size_t i = 0; i < kColumnLabels.size(); ++i) {
        dl->AddText(ImVec2(xPixels[i] - 35, 33), IM_COL32(235, 235, 235, 255),
                    kColumnLabels[i]);
    }
    constexpr std::array<float, 8> yPixels{{102, 201, 300, 399, 498, 597, 696, 795}};
    for (size_t i = 0; i < kRows.size(); ++i) {
        dl->AddText(ImVec2(18, yPixels[i] - 7), IM_COL32(235, 235, 235, 255),
                    kRows[i].label);
    }
    dl->AddText(ImVec2(18, 832), IM_COL32(145, 160, 180, 255),
                "Centers/halos sampled from the raw PNG; white is the negative control.");
}

} // namespace

int WINAPI WinMain(HINSTANCE instance, HINSTANCE, LPSTR, int) {
    // Keep Win32 client coordinates, Vulkan swapchain pixels, ImGui positions,
    // and desktop-capture pixels in one physical-pixel coordinate system.
    SetProcessDPIAware();

    std::wstring screenshotPath = L"m49c_emissive_fixture.png";
    std::string arm = "unspecified";
    int argc = 0;
    LPWSTR* argv = CommandLineToArgvW(GetCommandLineW(), &argc);
    for (int i = 1; i < argc; ++i) {
        if (wcscmp(argv[i], L"--screenshot") == 0 && i + 1 < argc) {
            screenshotPath = argv[++i];
        } else if (wcscmp(argv[i], L"--arm") == 0 && i + 1 < argc) {
            std::wstring wide = argv[++i];
            arm.assign(wide.begin(), wide.end());
        }
    }
    LocalFree(argv);

    Gdiplus::GdiplusStartupInput gdiplusInput;
    ULONG_PTR gdiplusToken = 0;
    if (Gdiplus::GdiplusStartup(&gdiplusToken, &gdiplusInput, nullptr) != Gdiplus::Ok) {
        return 2;
    }

    WNDCLASSEXW wc{};
    wc.cbSize = sizeof(wc);
    wc.style = CS_HREDRAW | CS_VREDRAW;
    wc.lpfnWndProc = windowProc;
    wc.hInstance = instance;
    wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
    wc.lpszClassName = kWindowClass;
    if (!RegisterClassExW(&wc)) return 3;

    HWND hwnd = CreateWindowExW(WS_EX_TOPMOST, kWindowClass,
                                L"Mission 49c - Emissive Fixture",
                                WS_POPUP,
                                0, 0, kWidth, kHeight,
                                nullptr, nullptr, instance, nullptr);
    if (!hwnd) return 4;
    ShowWindow(hwnd, SW_SHOW);
    UpdateWindow(hwnd);
    SetForegroundWindow(hwnd);

    RendererConfig config;
    config.windowHandle = hwnd;
    config.width = kWidth;
    config.height = kHeight;
    Renderer_Init(config);
    if (Renderer_IsImGuiEnabled()) Renderer_ToggleImGui();
    Renderer_SetHasExternalUI(true);

    const std::array<PBRVertex, 4> vertices{{
        {{-0.5f, -0.5f, 0.0f}, {0.0f, 0.0f, 1.0f}, {0.0f, 1.0f}, {1.0f, 0.0f, 0.0f, 1.0f}},
        {{ 0.5f, -0.5f, 0.0f}, {0.0f, 0.0f, 1.0f}, {1.0f, 1.0f}, {1.0f, 0.0f, 0.0f, 1.0f}},
        {{ 0.5f,  0.5f, 0.0f}, {0.0f, 0.0f, 1.0f}, {1.0f, 0.0f}, {1.0f, 0.0f, 0.0f, 1.0f}},
        {{-0.5f,  0.5f, 0.0f}, {0.0f, 0.0f, 1.0f}, {0.0f, 0.0f}, {1.0f, 0.0f, 0.0f, 1.0f}},
    }};
    const std::array<uint16_t, 6> indices{{0, 1, 2, 2, 3, 0}};
    BufferHandle vb = Renderer_CreateBuffer(BufferType::Vertex,
        static_cast<uint32_t>(sizeof(vertices)), vertices.data());
    BufferHandle ib = Renderer_CreateBuffer(BufferType::Index,
        static_cast<uint32_t>(sizeof(indices)), indices.data());

    std::array<TextureHandle, kColors.size()> colorTextures{};
    for (size_t col = 0; col < kColors.size(); ++col) {
        std::array<unsigned char, 4> rgba{{
            static_cast<unsigned char>(kColors[col][0] * 255.0f),
            static_cast<unsigned char>(kColors[col][1] * 255.0f),
            static_cast<unsigned char>(kColors[col][2] * 255.0f), 255}};
        colorTextures[col] = Renderer_CreateTexture(1, 1, rgba.data());
    }

    MaterialParams backgroundParams;
    backgroundParams.baseColor[0] = 0.002f;
    backgroundParams.baseColor[1] = 0.002f;
    backgroundParams.baseColor[2] = 0.003f;
    backgroundParams.baseColor[3] = 1.0f;
    backgroundParams.isPBR = true;
    backgroundParams.doubleSided = true;
    MaterialHandle background = Renderer_CreateMaterial(backgroundParams);

    std::array<std::array<MaterialHandle, kColors.size()>, kRows.size()> materials{};
    for (size_t row = 0; row < kRows.size(); ++row) {
        for (size_t col = 0; col < kColors.size(); ++col) {
            MaterialParams mp;
            mp.baseColor[3] = kRows[row].transparent ? 0.65f : 1.0f;
            mp.roughness = 1.0f;
            mp.metallic = 0.0f;
            mp.doubleSided = true;
            mp.alphaMode = kRows[row].transparent ? AlphaMode::Blend : AlphaMode::Opaque;
            if (kRows[row].kind == FixtureRow::Kind::Legacy) {
                // Exact legacy TE translator contract: tint is baseColor; glow
                // strength is a scalar emissive factor; fullbright is a flag.
                for (int ch = 0; ch < 3; ++ch) {
                    mp.baseColor[ch] = kColors[col][ch];
                    mp.emissiveFactor[ch] = kRows[row].intensity;
                }
                mp.fullbright = kRows[row].fullbright;
                mp.isPBR = false;
            } else if (kRows[row].kind == FixtureRow::Kind::GltfFactor) {
                mp.baseColor[0] = mp.baseColor[1] = mp.baseColor[2] = 0.0f;
                for (int ch = 0; ch < 3; ++ch) {
                    mp.emissiveFactor[ch] = kColors[col][ch] * kRows[row].intensity;
                }
                mp.isPBR = true;
            } else {
                mp.baseColor[0] = mp.baseColor[1] = mp.baseColor[2] = 0.0f;
                mp.emissiveFactor[0] = kRows[row].intensity;
                mp.emissiveFactor[1] = kRows[row].intensity;
                mp.emissiveFactor[2] = kRows[row].intensity;
                mp.emissiveTexture = colorTextures[col];
                mp.isPBR = true;
            }
            materials[row][col] = Renderer_CreateMaterial(mp);
        }
    }

    CameraParams camera;
    const Vec3 eye{0.0f, 0.0f, 10.0f};
    const Mat4 view = mat4LookAt(eye, {0.0f, 0.0f, 0.0f}, {0.0f, 1.0f, 0.0f});
    const Mat4 projection = mat4Perspective(radians(50.0f),
        static_cast<float>(kWidth) / static_cast<float>(kHeight), 0.1f, 100.0f);
    memcpy(camera.viewMatrix, view.m, sizeof(view.m));
    memcpy(camera.projMatrix, projection.m, sizeof(projection.m));
    camera.position[0] = eye.x;
    camera.position[1] = eye.y;
    camera.position[2] = eye.z;

    EnvironmentParams environment;
    environment.sunColor[0] = environment.sunColor[1] = environment.sunColor[2] = 0.0f;
    environment.ambientIntensity = 0.0f;

    SkyParams sky;
    sky.sunlightColor[0] = sky.sunlightColor[1] = sky.sunlightColor[2] = 0.0f;
    sky.ambientColor[0] = sky.ambientColor[1] = sky.ambientColor[2] = 0.0f;
    sky.cloudDensity = 0.0f;
    sky.starBrightness = 0.0f;

    BloomSettings bloom;
    bloom.enabled = true;
    bloom.threshold = 1.0f;
    bloom.intensity = 2.5f;

    const std::array<float, 5> xWorld{{-3.55f, -1.15f, 1.25f, 3.65f, 6.05f}};
    const std::array<float, 8> yWorld{{3.55f, 2.48f, 1.41f, 0.34f, -0.73f, -1.80f, -2.87f, -3.94f}};

    bool captured = false;
    int frame = 0;
    MSG msg{};
    while (gRunning && frame <= kCaptureFrame + 3) {
        while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
        if (!gRunning) break;

        Renderer_PrepareFrame();
        Renderer_BeginFrame();
        // OverlaySystem clears its external-UI latch after every present.  The
        // fixture authors ImGui labels directly, so renew that latch per frame.
        Renderer_SetHasExternalUI(true);
        Renderer_ClearDraws();
        Renderer_SetCamera(camera);
        Renderer_SetEnvironment(environment);
        Renderer_SetSkyParams(sky);
        Renderer_SetLights(nullptr, 0);
        Renderer_SetBloomSettings(bloom);
        Renderer_SetExposure(1.0f);

        DrawCommand bg;
        bg.vertexBuffer = vb;
        bg.indexBuffer = ib;
        bg.indexCount = static_cast<uint32_t>(indices.size());
        bg.material = background;
        const Mat4 bgModel = scaledTranslated(1.25f, -0.2f, -0.5f, 15.2f, 9.4f);
        memcpy(bg.modelMatrix, bgModel.m, sizeof(bgModel.m));
        bg.renderLayer = RenderLayer::Opaque;
        Renderer_SubmitDraws(&bg, 1);

        for (size_t row = 0; row < kRows.size(); ++row) {
            for (size_t col = 0; col < kColors.size(); ++col) {
                DrawCommand dc;
                dc.vertexBuffer = vb;
                dc.indexBuffer = ib;
                dc.indexCount = static_cast<uint32_t>(indices.size());
                dc.material = materials[row][col];
                const Mat4 model = scaledTranslated(xWorld[col], yWorld[row], 0.0f, 1.72f, 0.72f);
                memcpy(dc.modelMatrix, model.m, sizeof(model.m));
                dc.worldCenter[0] = xWorld[col];
                dc.worldCenter[1] = yWorld[row];
                dc.worldCenter[2] = 0.0f;
                dc.worldRadius = 1.0f;
                dc.renderLayer = kRows[row].transparent ? RenderLayer::Transparent : RenderLayer::Opaque;
                Renderer_SubmitDraws(&dc, 1);
            }
        }

        drawFixtureLabels(arm.c_str());
        Renderer_EndFrame();
        ++frame;

        if (frame == kCaptureFrame) {
            captured = captureClientPng(hwnd, screenshotPath.c_str());
            fprintf(stdout, "[M49C-FIXTURE] screenshot=%ls captured=%d size=%ux%u frame=%d\n",
                    screenshotPath.c_str(), captured ? 1 : 0, kWidth, kHeight, frame);
            fflush(stdout);
        }
    }

    for (auto& row : materials) {
        for (MaterialHandle material : row) Renderer_DestroyMaterial(material, true);
    }
    Renderer_DestroyMaterial(background, true);
    for (TextureHandle texture : colorTextures) Renderer_DestroyTexture(texture, true);
    Renderer_DestroyBuffer(vb);
    Renderer_DestroyBuffer(ib);
    Renderer_Shutdown();
    if (IsWindow(hwnd)) DestroyWindow(hwnd);
    UnregisterClassW(kWindowClass, instance);
    Gdiplus::GdiplusShutdown(gdiplusToken);
    return captured ? 0 : 5;
}
