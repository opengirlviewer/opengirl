#ifndef ORACLE_DRAW_BUILDER_SOURCE
#define ORACLE_DRAW_BUILDER_SOURCE "../../draw_builder.cpp"
#endif
#include ORACLE_DRAW_BUILDER_SOURCE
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
#define Vec3 OracleVec3
#include "math_types.h"
#undef Vec3
#include "texture_manager.h"

#include "imgui.h"

namespace {

constexpr uint32_t kWidth = 1536;
constexpr uint32_t kHeight = 864;

constexpr wchar_t kWindowClass[] = L"OpenGirlMaterialOracle";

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


HWND oracleWindow = nullptr;
ULONG_PTR oracleGdi = 0;
BufferHandle oracleVB = 0, oracleIB = 0;
MaterialHandle oracleMats[64]{};
RenderLayer oracleLayers[64]{};
int oracleSlots = 0;
CameraParams oracleCamera;
EnvironmentParams oracleEnvironment;
SkyParams oracleSky;
int oracleFrame = 0;
bool oracleLiveResolve=false;
uint8_t oracleRequested[64][16]{},oracleTE[64][16]{};
MaterialHandle oraclePrevious[64]{},oracleDrawn[64]{};
int oraclePbr[64]{},oracleStaleFrames=0;
} // namespace

#define ORACLE_API extern "C" __declspec(dllexport)
ORACLE_API int oracle_init() {
    SetProcessDPIAware();
    Gdiplus::GdiplusStartupInput input;
    if (Gdiplus::GdiplusStartup(&oracleGdi, &input, nullptr) != Gdiplus::Ok) return 2;
    auto instance=GetModuleHandleW(nullptr);
    WNDCLASSEXW wc{}; wc.cbSize=sizeof(wc); wc.lpfnWndProc=windowProc;
    wc.hInstance=instance; wc.hCursor=LoadCursor(nullptr,IDC_ARROW); wc.lpszClassName=kWindowClass;
    if (!RegisterClassExW(&wc)) return 3;
    oracleWindow=CreateWindowExW(WS_EX_TOPMOST,kWindowClass,L"Offline material oracle",WS_POPUP,
        0,0,kWidth,kHeight,nullptr,nullptr,instance,nullptr);
    if(!oracleWindow) return 4;
    ShowWindow(oracleWindow,SW_SHOW); UpdateWindow(oracleWindow); SetForegroundWindow(oracleWindow);
    RendererConfig config; config.windowHandle=oracleWindow; config.width=kWidth; config.height=kHeight;
    Renderer_Init(config);
    if(Renderer_IsImGuiEnabled()) Renderer_ToggleImGui();
    const PBRVertex v[]={
        {{-.5f,-.5f,0},{0,0,1},{0,1},{1,0,0,1}},
        {{ .5f,-.5f,0},{0,0,1},{1,1},{1,0,0,1}},
        {{ .5f, .5f,0},{0,0,1},{1,0},{1,0,0,1}},
        {{-.5f, .5f,0},{0,0,1},{0,0},{1,0,0,1}}};
    const uint16_t idx[]={0,1,2,2,3,0};
    oracleVB=Renderer_CreateBuffer(BufferType::Vertex,sizeof(v),v);
    oracleIB=Renderer_CreateBuffer(BufferType::Index,sizeof(idx),idx);
    const Mat4 view=mat4LookAt({0,0,10},{0,0,0},{0,1,0});
    const Mat4 proj=mat4Perspective(radians(50.f),float(kWidth)/kHeight,.1f,100.f);
    memcpy(oracleCamera.viewMatrix,view.m,64); memcpy(oracleCamera.projMatrix,proj.m,64);
    oracleCamera.position[2]=10;
    for(int i=0;i<3;i++) {
        oracleEnvironment.sunColor[i]=0;
        oracleSky.sunlightColor[i]=0; oracleSky.ambientColor[i]=0;
    }
    oracleEnvironment.ambientIntensity=0;
    oracleSky.cloudDensity=0; oracleSky.starBrightness=0;
    Renderer_ProcessTextureQueue();
    return 0;
}
ORACLE_API int oracle_select(const uint8_t*,const uint8_t*,int);
ORACLE_API int oracle_depth(const char*);
static bool oracleSceneGraph = false;
ORACLE_API void oracle_scenegraph(int on) { oracleSceneGraph=on!=0; Renderer_SceneSetEnabled(oracleSceneGraph); }
ORACLE_API void oracle_live_resolve(int on) { oracleLiveResolve=on!=0; }
ORACLE_API void oracle_stale_once() { memcpy(oraclePrevious,oracleMats,sizeof(oracleMats));oracleStaleFrames=1; }
ORACLE_API int oracle_upload_refine(const uint8_t* uuid,const uint8_t* rgba,int w,int h) {
    return Renderer_QueueTextureUpload(uuid,rgba,w,h,4,0,1,true,false)?1:0;
}
ORACLE_API void oracle_frames(int count) {
    for(int f=0;f<count;f++) {
        MSG msg{}; while(PeekMessageW(&msg,nullptr,0,0,PM_REMOVE)) { TranslateMessage(&msg); DispatchMessageW(&msg); }
        Renderer_PrepareFrame(); Renderer_BeginFrame();
        Renderer_ProcessTextureQueue();
        if(oracleLiveResolve) for(int s=0;s<oracleSlots;s++)
            oracle_select(oracleRequested[s],oracleTE[s],s);
        Renderer_SetHasExternalUI(true); Renderer_ClearDraws();
        Renderer_SetCamera(oracleCamera); Renderer_SetEnvironment(oracleEnvironment);
        Renderer_SetSkyParams(oracleSky); Renderer_SetLights(nullptr,0);
        BloomSettings bloom; bloom.enabled=true; bloom.threshold=1; bloom.intensity=2.5f;
        Renderer_SetBloomSettings(bloom); Renderer_SetExposure(1);
        for(int s=0;s<oracleSlots;s++) if(oracleMats[s]) {
            DrawCommand dc; memset(&dc,0,sizeof(dc)); dc.vertexBuffer=oracleVB; dc.indexBuffer=oracleIB; dc.indexCount=6;
            dc.material=oracleStaleFrames>0 ? oraclePrevious[s] : oracleMats[s];
            oracleDrawn[s]=dc.material;
            float x=-6.8f+(s%8)*1.94f, y=3.8f-(s/8)*1.08f;
            Mat4 m=scaledTranslated(x,y,0,1.35f,.65f); memcpy(dc.modelMatrix,m.m,64);
            dc.worldCenter[0]=x; dc.worldCenter[1]=y; dc.worldRadius=1;
            dc.renderLayer=oracleLayers[s];
            if(oracleSceneGraph) Renderer_SceneAddMultiWithHash(1000+s,&dc,1,1000+s);
            else Renderer_SubmitDraws(&dc,1);
        }
        Renderer_EndFrame(); ++oracleFrame;
        if(oracleStaleFrames>0)--oracleStaleFrames;
    }
}
ORACLE_API int oracle_upload(const uint8_t* uuid,const uint8_t* rgba,int w,int h) {
    bool queued=Renderer_QueueTextureUpload(uuid,rgba,w,h,4,0,1,true,true);
    return queued?1:0;
}
ORACLE_API uint64_t oracle_texture(const uint8_t* uuid) { return Renderer_LookupTexture(uuid); }
ORACLE_API void oracle_destroy(const uint8_t* uuid) { Renderer_DestroyTextureByUUID(uuid); }

ORACLE_API uint64_t oracle_view(uint64_t h) { return Renderer_ResolveTextureView(h); }
// Observe the actual table after the production Haskell event adapter and FFI.
#include "table_contract.h"
#include "abi_layout_contract.h"
ORACLE_API uint32_t oracle_table_schema() { return material_oracle::tableSchema; }
ORACLE_API uint32_t oracle_table_float_count() { return material_oracle::tableFloatCount; }
ORACLE_API int oracle_table_v2(const uint8_t* uuid, uint32_t schema,
                               float* out, uint32_t capacity) {
    const int error = material_oracle::checkTableRequest(schema, out, capacity);
    if (error) return error;
    if (!uuid) return material_oracle::tableBadPointer;
    UUID128 key; memcpy(key.d,uuid,16);
    auto it=g_gltfMatTable.find(key); if(it==g_gltfMatTable.end()) return 0;
    return material_oracle::writeTable(it->second.core, schema, out, capacity);
}
ORACLE_API uint32_t oracle_extension_float_count() { return material_oracle::extensionFloatCount; }
ORACLE_API int oracle_extensions_v2(const uint8_t* uuid, uint32_t schema,
                                    float* out, uint32_t capacity) {
    const int error = material_oracle::checkTableRequest(schema, out, capacity,
                                                        material_oracle::extensionFloatCount);
    if (error) return error;
    if (!uuid) return material_oracle::tableBadPointer;
    UUID128 key; memcpy(key.d,uuid,16);
    auto it=g_gltfMatTable.find(key); if(it==g_gltfMatTable.end()) return 0;
    return material_oracle::writeExtensions(it->second.core, schema, out, capacity);
}
// Real face resolver and material-cache transaction; no reimplementation of either.
ORACLE_API int oracle_select(const uint8_t* matID,const uint8_t* teID,int slot) {
    if(slot<0 || slot>=64) return -1;
    memmove(oracleRequested[slot],matID,16);memmove(oracleTE[slot],teID,16);
    CSceneObject obj{}; obj.localId=1000+slot; obj.pcode=9;
    obj.renderMaterialCount=1; obj.renderMaterialFaces[0]=0;
    memcpy(obj.renderMaterialUUIDs[0],matID,16);
    obj.texIdCount=1; memcpy(obj.textureIDs[0],teID,16);
    uint8_t tex[16]{}, has=0, was=0, source=0; float xf[5]{};
    const GltfMatC* core=nullptr;
    getFaceTextureUUID(obj,0,tex,&has,xf,&was,&source,&core);
    CTextureEntry te{}; te.colorR=te.colorG=te.colorB=te.colorA=1;
    te.scaleS=te.scaleT=1;
    auto material=getOrCreateMaterial(tex,&te,false,false,false,has,xf,false,core);
    // Exercise both shipping emission routes, not just the resolver.
    obj.faceCount=1; obj.faceData[0]=te;
    obj.scaleX=obj.scaleY=obj.scaleZ=1;
    const Mat4 identity=Mat4::identity();
    DrawCommand_C emitted{}; uint32_t emittedCount=0;
    const uint32_t starts[1]={0}, counts[1]={6};
    if(slot%2==0)
        emitSingleDraw(&emitted,emittedCount,1,oracleVB,oracleIB,6,obj,identity.m,0,0,0,1,StaticLinkSnapshot{});
    else
        emitPerFace(&emitted,emittedCount,1,oracleVB,oracleIB,starts,counts,1,obj,identity.m,0,0,0,1,StaticLinkSnapshot{});
    if(emittedCount && emitted.material!=material) return -3;
    if(core && !emittedCount) return -4;
    oraclePbr[slot]=core?1:0;
    oracleMats[slot]=emittedCount ? emitted.material : 0;
    oracleLayers[slot]=emittedCount && emitted.renderLayer==1 ? RenderLayer::Transparent : RenderLayer::Opaque;
    oracleSlots=std::max(oracleSlots,slot+1);
    printf("[ORACLE-SELECT] slot=%d source=%u pbr=%d material=%llu\n",slot,source,core?1:0,(unsigned long long)material);
    fflush(stdout);
    return core?1:0;
}
ORACLE_API void oracle_clear() { oracleSlots=0; memset(oracleMats,0,sizeof(oracleMats)); }
ORACLE_API int oracle_capture(const char* path) {
    int n=MultiByteToWideChar(CP_UTF8,0,path,-1,nullptr,0);
    std::vector<wchar_t> wide(n); MultiByteToWideChar(CP_UTF8,0,path,-1,wide.data(),n);
    return captureClientPng(oracleWindow,wide.data())?1:0;
}
ORACLE_API void oracle_shutdown() {
    Renderer_DestroyBuffer(oracleVB); Renderer_DestroyBuffer(oracleIB);
    Renderer_Shutdown();
    if(IsWindow(oracleWindow)) DestroyWindow(oracleWindow);
    UnregisterClassW(kWindowClass,GetModuleHandleW(nullptr));
    Gdiplus::GdiplusShutdown(oracleGdi);
}

ORACLE_API void oracle_lighting(int on) {
    oracleEnvironment.ambientIntensity=on ? 0.35f : 0;
    for(int i=0;i<3;i++) {
        oracleEnvironment.sunColor[i]=on ? 1.0f : 0;
        oracleEnvironment.sunDirection[i]=(i==2 ? 1.0f : 0);
        oracleSky.sunlightColor[i]=on ? 1.0f : 0;
        oracleSky.ambientColor[i]=on ? 0.35f : 0;
        oracleSky.sunDirection[i]=(i==2 ? 1.0f : 0);
    }
}
#include "population_witness.inc"

ORACLE_API int oracle_snapshot(const char* prefix) {
    if(!oracle_depth(prefix))return 0; // joins exact submitted job before composed PNG
    if(!oracle_capture((std::string(prefix)+".png").c_str()))return 0;
    FILE* out=fopen((std::string(prefix)+".routes.json").c_str(),"wb");if(!out)return 0;
    fprintf(out,"{\"submitted_frame\":%d,\"slots\":[",oracleFrame);
    for(int s=0;s<oracleSlots;s++) {
        fprintf(out,"%s{\"slot\":%d,\"pbr\":%d,\"selected\":%llu,\"drawn\":%llu,\"layer\":%d,\"uuid_hex\":\"",
            s?",":"",s,oraclePbr[s],(unsigned long long)oracleMats[s],(unsigned long long)oracleDrawn[s],int(oracleLayers[s]));
        for(int b=0;b<16;b++)fprintf(out,"%02x",oracleRequested[s][b]);
        fputs("\"}",out);
    }
    fputs("]}",out);fclose(out);return 1;
}
#include "j1_observers.inc"
