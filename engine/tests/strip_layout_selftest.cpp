// Link against the production renderer dispatcher and ImGui (no Vulkan window).
// NOTE (2026-12-05): no CMake target builds this file (unwired since fea9db851, 2026-09-12), so its checks
// gate nothing. The bottom bar island rule is proven by ui-bottom-floor-cpp-selftest (ui_bottom_floor.h).
#define RENDERER_DLL_EXPORT
#include "renderer_c_api.h"
#include "imgui.h"
#include "imgui_internal.h"
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>

static void check(bool ok, const char* message) {
    if (!ok) { std::fprintf(stderr,"FAIL %s\n",message); std::exit(1); }
}
static UICommand_C command(unsigned type, const char* text="", float x=0, float y=0) {
    UICommand_C c{}; c.type=type; c.f[0]=x; c.f[1]=y;
    if (type==UI_SET_WINDOW_POS || type==UI_SET_WINDOW_SIZE) c.f[2]=1;
    std::strncpy(c.text,text,sizeof(c.text)-1); return c;
}
struct Bounds {
    float top=1e9f, bottom=-1e9f;
    unsigned count=0;
    void add(float y) { top=ImMin(top,y); bottom=ImMax(bottom,y); ++count; }
};
int main() {
    ImGui::CreateContext();
    auto& io=ImGui::GetIO(); io.IniFilename=nullptr; io.DisplaySize={3840,2160}; io.DeltaTime=1.f/60;
    io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
    check(io.Fonts->AddFontFromFileTTF("fonts/Inter.ttf",20)!=nullptr,"production font loads");
    auto& style=ImGui::GetStyle();
    style.FramePadding={15,7.5}; style.ItemSpacing={12,9}; style.WindowPadding={18,15};
    const ImGuiStyle baseline=style;
    for (float scale : {1.f,1.5f,2.f,.5f,.75f}) {
        style=baseline; style.ScaleAllSizes(scale); style.FontScaleMain=scale;
        renderer_set_ui_scale(scale);
        const float status=std::ceil(24*1.5f*scale), toolbar=std::ceil(23*1.5f*scale);
        std::vector<UICommand_C> cmds{
            command(UI_SET_WINDOW_POS,"",0,35), command(UI_SET_WINDOW_SIZE,"",3840,status),
            command(UI_BEGIN_WINDOW,"##statsbar"), command(UI_TEXT,"Hg"), command(UI_SAME_LINE),
            command(UI_BUTTON,"Hg"), command(UI_SAME_LINE), command(UI_TEXT,"Hg"), command(UI_END_WINDOW),
            command(UI_SET_WINDOW_POS,"",0,2160-toolbar), command(UI_SET_WINDOW_SIZE,"",3840,toolbar+1),
            command(UI_BEGIN_WINDOW,"##toolbar"), command(UI_BUTTON,"Hg"), command(UI_END_WINDOW)};
        for (unsigned frame=0;frame<4;++frame) {
            ImGui::NewFrame(); UIEvent_C events[8]{};
            renderer_submit_ui(cmds.data(),static_cast<uint32_t>(cmds.size()),events,8);
            for (const char* name : {"##statsbar","##toolbar"}) {
                auto* w=ImGui::FindWindowByName(name); check(w,"strip emitted");
                if (frame==3) {
                    Bounds button, label, text;
                    const ImU32 bc=ImGui::GetColorU32(ImGuiCol_Button);
                    const ImU32 lc=ImGui::GetColorU32(ImVec4(.130f,.270f,.420f,1.f));
                    const ImU32 tc=ImGui::GetColorU32(ImGuiCol_Text);
                    for (const auto& v : w->DrawList->VtxBuffer) {
                        if (v.col==bc) button.add(v.pos.y);
                        if (v.col==lc) label.add(v.pos.y);
                        if (v.col==tc) text.add(v.pos.y);
                    }
                    check(button.count && label.count,"button frame and label emitted");
                    const bool top=std::strcmp(name,"##statsbar")==0;
                    // BOTTOM BAR ISLAND (owner 12-05): the toolbar is only its centred row wide; the
                    // status strip keeps the full width.
                    if (top) check(w->Size.x==3840,"status strip keeps the full width");
                    else check(w->Size.x<400 && std::fabs(w->Pos.x+w->Size.x*.5f-1920)<=1 && w->Pos.y==2160-toolbar,
                               "toolbar is a centred island, y unchanged");
                    const float mid=w->Pos.y+(top?status:toolbar)*.5f;
                    const float error=std::fabs((button.top+button.bottom)*.5f-mid);
                    std::printf("STRIP scale=%.2f %s center-error=%.2f label=[%.1f,%.1f] text=[%.1f,%.1f]\n",
                                scale,name,error,label.top,label.bottom,text.top,text.bottom);
                    check(error<=.51f,"button vertically centered in visible bar");
                    check(label.top>=w->InnerClipRect.Min.y && label.bottom<=w->InnerClipRect.Max.y,"label fits bar");
                    if (top) check(text.count && std::fabs(text.top-label.top)<=1 &&
                                   std::fabs(text.bottom-label.bottom)<=1,"text and buttons share centered baseline");
                }
            }
            ImGui::SetNextWindowSize({800,600}); ImGui::Begin("Movable");
            check(ImGui::GetWindowSize().x==800 && ImGui::GetWindowSize().y==600,"movable geometry preserved");
            check(ImGui::GetFontSize()==20*scale,"movable font scale preserved"); ImGui::End();
            ImGui::Render();
            for (auto* t : ImGui::GetPlatformIO().Textures)
                if (t->Status==ImTextureStatus_WantCreate || t->Status==ImTextureStatus_WantUpdates) {
                    t->SetTexID(1); t->SetStatus(ImTextureStatus_OK);
                }
        }
    }
    // ISLAND FALLBACK: a row wider than the strip the panel sent keeps that full width (its labels
    // shrink inside it, the 12-05 centred-row rule).
    {
        std::vector<UICommand_C> narrow{command(UI_SET_WINDOW_POS,"",100,2000), command(UI_SET_WINDOW_SIZE,"",120,40),
            command(UI_BEGIN_WINDOW,"##toolbar")};
        for (int b=0;b<8;++b) narrow.push_back(command(UI_BUTTON,"Inventory"));
        narrow.push_back(command(UI_END_WINDOW));
        for (unsigned frame=0;frame<3;++frame) {
            ImGui::NewFrame(); UIEvent_C events[8]{};
            renderer_submit_ui(narrow.data(),static_cast<uint32_t>(narrow.size()),events,8);
            auto* w=ImGui::FindWindowByName("##toolbar");
            if (frame==2) check(w && w->Size.x==120 && w->Pos.x==100,"row wider than the strip keeps the full strip");
            ImGui::Render();
            for (auto* t : ImGui::GetPlatformIO().Textures)
                if (t->Status==ImTextureStatus_WantCreate || t->Status==ImTextureStatus_WantUpdates) {
                    t->SetTexID(1); t->SetStatus(ImTextureStatus_OK);
                }
        }
    }
    ImGui::DestroyContext(); std::puts("STRIP-CENTERING: PASS");
}
