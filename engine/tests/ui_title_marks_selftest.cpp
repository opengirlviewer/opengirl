// The marks on a title bar (minimize, maximize, X) can be seen, at rest and under the mouse: 3:1 or better, measured on
// the triangles ImGui really emits. CPU only. Before the fix CottageGirl fails: 2.1:1 at rest, the X 1.7:1 hovered.
#include "../ui_pick_theme.h"
#include "../ui_window_chrome.h"
#include <cstdio>
// Both looks: the one on master and the one before 12-27 (OpenSuite still draws with it).
static int bad=0;
static void check(int th,const char* mark,bool hover,ImVec4 ink,ImVec4 under){
 const float c=UiPick::Contrast(ink,under);const bool ok=ink.w==1.f&&c>=3.f;bad+=!ok;
 std::printf("%s theme=%d %s %s %.2f:1\n",ok?"ok  ":"FAIL",th,mark,hover?"under the mouse":"at rest",c);
}
int main(){
 int seen=0;
 for(bool look:{false,true})for(int th=0;th<3;++th)for(bool hover:{false,true}){
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(800,600);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
  io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();
  UiPick::lookWanted=look;UiPick::Apply(th);
  const char* name[4]={"minimize","maximize","restore","X"};
  for(int mark=0;mark<4;++mark)for(int frame=0;frame<4;++frame){
   const ImRect box(100,100,120,120);
   io.AddMousePosEvent(hover?110.f:-100.f,hover?110.f:-100.f);
   ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(0,0));ImGui::SetNextWindowSize(ImVec2(400,300));
   ImGui::Begin("w",nullptr,ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoMove);
   ImGuiWindow* w=ImGui::GetCurrentWindow();const int v0=w->DrawList->VtxBuffer.Size;
   if(mark<3)UiChrome::button(w,name[mark],box,UiChrome::Icon(mark));
   else{   // as RenderWindowTitleBarContents: Cottage pushes its cream title ink
    ImGui::PushStyleColor(ImGuiCol_Text,UiPick::TitleInk());
    ImGui::CloseButton(ImGui::GetID("x"),box.Min);ImGui::PopStyleColor();
   }
   const int v1=w->DrawList->VtxBuffer.Size;
   if(frame==3&&v1>v0){
    // Under the mouse the plate is drawn first, the mark after it. Skip the soft fringe of a line (alpha 0).
    ImVec4 ink(0,0,0,0);
    for(int v=v1-1;v>=v0&&ink.w==0;--v)ink=ImGui::ColorConvertU32ToFloat4(w->DrawList->VtxBuffer[v].col);
    const ImVec4 under=hover?ImGui::ColorConvertU32ToFloat4(w->DrawList->VtxBuffer[v0].col)
                            :UiPick::lookOn?UiPick::Hex(UiPick::L().titleBot):ImGui::GetStyleColorVec4(ImGuiCol_TitleBgActive);
    check(th,name[mark],hover,ink,under);++seen;
   }
   ImGui::End();ImGui::Render();
  }
  UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 if(seen!=48){std::fprintf(stderr,"FAIL only %d of 48 marks were drawn\n",seen);return 1;}
 if(bad){std::fprintf(stderr,"%d marks can't be seen\n",bad);return 1;}
 puts("PASS ui-title-marks: 48 marks at 3:1 or better");return 0;
}
