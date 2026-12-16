// Real ImGui draw commands, actual production emitter and exact snapshot RHS.
// The old target compiles the byte-frozen6de emitter in a separate test namespace.
#ifdef FG_FROZEN_6DE
#define UiPick Frozen6deUiPick
#include "fixtures/fg_6de_ui_pick_theme.h"
#include "fixtures/fg_6de_snapshot.h"
#undef UiPick
namespace Prod=Frozen6deUiPick;
#else
#include "../ui_pick_theme.h"
namespace Prod=UiPick;
static float FgCapturedSnapshot(){return UiPick::FrostFramePercent();}
#endif
#include <cstdio>
#include <cstdlib>
#include <cmath>
static void require(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(2);}}
static unsigned markers(ImDrawData* data){
 unsigned n=0;for(auto* l:data->CmdLists)for(const auto& c:l->CmdBuffer)if(c.GetTexID()==Prod::frostTextureId)n++;return n;
}
static void begin(){
#ifndef FG_FROZEN_6DE
 Prod::BeginFrostFrame();
#endif
 ImGui::NewFrame();
}
static ImDrawData* draw(float next){
 auto* dl=ImGui::GetForegroundDrawList();
 Prod::FrostBackground(dl,ImVec2(10,10),ImVec2(100,100),0,0);
 Prod::frostPercent=next; // same-frame slider edit AFTER one panel was emitted
 Prod::FrostBackground(dl,ImVec2(110,10),ImVec2(200,100),0,0);
 ImGui::Render();return ImGui::GetDrawData();
}
int main(){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.IniFilename=io.LogFilename=nullptr;
 io.DisplaySize=ImVec2(640,480);io.DeltaTime=1.f/60;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();
 const float changes[][2]={{5,0},{0,5},{5,10},{10,0}};
 for(const auto& change:changes){
  Prod::frostPercent=change[0];begin();auto* data=draw(change[1]);const auto count=markers(data);const auto snap=FgCapturedSnapshot();
  std::printf("transition=%.0f->%.0f markers=%u captured=%.3f framePercent=%.3f\n",change[0],change[1],count,snap,change[0]);std::fflush(stdout);
  require(snap==change[0],"MIDFRAME_SNAPSHOT_MATCHES_EMITTED_AMOUNT");
  require((count>0)==(change[0]>0),"FRAME_MARKERS_MATCH_SNAPSHOT");
#ifndef FG_FROZEN_6DE
  if(count){
   require(!Prod::ResolveFrostMarkers(data,0),"UNRESOLVED_MARKER_REFUSES_BEFORE_VULKAN");
   require(Prod::ResolveFrostMarkers(data,ImTextureID(0x101)),"REAL_BINDING_RESOLVES");
   require(markers(data)==0,"NO_SENTINEL_REACHES_BACKEND");
  }else require(Prod::ResolveFrostMarkers(data,0),"ZERO_FRAME_NEEDS_NO_DESCRIPTOR");
#endif
  begin();data=draw(change[1]);require(FgCapturedSnapshot()==change[1],"EDIT_APPLIES_NEXT_FRAME");
  require((markers(data)>0)==(change[1]>0),"NEXT_FRAME_MARKERS");
 }
 Prod::ForgetMaterials();ImGui::DestroyContext();
 std::puts("PASS actual draw-stream5->0/0->5/5->10/10->0 frame snapshot, next-frame uptake, unresolved marker refusal");
}
