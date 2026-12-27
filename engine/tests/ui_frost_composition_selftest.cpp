// CPU-only composition oracle over the ACTUAL ImGui window draw commands.
// No Vulkan, OS window, screenshots, input, login or alternate panel renderer.
#include "../ui_pick_theme.h"
#include <cstdio>
#include <cstdlib>
#include <cmath>
#include <vector>
#include <string>
static void require(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(2);}}
static float cross(ImVec2 a,ImVec2 b,ImVec2 c){return(b.x-a.x)*(c.y-a.y)-(b.y-a.y)*(c.x-a.x);}
static float frostWeight(ImDrawData* data,ImVec2 point){
 float weight=0;
 for(auto* list:data->CmdLists)for(const auto& command:list->CmdBuffer){
  if(command.UserCallback||point.x<command.ClipRect.x||point.y<command.ClipRect.y||point.x>=command.ClipRect.z||point.y>=command.ClipRect.w)continue;
  for(unsigned i=0;i+2<command.ElemCount;i+=3){
   const auto& a=list->VtxBuffer[list->IdxBuffer[command.IdxOffset+i]+command.VtxOffset];
   const auto& b=list->VtxBuffer[list->IdxBuffer[command.IdxOffset+i+1]+command.VtxOffset];
   const auto& c=list->VtxBuffer[list->IdxBuffer[command.IdxOffset+i+2]+command.VtxOffset];
   const float area=cross(a.pos,b.pos,c.pos);if(std::abs(area)<1e-8f)continue;
   const float wa=cross(point,b.pos,c.pos)/area,wb=cross(a.pos,point,c.pos)/area,wc=1-wa-wb;
   if(wa<0||wb<0||wc<0)continue;
   // These samples are blank panel interiors: flat fills use the white texel,
   // all paper/wood pixels are opaque, and the blurred scene output alpha is1.
   const float alpha=(wa*((a.col>>IM_COL32_A_SHIFT)&255)+wb*((b.col>>IM_COL32_A_SHIFT)&255)+wc*((c.col>>IM_COL32_A_SHIFT)&255))/255.f;
   weight=weight*(1-alpha)+(command.GetTexID()==UiPick::frostTextureId?alpha:0);
  }
 }
 return weight;
}
int main(int argc,char** argv){
 const bool negative=argc==2&&std::string(argv[1])=="--opaque-overpaint";
 for(int theme=0;theme<3;++theme)for(float amount:{0.f,5.f,10.f,0.f}){
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.IniFilename=io.LogFilename=nullptr;io.DisplaySize=ImVec2(1000,650);io.DeltaTime=1.f/60;
  io.ConfigFlags|=ImGuiConfigFlags_DockingEnable;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
  io.Fonts->AddFontDefault();UiPick::Apply(theme);UiPick::frostPercent=amount;
  ImVec2 samples[5]{};bool docked=false;unsigned markerCommands=0;
  for(int frame=0;frame<6;++frame){
   UiPick::BeginFrostFrame();ImGui::NewFrame();
   ImGui::SetNextWindowPos(ImVec2(10,10),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(350,260),ImGuiCond_Always);
   ImGui::Begin("Engine",nullptr,ImGuiWindowFlags_NoSavedSettings);
   auto p=ImGui::GetWindowPos();samples[0]=ImVec2(p.x+29.37f,p.y+71.19f);
   ImGui::Dummy(ImVec2(200,170));
   if(negative&&amount>0)ImGui::GetWindowDrawList()->AddRectFilled(ImVec2(p.x+20,p.y+60),ImVec2(p.x+60,p.y+100),IM_COL32(0,0,0,255));
   ImGui::End();

   ImGui::SetNextWindowPos(ImVec2(10,290),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(350,300),ImGuiCond_Always);
   ImGui::Begin("Preferences##hs",nullptr,ImGuiWindowFlags_NoSavedSettings);
   p=ImGui::GetWindowPos();samples[1]=ImVec2(p.x+29.37f,p.y+71.19f);
   ImGui::Dummy(ImVec2(200,90));
   ImGui::BeginChild("##chat_scroll",ImVec2(290,100),ImGuiChildFlags_Borders);
   p=ImGui::GetWindowPos();samples[2]=ImVec2(p.x+29.37f,p.y+41.19f);
   ImGui::Dummy(ImVec2(200,70));ImGui::EndChild();ImGui::End();

   ImGui::SetNextWindowPos(ImVec2(410,10),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(550,570),ImGuiCond_Always);
   ImGui::Begin("Dock host",nullptr,ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoBackground);
   const auto id=ImGui::GetID("Frost dock");
   if(frame==0){ImGui::DockBuilderAddNode(id,ImGuiDockNodeFlags_DockSpace);ImGui::DockBuilderSetNodePos(id,ImVec2(420,40));ImGui::DockBuilderSetNodeSize(id,ImVec2(520,520));ImGui::DockBuilderDockWindow("Docked panel",id);ImGui::DockBuilderFinish(id);}
   ImGui::DockSpace(id,ImVec2(0,0));ImGui::End();
   ImGui::SetNextWindowDockID(id,ImGuiCond_Always);
   ImGui::Begin("Docked panel",nullptr,ImGuiWindowFlags_NoSavedSettings);
   docked=ImGui::IsWindowDocked();p=ImGui::GetWindowPos();samples[3]=ImVec2(p.x+29.37f,p.y+71.19f);
   ImGui::Dummy(ImVec2(250,200));ImGui::End();
   ImGui::SetNextWindowPos(ImVec2(410,590),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(550,50),ImGuiCond_Always);
   ImGui::Begin("##statsbar",nullptr,ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoSavedSettings);
   p=ImGui::GetWindowPos();samples[4]=ImVec2(p.x+29.37f,p.y+21.19f);
   ImGui::Dummy(ImVec2(250,25));ImGui::End();
   ImGui::Render();
   ImTextureID tid=100;for(auto* texture:ImGui::GetPlatformIO().Textures){texture->SetTexID(tid++);texture->SetStatus(ImTextureStatus_OK);}
   if(frame==5){
    require(docked,"actual docked panel fixture");
    auto* draw=ImGui::GetDrawData();
    for(auto* list:draw->CmdLists)for(const auto& cmd:list->CmdBuffer)if(cmd.GetTexID()==UiPick::frostTextureId)++markerCommands;
    require((amount==0)==(markerCommands==0),"zero emits no blur texture command; positive emits actual scene binding");
    for(int i=0;i<5;++i){
     const float weight=frostWeight(draw,samples[i]);
     std::printf("theme=%d percent=%.0f panel=%d actualBlurContribution=%.6f\n",theme,amount,i,weight);
     // A theme with a new look: a page and a card each show the user's number times their own factor (card factor 0 = solid).
     const auto& look=UiPick::looks[theme];float want=amount*.01f;
     if(UiPick::lookOn&&i==2&&look.cardLine)want=ImMin(want*look.cardScene,UiLook::MaxPageScene);
     else if(UiPick::lookOn&&i<4&&look.pageTop)want=ImMin(want*look.pageScene,UiLook::MaxPageScene);
     require(std::abs(weight-want)<=1.01f/255.f,"complete native panel draw stream preserves requested percent once");
    }
   }
  }
  require(UiFrost::schedule(amount,markerCommands>0)==(amount>0),"actual draw binding agrees with production pass scheduling");
  UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 std::puts("PASS actual native Engine/normal/child/docked/status draw-stream composition for each theme at0/5/10/0; zero has no blur binding");
}
