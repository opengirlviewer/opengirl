#include "../renderer_c_api.h"
#include "../ui_components.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include <array>
static void require(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(1);}}
static UICommand_C op(UiKit::Op kind,uint32_t id=0,const char* text="",float a=0,float b=0,float c=0){
 UICommand_C x{};x.type=UI_COMPONENT;x.id=id;x.f[0]=float(kind);x.f[1]=a;x.f[2]=b;x.f[3]=c;
 std::snprintf(x.text,sizeof(x.text),"%s",text);return x;
}
int main(int argc,char** argv){
 const bool oldPlacement=argc>1&&std::strcmp(argv[1],"--legacy-placement")==0;
 int failures=0;
 for(int theme=0;theme<3;++theme){
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1440,810);io.DeltaTime=1.f/60;
  io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
  auto* body=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/segoeui.ttf",20);
  auto* bold=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/seguisb.ttf",20);require(body&&bold,"native font files");
  std::array<float,5> previous{};bool havePrevious=false;
  float scrollToDetails=0;bool detailSeen=false,profileSeen=false,manualMovePreserved=false;
  ImVec2 lastPos;
  for(int frame=0;frame<24;++frame){
   const float scale=frame<5?1.f:2.f;
   ImGui::GetStyle()=ImGuiStyle();UiPick::Apply(theme);ImGui::GetStyle().ScaleAllSizes(1.5f*scale);ImGui::GetStyle().FontScaleMain=scale;
   ImGui::NewFrame();UiKit::Context k;UIEvent_C events[16]{};uint32_t count=0;char input[256]="synthetic",last[256]{};
   auto run=[&](UICommand_C x){k.dispatch(x,body,bold,input,last,events,count,16);};
   run(op(UiKit::KitStatusBegin,0,"",scale));
   ImGui::SetNextWindowPos(ImVec2(0,35),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(1440,0),ImGuiCond_Always);
   ImGui::Begin("##reflow-status",nullptr,ImGuiWindowFlags_AlwaysAutoResize|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoSavedSettings);
   run(op(UiKit::KitStatusButton,7058,"OpenGirl",1,0,26));
   for(const char* t:{"Example Social Island Name","New Resident Help Area","12:52 UTC","Session 0h 18m","33 fps","31.1 ms","1234 obj","26 nearby"})run(op(UiKit::KitStatusText,0,t));
   for(const char* t:{"-DD","DD 128 m","+DD","HUDs on","Text on","SLURL","Home","Alerts"})run(op(UiKit::KitStatusButton,7059,t,1,0,26));
   const float statusBottom=ImGui::GetWindowPos().y+ImGui::GetWindowHeight();
   ImGui::End();run(op(UiKit::KitStatusEnd));
   const float width=ImMin(1040*scale,1400.f),y=statusBottom+(scale>1.1f?10:34);
   const float bottom=810-std::ceil(23*1.5f*scale),height=ImMax(1.f,ImMin(680*scale,bottom-y-8));
   const std::array<float,5> key={scale,(1440-width)/2,y,width,height};
   const bool changed=!havePrevious||key!=previous;previous=key;havePrevious=true;
   run(op(UiKit::KitStyleBegin,0,"",scale));
   ImGui::SetNextWindowPos(ImVec2(key[1],y),changed&&!oldPlacement?ImGuiCond_Always:ImGuiCond_FirstUseEver);
   ImGui::SetNextWindowSize(ImVec2(width,height),changed&&!oldPlacement?ImGuiCond_Always:ImGuiCond_FirstUseEver);
   UiKit::font(bold,15);
   ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(12*scale,ImMax(0.f,(54*scale-ImGui::GetFontSize())*.5f)));
   ImGui::Begin("People reflow fixture",nullptr,ImGuiWindowFlags_NoSavedSettings);
   ImGui::PopStyleVar();ImGui::PopFont();
   if(changed&&!oldPlacement)ImGui::SetScrollY(0);
   if(frame==11){lastPos=ImGui::GetWindowPos();ImGui::SetWindowPos(ImVec2(lastPos.x+2,lastPos.y));}
   if(frame==12&&!oldPlacement)manualMovePreserved=std::fabs(ImGui::GetWindowPos().x-(lastPos.x+2))<1;
   if(frame>=9&&frame<=10){
    bool fits=ImGui::GetWindowPos().y>=statusBottom&&ImGui::GetWindowPos().y+ImGui::GetWindowHeight()<=bottom+.5f;
    if(oldPlacement){if(!fits)++failures;}else require(fits,"live scale change keeps People outside both bars");
   }
   run(op(UiKit::KitToolbarBegin));run(op(UiKit::KitSearchField,31011,"Search",200));
   if(frame==10&&!oldPlacement)require(ImGui::GetItemRectMin().y>=statusBottom&&ImGui::GetItemRectMax().y<=bottom,"search visible after live reflow");
   ImGui::SameLine();run(op(UiKit::KitButton,31020,"Filters",1,94,40));ImGui::SameLine();run(op(UiKit::KitButton,31000,"Search",0,86,40));run(op(UiKit::KitToolbarEnd));
   run(op(UiKit::KitTabsBegin));
   for(int i=0;i<4;++i)run(op(UiKit::KitTab,31030+i,i==0?"All  101":i==1?"Online  0":i==2?"Friends  0":"Nearby  0",i==0));
   run(op(UiKit::KitHeaderMeta,0,"101 received"));ImGui::SameLine();run(op(UiKit::KitChoiceBegin,31040,"Name A-Z",160));run(op(UiKit::KitChoiceEnd));run(op(UiKit::KitTabsEnd));
   run(op(UiKit::KitBodyBegin));run(op(UiKit::KitListBegin));run(op(UiKit::KitListHeading,0,"Name",1));
   for(int i=0;i<12;++i){run(op(UiKit::KitRow,1200000000+i,"Synthetic Resident",i==0,0));run(op(UiKit::KitIdentityUsername,0,"synthetic.resident"));run(op(UiKit::KitIdentityInitials,0,"SR"));}
   run(op(UiKit::KitListEnd));
   const float detailInPage=ImGui::GetCursorScreenPos().y-ImGui::GetCurrentWindow()->ParentWindow->Pos.y+ImGui::GetCurrentWindow()->ParentWindow->Scroll.y;
   run(op(UiKit::KitDetailBegin));run(op(UiKit::KitDetailIdentity,0,"Synthetic Resident",0,0));run(op(UiKit::KitIdentityUsername,0,"synthetic.resident"));run(op(UiKit::KitIdentityInitials,0,"SR"));
   if(frame>=17)detailSeen=detailSeen||ImGui::IsItemVisible();
   run(op(UiKit::KitMetaLabel,0,"Born"));run(op(UiKit::KitMetaValue,0,"Synthetic date"));
   run(op(UiKit::KitText,0,"Synthetic CPU layout only; no backend data or actions.",1));
   run(op(UiKit::KitActionsBegin));run(op(UiKit::KitButton,1200000100,"View Profile",0,-1,36));
   if(frame>=17)profileSeen=profileSeen||ImGui::IsItemVisible();
   run(op(UiKit::KitDetailEnd));run(op(UiKit::KitBodyEnd));run(op(UiKit::KitFooterBegin));run(op(UiKit::KitFooterLabel,0,"Selected: Synthetic Resident"));run(op(UiKit::KitFooterEnd));
   if(frame==15){scrollToDetails=detailInPage-110;ImGui::SetScrollY(scrollToDetails);}
   if(frame==19)ImGui::SetScrollY(ImGui::GetScrollMaxY());
   if(frame==22&&!oldPlacement)require(ImGui::GetScrollMaxY()>0,"narrow page has a real outer scroll range");
   ImGui::End();run(op(UiKit::KitStyleEnd));
   // Exact production preflight used by ColorButtonWrap, including selected labels.
   ImGui::SetNextWindowPos(ImVec2(5,5),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(380,760),ImGuiCond_Always);
   ImGui::Begin("wrapped preferences fixture",nullptr,ImGuiWindowFlags_NoSavedSettings);
   for(const char* label:{"CaliGirl","CottageGirl","GothGirl","0.5x","0.75x","1x","1.5x","2x"}){
    if(std::strcmp(label,"CaliGirl")!=0)ImGui::SameLine();
    UiKit::wrapButton(ImGui::CalcTextSize(label).x+2*ImGui::GetStyle().FramePadding.x);
    ImGui::Button(label);
    if(frame>=9)require(ImGui::GetItemRectMax().x<=ImGui::GetCurrentWindow()->InnerClipRect.Max.x+1,"theme/scale button fits narrow native preferences");
   }
   ImGui::End();ImGui::Render();
   for(auto* texture:ImGui::GetPlatformIO().Textures)if(texture->Status==ImTextureStatus_WantCreate||texture->Status==ImTextureStatus_WantUpdates){texture->SetTexID(1);texture->SetStatus(ImTextureStatus_OK);}
  }
  if(!oldPlacement){require(manualMovePreserved,"stable geometry does not snap user dragging back");require(detailSeen&&profileSeen,"stacked selected details and profile action reachable by page scroll");}
  std::printf("REFLOW theme=%d legacy=%d detail=%d profile=%d drag=%d\n",theme,oldPlacement,detailSeen,profileSeen,manualMovePreserved);
  UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 if(oldPlacement){std::printf("EXPECTED-FAIL legacy placement overlaps status in %d native frames\n",failures);return failures?1:2;}
 std::puts("PASS native live1x-to2x reflow, bounded chrome, scroll-reachable details/actions, preserved drag, wrapped preferences; synthetic CPU fixtures");
 return 0;
}
