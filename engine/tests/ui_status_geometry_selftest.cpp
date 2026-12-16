#include "../renderer_c_api.h"
#include "../ui_components.h"
#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <vector>
#include <cmath>
struct Button {uint32_t id;ImRect bounds;};
struct Row {float y,bottom;std::vector<Button> buttons;};
static void require(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(2);}}
int main(int argc,char** argv){
 require(argc>=5,"usage: fixture.bin theme scale requireCentered(0/1)");
 const int theme=std::atoi(argv[2]);const float scale=std::strtof(argv[3],nullptr);const bool demand=std::atoi(argv[4])!=0;
 const bool grouped=argc>5&&std::atoi(argv[5])!=0;
 require(theme>=0&&theme<=2&&scale>=.5f&&scale<=3,"theme/scale");
 std::ifstream file(argv[1],std::ios::binary|std::ios::ate);require(bool(file),"fixture readable");
 const auto bytes=file.tellg();require(bytes>0&&bytes%sizeof(UICommand_C)==0&&bytes<4096*sizeof(UICommand_C),"wire fixture size");
 std::vector<UICommand_C> commands(size_t(bytes)/sizeof(UICommand_C));file.seekg(0);file.read((char*)commands.data(),bytes);
 for(const auto& c:commands)require(c.text[127]==0,"bounded native text");
 ImGui::CreateContext();auto& io=ImGui::GetIO();float fixtureWidth=1440;for(const auto& c:commands)if(c.type==UI_SET_WINDOW_SIZE){fixtureWidth=c.f[0];break;}
 io.DisplaySize=ImVec2(fixtureWidth,fixtureWidth>=2880?1620:810);io.DeltaTime=1.f/60;
 io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
 auto* body=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/segoeui.ttf",20);
 auto* bold=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/seguisb.ttf",20);require(body&&bold,"native fonts");
 ImRect bar;std::vector<Row> measured;bool modern=false;int outputEvents=0;
 std::vector<ImRect> dd,finance;bool flex=false;float dotContrast=0,accentContrast=0;
 for(int frame=0;frame<10;++frame){
  ImGui::GetStyle()=ImGuiStyle();UiPick::Apply(theme);ImGui::GetStyle().ScaleAllSizes(1.5f*scale);ImGui::GetStyle().FontScaleMain=scale;
  ImGui::NewFrame();UiKit::Context kit;UIEvent_C events[64]{};uint32_t n=0;char input[256]{},last[256]{};std::vector<Row> rows;std::vector<ImRect> ddFrame,financeFrame;bool inFinance=false;
  for(const auto& c:commands){
   switch(c.type){
    case UI_SET_WINDOW_POS:ImGui::SetNextWindowPos(ImVec2(c.f[0],c.f[1]),ImGuiCond_Always);break;
    case UI_SET_WINDOW_SIZE:ImGui::SetNextWindowSize(ImVec2(c.f[0],c.f[1]),ImGuiCond_Always);break;
    case UI_BEGIN_WINDOW:
     ImGui::Begin(c.text,nullptr,ImGuiWindowFlags_AlwaysAutoResize|ImGuiWindowFlags_NoSavedSettings|
       ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoResize|ImGuiWindowFlags_NoMove|ImGuiWindowFlags_NoScrollbar);break;
    case UI_END_WINDOW:
     bar=ImRect(ImGui::GetWindowPos(),ImVec2(ImGui::GetWindowPos().x+ImGui::GetWindowWidth(),ImGui::GetWindowPos().y+ImGui::GetWindowHeight()));
     ImGui::End();break;
    case UI_COMPONENT:{
     const auto op=UiKit::Op(int(c.f[0]));
     kit.dispatch(c,body,bold,input,last,events,n,64,&c+1,uint32_t(commands.data()+commands.size()-(&c+1)));
     if(op==UiKit::KitStatusBegin){
      modern=kit.modernStatus;
      dotContrast=UiPick::Contrast(kit.strip.activeDot(),ImGui::GetStyleColorVec4(ImGuiCol_Button));
      accentContrast=UiPick::Contrast(UiPick::Hex(UiPick::P().accent),ImGui::GetStyleColorVec4(ImGuiCol_Button));
      if(modern)require(UiPick::Contrast(kit.strip.activeDot(),ImGui::GetStyleColorVec4(ImGuiCol_Button))>=3.f,
        "active state dot remains visible on accepted palette control fill");
     }
     if(op==UiKit::KitStatusSeparator&&c.f[1]>0){
      if(int(c.f[1])==1)inFinance=c.f[2]==14;
      if(int(c.f[1])==2)inFinance=false;
      break; // layout directive has no new item bounds
     }
     if(op==UiKit::KitStatusText||op==UiKit::KitStatusButton||op==UiKit::KitStatusSeparator){
      const ImRect b(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
      if(modern&&((op==UiKit::KitStatusText&&(std::string(c.text)=="DD"||
         (c.f[1]==3&&std::string(c.text).find("\tm")!=std::string::npos)))||
         (op==UiKit::KitStatusButton&&(c.id==7013||c.id==7014))))ddFrame.push_back(b);
      if(inFinance&&op==UiKit::KitStatusText)financeFrame.push_back(b);
      const float rowY=ImGui::GetCurrentWindow()->DC.CursorPosPrevLine.y;
      auto row=std::find_if(rows.begin(),rows.end(),[&](const Row& r){return std::fabs(r.y-rowY)<.1f;});
      if(row==rows.end()){rows.push_back({rowY,b.Max.y,{}});row=rows.end()-1;}else row->bottom=ImMax(row->bottom,b.Max.y);
      if(op==UiKit::KitStatusButton)row->buttons.push_back({c.id,b});
      require(b.Min.x>=ImGui::GetWindowPos().x-.01f&&
        b.Max.x<=ImGui::GetWindowPos().x+ImGui::GetWindowWidth()+.01f,"item stays in status width");
     }
     break;}
    case UI_TOOLTIP:break; // same layout/no hover; no text tooltip overlay
    default:require(false,"unexpected fixture command");
   }
  }
  outputEvents+=int(n);ImGui::Render();
  for(auto* t:ImGui::GetPlatformIO().Textures)if(t->Status==ImTextureStatus_WantCreate||t->Status==ImTextureStatus_WantUpdates){t->SetTexID(1);t->SetStatus(ImTextureStatus_OK);}
  if(frame==9){measured=rows;dd=ddFrame;finance=financeFrame;flex=kit.strip.flexApplied;}
 }
 require(outputEvents==0,"passive geometry emitted no actions");
 bool centered=true;float worst=0;int buttons=0;
 std::printf("{\"theme\":%d,\"scale\":%.2f,\"modern\":%s,\"bar\":[%.3f,%.3f,%.3f,%.3f],\"barHeight\":%.3f,\"normalButtonHeight\":%.3f,\"rows\":[",
  theme,scale,modern?"true":"false",bar.Min.x,bar.Min.y,bar.Max.x,bar.Max.y,bar.GetHeight(),26*scale);
 for(size_t i=0;i<measured.size();++i){
  const auto& row=measured[i];
  const float top=i?(.5f*(measured[i-1].bottom+row.y)):bar.Min.y;
  const float bottom=i+1<measured.size()?(.5f*(row.bottom+measured[i+1].y)):bar.Max.y;
  std::printf("%s{\"row\":%u,\"bandTop\":%.3f,\"bandBottom\":%.3f,\"itemTop\":%.3f,\"itemBottom\":%.3f,\"buttons\":[",i?",":"",unsigned(i),top,bottom,row.y,row.bottom);
  for(size_t j=0;j<row.buttons.size();++j){
   const auto& b=row.buttons[j];++buttons;
   const float gapTop=b.bounds.Min.y-top,gapBottom=bottom-b.bounds.Max.y,difference=std::fabs(gapTop-gapBottom);
   worst=ImMax(worst,difference);centered=centered&&difference<=1.001f&&gapTop>=-.01f&&gapBottom>=-.01f;
   require(std::fabs(b.bounds.GetHeight()-26*scale)<.01f,"normal button height preserved");
   std::printf("%s{\"id\":%u,\"rect\":[%.3f,%.3f,%.3f,%.3f],\"height\":%.3f,\"topGap\":%.3f,\"bottomGap\":%.3f}",j?",":"",b.id,b.bounds.Min.x,b.bounds.Min.y,b.bounds.Max.x,b.bounds.Max.y,b.bounds.GetHeight(),gapTop,gapBottom);
  }
  std::printf("]}");
 }
 const float outerTop=measured.front().y-bar.Min.y,outerBottom=bar.Max.y-measured.back().bottom;
 centered=centered&&std::fabs(outerTop-outerBottom)<=1.001f;
 require(buttons>0,"fixture has real controls");
 require(bar.Max.y<=io.DisplaySize.y,"wrapped strip fits native viewport");
 bool ddTogether=!dd.empty();float ddTop=dd.empty()?0:dd.front().Min.y,ddBottom=dd.empty()?0:dd.front().Max.y;
 for(const auto& b:dd){ddTogether=ddTogether&&std::fabs(b.Min.y-ddTop)<.01f;ddBottom=ImMax(ddBottom,b.Max.y);}
 std::vector<float> financeGaps;
 for(size_t i=1;i<finance.size();++i){
  financeGaps.push_back(finance[i].Min.x-finance[i-1].Max.x);
  require(std::fabs(financeGaps.back()-14*scale)<.01f&&std::fabs(finance[i].Min.y-finance[i-1].Min.y)<.01f,
   "financial items keep measured14px-scaled gaps on one row");
 }
 if(grouped&&modern){
  require(ddTogether,"DD caption and complete stepper remain on one row");
  require(finance.size()>=2,"financial grouping present");
  if(fixtureWidth/scale>=1440){
   require(flex,"right aligned spacer consumes actual free width");
   require(std::fabs(measured.back().buttons.back().bounds.Max.x-(bar.Max.x-10*scale))<.01f,
    "right aligned last control keeps exact outer padding");
  }
 }
 std::printf("],\"ddTogether\":%s,\"ddTop\":%.3f,\"ddBottom\":%.3f,\"flexApplied\":%s,\"accentContrast\":%.4f,\"activeDotContrast\":%.4f,\"financeGaps\":[",
  ddTogether?"true":"false",ddTop,ddBottom,flex?"true":"false",accentContrast,dotContrast);
 for(size_t i=0;i<financeGaps.size();++i)std::printf("%s%.3f",i?",":"",financeGaps[i]);
 std::printf("],\"outerFirstRowGap\":%.3f,\"outerLastRowGap\":%.3f,\"worstButtonGapDifference\":%.3f,\"centered\":%s,\"emittedActions\":%d}\n",outerTop,outerBottom,worst,centered?"true":"false",outputEvents);
 UiPick::ForgetMaterials();ImGui::DestroyContext();
 return demand&&!centered?1:0;
}
