#include <string>
#include "../renderer_c_api.h"
#include "../ui_components.h"
#include "../ui_input_buffers.h"
#include <cstdlib>
#include <cstdio>
#include <vector>
static void check(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(1);}}
static UICommand_C cmd(UiKit::Op op,uint32_t id=0,const char* text="",float a=0,float b=0,float c=0){
 UICommand_C x{};x.type=UI_COMPONENT;x.id=id;x.f[0]=float(op);x.f[1]=a;x.f[2]=b;x.f[3]=c;
 std::snprintf(x.text,sizeof(x.text),"%s",text);return x;
}
#include "ui_shape_slider_cases.h"

// The pager at the foot of People, in a window tall enough to show the foot (in the cases below the foot of the narrow
// window at 2x lies under the fold, and ImGui skips what is not in sight). The first frame has a scroll bar in the foot, as
// any first layout can have. Returns whether ">" stands beside "<" from the third frame on.
// old = the place of the old pager, from the window's width: the negative control.
static bool PagerBeside(int th,float scale,float width,bool old){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(2400,2400);io.DeltaTime=1.f/60;
 io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
 auto* font=io.Fonts->AddFontDefault();UiPick::Apply(th);ImGui::GetStyle().ScaleAllSizes(1.5f*scale);ImGui::GetStyle().FontScaleMain=scale;
 bool all=true;
 for(int frame=0;frame<6;++frame){
  ImGui::NewFrame();UiKit::Context k;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},last[256]{};
  auto run=[&](UICommand_C x){k.dispatch(x,font,font,input,last,events,n,8);};
  run(cmd(UiKit::KitStyleBegin,0,"",scale));
  ImGui::SetNextWindowPos(ImVec2(20,20));ImGui::SetNextWindowSize(ImVec2(width,1000*scale));
  ImGui::Begin("pager",nullptr,ImGuiWindowFlags_NoSavedSettings);
  run(cmd(UiKit::KitBodyBegin));run(cmd(UiKit::KitListBegin));run(cmd(UiKit::KitListEnd));run(cmd(UiKit::KitBodyEnd));
  run(cmd(UiKit::KitFooterBegin));run(cmd(UiKit::KitFooterLabel,0,"Selected: Aurora"));
  check(!ImGui::GetCurrentWindow()->SkipItems,"the foot of the window is in sight");
  const char* caption="Page 12";
  if(old){ImGui::SameLine(ImMax(0.f,ImGui::GetWindowWidth()-ImGui::CalcTextSize(caption).x-80*scale-ImGui::GetCurrentWindow()->WindowPadding.x));
   ImGui::AlignTextToFramePadding();ImGui::TextUnformatted(caption);}
  else run(cmd(UiKit::KitPagerBegin,0,caption));
  ImGui::SameLine();run(cmd(UiKit::KitDisabledButton,0,"<",1,28,28));
  const float y=ImGui::GetItemRectMin().y;
  ImGui::SameLine();run(cmd(UiKit::KitDisabledButton,0,">",1,28,28));
  if(frame>1)all=all&&ImGui::GetItemRectMin().y==y;
  if(frame==0)ImGui::Dummy(ImVec2(1,200*scale));
  run(cmd(UiKit::KitFooterEnd));ImGui::End();run(cmd(UiKit::KitStyleEnd));ImGui::Render();
  for(auto* texture:ImGui::GetPlatformIO().Textures)if(texture->Status==ImTextureStatus_WantCreate||texture->Status==ImTextureStatus_WantUpdates){texture->SetTexID(1);texture->SetStatus(ImTextureStatus_OK);}
 }
 UiPick::ForgetMaterials();ImGui::DestroyContext();return all;
}
int main(){
 check(31011%16==1107%16,"old People/IM modulo collision witness");
 UiInputs::Buffers inputs;
 std::strcpy(inputs.get(31011),"resident query");std::strcpy(inputs.get(1107),"draft chat text");
 check(std::strcmp(inputs.get(31011),"resident query")==0&&std::strcmp(inputs.get(1107),"draft chat text")==0,
       "People search and IM drafts have independent storage");
 {// a chat: [time] name words, one row each; a web link is a button with a plate
  std::vector<UICommand_C> list;auto add=[&](uint32_t type,float mode=0){UICommand_C c{};c.type=type;c.f[0]=mode;list.push_back(c);};
  add(UI_BEGIN_CHILD);for(int i=0;i<30;++i){add(UI_COLOR_TEXT);add(UI_SAME_LINE);add(UI_BUTTON,3);add(UI_SAME_LINE);add(UI_TEXT);}
  add(UI_SET_SCROLL_Y);add(UI_END_CHILD);add(UI_COLOR_BUTTON);const uint32_t n=uint32_t(list.size());
  check(UiKit::plainRows(list.data(),n,10),"rows of words only: one height");
  auto link=[&](int row){auto l=list;l[1+row*5+4].type=UI_COLOR_BUTTON;return UiKit::plainRows(l.data(),n,10);};
  check(!link(29)&&!link(21),"a web link in sight: rows of two heights");check(link(3),"a web link far above does not matter");
  auto l=list;l[1+25*5+2].f[0]=0;check(!UiKit::plainRows(l.data(),n,10),"an ordinary button in sight counts too");
 }
 check(UiKit::fitWidth(450,312)==312,"oversize input fits the live child width");
 check(UiKit::fitWidth(450,1)==1,"small input width remains bounded");
 for(int th=0;th<3;++th)for(float scale:{1.f,1.5f,2.f})for(float width:{660.f,1040.f}){
  check(PagerBeside(th,scale,width,false),"the next-page button stands beside the previous-page button");
  check(!PagerBeside(th,scale,width,true),"placed from the window's width, one scroll bar sends the next-page button to a second line for good");
 }
 int cases=0,clicks=0,negativeCases=0;
 for(int th=0;th<3;++th)for(float scale:{1.f,1.5f,2.f})for(float width:{1040.f,660.f})for(bool negative:{false,true}){
  if(negative&&(scale!=2.f||width!=660.f))continue;
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1440,900);io.DeltaTime=1.f/60;
  io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
  io.BackendRendererName="ui-components-cpu-test";
  auto* probe=std::fopen("C:/Windows/Fonts/segoeui.ttf","rb");
  if(probe)std::fclose(probe);
  auto* body=probe?io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/segoeui.ttf",20):io.Fonts->AddFontDefault();
  auto* bold=probe?io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/seguisb.ttf",20):body;
  check(body&&bold,"native Segoe regular and semibold fonts loaded");
  if(probe)check(std::fabs(UiKit::emScale(body)-1.330078125f)<.00001f,"actual Segoe em-to-pixel-height metrics");
  UiPick::Apply(th);ImGui::GetStyle().ScaleAllSizes(1.5f*scale);ImGui::GetStyle().FontScaleMain=scale;
  ImVec2 target(-100,-100);int emitted=0;
  for(int frame=0;frame<7;++frame){
   io.AddMousePosEvent(frame>=3?target.x:-100,frame>=3?target.y:-100);
   if(frame==4&&!negative)io.AddMouseButtonEvent(0,true);
   if(frame==5&&!negative)io.AddMouseButtonEvent(0,false);
   ImGui::NewFrame();UiKit::Context k;UIEvent_C events[8]{};uint32_t n=0;char input[256]="Aurora",last[256]{};
   auto run=[&](UICommand_C x){k.dispatch(x,body,bold,input,last,events,n,8);};
   run(cmd(UiKit::KitStatusBegin,0,"",scale));
   ImGui::SetNextWindowPos(ImVec2(0,0),ImGuiCond_Always);
   ImGui::SetNextWindowSize(ImVec2(1440,0),ImGuiCond_Always);
   ImGui::Begin("##status-contract",nullptr,ImGuiWindowFlags_AlwaysAutoResize|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoSavedSettings);
   run(cmd(UiKit::KitStatusButton,2029,"OpenGirl",1,0,26));
   check(ImGui::GetItemRectSize().x>=ImGui::CalcTextSize("OpenGirl").x,"content-sized buttons fit their actual label");
   run(cmd(UiKit::KitStatusText,0,"Actual optional fields belong to the controller"));
   if(frame>2 && std::fabs(ImGui::GetWindowHeight()-40*scale)>=2*scale){
    auto* window=ImGui::GetCurrentWindow();
    std::fprintf(stderr,"status theme=%d scale=%.2f frame=%d height=%.2f font=%.2f framePadY=%.2f windowPadY=%.2f contentY=%.2f cursorY=%.2f\n",
      th,scale,frame,ImGui::GetWindowHeight(),ImGui::GetFontSize(),ImGui::GetStyle().FramePadding.y,window->WindowPadding.y,window->ContentSize.y,ImGui::GetCursorPosY());
    check(false,"single-row status height matches its scaled geometry");
   }
   ImGui::End();run(cmd(UiKit::KitStatusEnd));
   run(cmd(UiKit::KitStyleBegin,0,"",scale));
   ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);
   ImGui::SetNextWindowSize(ImVec2(width,820),ImGuiCond_Always);
   UiKit::font(body,15);
   ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(12*scale,(54*scale-ImGui::GetFontSize())*.5f));
   ImGui::Begin("component contracts",nullptr,ImGuiWindowFlags_NoSavedSettings);
   ImGui::PopStyleVar();ImGui::PopFont();
   run(cmd(UiKit::KitToolbarBegin));
   run(cmd(UiKit::KitSearchField,31011,"Aurora",200));
   const auto field=ImGui::GetItemRectMax();const auto clip=ImGui::GetCurrentWindow()->InnerClipRect;
   check(field.x<=clip.Max.x+1,"search right edge remains inside its real child");
   ImGui::SameLine();run(cmd(UiKit::KitButton,31020,"Filters",1,94,40));
   ImGui::SameLine();run(cmd(UiKit::KitButton,31000,"Search",0,86,40));
   run(cmd(UiKit::KitToolbarEnd));
   // Exact old88*s cap as a native negative control; nothing is weakened.
   if(negative)ImGui::SetNextWindowSizeConstraints(ImVec2(0,88*scale),ImVec2(FLT_MAX,88*scale));
   run(cmd(UiKit::KitTabsBegin));
   const ImRect headerClip=ImGui::GetCurrentWindow()->InnerClipRect;
   std::vector<ImRect> headerItems;
   auto rememberHeader=[&](){headerItems.emplace_back(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());};
   for(int t=0;t<4;++t){run(cmd(UiKit::KitTab,31030+t,t==0?"All  14":t==1?"Online  7":t==2?"Friends  2":"Nearby  1",t==0));rememberHeader();}
   run(cmd(UiKit::KitHeaderMeta,0,"14 received"));rememberHeader();
   ImGui::SameLine();run(cmd(UiKit::KitChoiceBegin,31040,"Sort: Name",160));rememberHeader();
   run(cmd(UiKit::KitChoiceItem,31040,"Name",0,1));run(cmd(UiKit::KitChoiceItem,31040,"Server order",1,0));
   run(cmd(UiKit::KitChoiceEnd));
   if(frame>2){
    bool fits=true;float lastY=headerClip.Min.y;
    for(const auto& item:headerItems){
     fits=fits&&item.Min.x>=headerClip.Min.x-1&&item.Max.x<=headerClip.Max.x+1&&item.Min.y>=headerClip.Min.y-1&&item.Max.y<=headerClip.Max.y+1;
     lastY=ImMax(lastY,item.Max.y);
    }
    if(frame==3&&scale==2&&width==660)
     std::printf("HEADER theme=%d negative=%d needed=%.1f available=%.1f logical oldCap=88 fits=%d\n",
       th,negative,(lastY-headerClip.Min.y)/scale,(headerClip.Max.y-headerClip.Min.y)/scale,fits);
    check(negative?!fits:fits,negative?"old fixed header must visibly fail the bound":"tabs/counts/summary/sort fit the actual native header");
   }
   run(cmd(UiKit::KitTabsEnd));run(cmd(UiKit::KitBodyBegin));run(cmd(UiKit::KitListBegin));run(cmd(UiKit::KitListHeading));
   for(int row=0;row<14;++row){
    run(cmd(UiKit::KitRow,31100+row,"Aurora Long Resident Name",row==0,row%2==0));
    run(cmd(UiKit::KitIdentityUsername,0,"aurora.resident"));
    const ImDrawList* rows=ImGui::GetWindowDrawList();const int before=rows->VtxBuffer.Size;const ImVec2 at=ImGui::GetCursorScreenPos();
    run(cmd(UiKit::KitIdentityInitials,0,"AL"));
    if(row<2&&frame==2&&th<2&&!negative){   // the disc behind the initials is seen, in a picked row (0) and in another
     ImU32 disc=0;                          // its colour at its left edge: 16 px in, half way down the row of 50
     for(int i=before;i<rows->VtxBuffer.Size;++i){const auto& v=rows->VtxBuffer[i];
      if(v.col>>IM_COL32_A_SHIFT==255&&std::fabs(v.pos.x-at.x-16*scale)<3*scale&&std::fabs(v.pos.y-at.y-25*scale)<6*scale)disc=v.col;}
     const ImVec4 a=ImGui::ColorConvertU32ToFloat4(disc),b=ImGui::GetStyleColorVec4(row?ImGuiCol_ChildBg:ImGuiCol_Header);
     check(disc&&std::sqrt((a.x-b.x)*(a.x-b.x)+(a.y-b.y)*(a.y-b.y)+(a.z-b.z)*(a.z-b.z))>=.05f,"People: the disc behind the initials stands out from its row");
    }
    if(row==0&&frame==2){
     auto lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();
     const auto clip=ImGui::GetCurrentWindow()->ClipRect;
     const float top=ImMax(lo.y,clip.Min.y),bottom=ImMin(hi.y,clip.Max.y);
     check(bottom>top,"first row has a real visible click target");
     target=ImVec2((lo.x+hi.x)*.5f,(top+bottom)*.5f);
    }
   }
   run(cmd(UiKit::KitListEnd));run(cmd(UiKit::KitDetailBegin));
   run(cmd(UiKit::KitDetailIdentity,0,"Aurora Long Resident Name",0,1));
   run(cmd(UiKit::KitIdentityUsername,0,"aurora.resident"));run(cmd(UiKit::KitIdentityInitials,0,"AL"));
   run(cmd(UiKit::KitMetaLabel,0,"Status"));run(cmd(UiKit::KitMetaValue,0,"Online"));
   run(cmd(UiKit::KitText,0,"Synthetic CPU fixture. No backend data or network action.",1));
   run(cmd(UiKit::KitActionsBegin));run(cmd(UiKit::KitButton,31200,"View Profile",0,-1,36));
   run(cmd(UiKit::KitButton,31201,"IM",1,-.5f,36));ImGui::SameLine();run(cmd(UiKit::KitButton,31202,"Add Friend",1,-1,36));
   run(cmd(UiKit::KitDetailEnd));run(cmd(UiKit::KitBodyEnd));
   run(cmd(UiKit::KitFooterBegin));run(cmd(UiKit::KitFooterLabel,0,"Selected: Aurora"));
   const std::string caption=frame?"Page "+std::to_string(frame):"1-14 received";
   run(cmd(UiKit::KitPagerBegin,0,caption.c_str()));
   ImGui::SameLine();run(cmd(UiKit::KitDisabledButton,0,"<",1,28,28));
   ImGui::SameLine();run(cmd(UiKit::KitDisabledButton,0,">",1,28,28));
   run(cmd(UiKit::KitFooterEnd));
   ImGui::End();run(cmd(UiKit::KitStyleEnd));ImGui::Render();
   if(frame>1)check(ImGui::GetDrawData()->TotalVtxCount>0,"real ImGui draw commands emitted");
   for(uint32_t e=0;e<n;++e){check(events[e].type==EVT_BUTTON_CLICKED&&events[e].id==31100,"identity click emits only the selected row ID");++emitted;}
   for(auto* texture:ImGui::GetPlatformIO().Textures)if(texture->Status==ImTextureStatus_WantCreate||texture->Status==ImTextureStatus_WantUpdates){texture->SetTexID(1);texture->SetStatus(ImTextureStatus_OK);}
  }
  check(emitted==(negative?0:1),"one click yields one row event, no social actions");
  if(negative)++negativeCases;else{clicks+=emitted;++cases;}
  UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 check(negativeCases==3,"all themes preserve the old narrow2x header failure");
 shape::run();
 std::printf("PASS ui-components: %d theme/scale/width cases, %d isolated row clicks, bounded search inputs\n",cases,clicks);
}
