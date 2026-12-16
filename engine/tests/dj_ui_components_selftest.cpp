// Real ImGui, CPU only: neutral/legible DJ surfaces, bounded meters and
// balanced style/font/child stacks at each font scale. Not a viewer screenshot.
#include "../renderer_c_api.h"
#include "../ui_components.h"
#include <cstdio>
#include <cstdlib>
static void check(bool value,const char* message){if(!value){std::fprintf(stderr,"FAIL %s\n",message);std::exit(2);}}
static UICommand_C command(UiKit::Op op,const char* text="",float a=0,float b=0,float width=0){
 UICommand_C c{};c.type=UI_COMPONENT;c.f[0]=float(op);c.f[1]=a;c.f[2]=b;c.f[3]=width;
 std::snprintf(c.text,sizeof(c.text),"%s",text);return c;
}
// A fixture that did not produce its own condition is not evidence: exit 3, never a pass.
static void refuse(bool value,const char* message){if(!value){std::fprintf(stderr,"REFUSE %s\n",message);std::exit(3);}}
static ImFont* freshContext(bool docking){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1440,1080);io.DeltaTime=1.f/60;
 io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
 if(docking)io.ConfigFlags|=ImGuiConfigFlags_DockingEnable;
 auto* font=io.Fonts->AddFontDefault();UiPick::Apply(0);return font;
}
static void finishFrame(){
 ImGui::Render();
 for(auto* tex:ImGui::GetPlatformIO().Textures)
  if(tex->Status==ImTextureStatus_WantCreate||tex->Status==ImTextureStatus_WantUpdates){tex->SetTexID(1);tex->SetStatus(ImTextureStatus_OK);}
}
static void dropContext(){UiKit::broadcastPlant=UiKit::BroadcastPlant::None;UiKit::workBand=ImRect();UiPick::ForgetMaterials();ImGui::DestroyContext();}

// Fix A oracle (DJ v4): renderer_broadcast_state_visible = UiKit::broadcastStateVisible must
// read 1 only while the On Air phase label is really on screen. Read on both sides of
// NewFrame (the viewer builds the next command list between two submits).
enum class Fixture{Open,Collapsed,Scrolled,Absent,Covered,UnderBadge,DockFront,DockBehind};
static const char* fixtureName(Fixture f){
 switch(f){case Fixture::Open:return "open";case Fixture::Collapsed:return "collapsed";case Fixture::Scrolled:return "scrolled";
  case Fixture::Absent:return "absent-badge-only";case Fixture::Covered:return "covered";case Fixture::UnderBadge:return "under-badge";
  case Fixture::DockFront:return "dock-front-tab";default:return "dock-behind-tab";}
}
struct Reading{bool beforeCollapse=false,afterNewFrame=false,afterRender=false;};
static Reading readVisibility(Fixture f,UiKit::BroadcastPlant plant){
 const bool dock=f==Fixture::DockFront||f==Fixture::DockBehind;
 auto* font=freshContext(dock);
 UiKit::broadcastStateReset();UiKit::broadcastPlant=plant;
 const int last=7;Reading r;
 for(int frame=0;frame<=last;++frame){
  ImGui::NewFrame();
  if(frame==4)r.beforeCollapse=UiKit::broadcastStateVisible();
  if(frame==last)r.afterNewFrame=UiKit::broadcastStateVisible();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  ImGuiID dockId=0;
  if(dock){
   ImGui::SetNextWindowPos(ImVec2(0,0),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(720,560),ImGuiCond_Always);
   ImGui::Begin("Dock host",nullptr,ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoBackground);
   dockId=ImGui::GetID("DJ dock");
   if(frame==0){ImGui::DockBuilderAddNode(dockId,ImGuiDockNodeFlags_DockSpace);ImGui::DockBuilderSetNodePos(dockId,ImVec2(10,30));
    ImGui::DockBuilderSetNodeSize(dockId,ImVec2(680,500));ImGui::DockBuilderDockWindow("Other",dockId);
    ImGui::DockBuilderDockWindow("On Air",dockId);ImGui::DockBuilderFinish(dockId);}
   ImGui::DockSpace(dockId,ImVec2(0,0));ImGui::End();
   // Focus selects a docked window's tab; frames 2-3 pick the tab under test.
   ImGui::SetNextWindowDockID(dockId,ImGuiCond_Always);
   if((frame==2||frame==3)&&f==Fixture::DockBehind)ImGui::SetNextWindowFocus();
   ImGui::Begin("Other",nullptr,ImGuiWindowFlags_NoSavedSettings);ImGui::TextUnformatted("another tab");ImGui::End();
  }
  if(f==Fixture::Absent){
   // Panel hidden: only the badge draws a state. Badge states never count.
   emit(command(UiKit::KitBroadcastBadgeBegin,"",1));
   ImGui::SetNextWindowPos(ImVec2(900,40),ImGuiCond_Always);
   ImGui::Begin("##dj_live",nullptr,ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_AlwaysAutoResize);
   emit(command(UiKit::KitBroadcastState,"LIVE 12:34",1));
   ImGui::End();emit(command(UiKit::KitBroadcastBadgeEnd));
  }else{
   if(dock){
    ImGui::SetNextWindowDockID(dockId,ImGuiCond_Always);
    if((frame==2||frame==3)&&f==Fixture::DockFront)ImGui::SetNextWindowFocus();
   }else{
    ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);
    ImGui::SetNextWindowSize(ImVec2(640,f==Fixture::Scrolled?260.f:480.f),ImGuiCond_Always);
    ImGui::SetNextWindowCollapsed(f==Fixture::Collapsed&&frame>=4,ImGuiCond_Always);
   }
   ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
   ImGuiWindow* onAir=ImGui::GetCurrentWindow();
   emit(command(UiKit::KitBroadcastBegin,"",1));
   if(f==Fixture::Scrolled&&frame>=2)ImGui::SetScrollY(100000);
   ImGui::Button("Go Live");ImGui::SameLine();ImGui::Button("Stop");ImGui::SameLine();
   emit(command(UiKit::KitBroadcastState,"LIVE",1));
   const bool labelOnScreen=!ImGui::GetCurrentWindow()->SkipItems&&ImGui::IsItemVisible();
   for(int line=0;line<(f==Fixture::Scrolled?80:3);++line)ImGui::TextUnformatted("setup line");
   // A later state (clip/fault) is never the phase label; scrolled shows only this one.
   emit(command(UiKit::KitBroadcastState,"MIX CLIP",2));
   emit(command(UiKit::KitBroadcastEnd));
   if(frame==last){
    if(f==Fixture::Collapsed)refuse(onAir->Collapsed,"collapsed fixture collapses On Air");
    if(f==Fixture::Scrolled)refuse(!labelOnScreen&&!onAir->Collapsed,"scrolled fixture moves the label out of the clip");
    if(dock)refuse(onAir->DockIsActive&&onAir->DockTabIsVisible==(f==Fixture::DockFront),"dock fixture shows the intended tab");
    if(f==Fixture::Open||f==Fixture::Covered||f==Fixture::UnderBadge)refuse(labelOnScreen,"open fixture draws the label");
   }
   ImGui::End();
  }
  if(f==Fixture::Covered||f==Fixture::UnderBadge){
   const bool badge=f==Fixture::UnderBadge;const char* name=badge?"##dj_live":"Inventory";
   if(badge)emit(command(UiKit::KitBroadcastBadgeBegin,"",1));
   ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(640,240),ImGuiCond_Always);
   ImGui::Begin(name,nullptr,ImGuiWindowFlags_NoSavedSettings|(badge?ImGuiWindowFlags_NoTitleBar:0));
   if(badge)emit(command(UiKit::KitBroadcastState,"LIVE 12:34",1));else ImGui::TextUnformatted("inventory");
   ImGui::End();
   if(badge)emit(command(UiKit::KitBroadcastBadgeEnd));
   if(frame==last){
    const auto& windows=ImGui::GetCurrentContext()->Windows;
    refuse(windows.find_index(ImGui::FindWindowByName(name))>windows.find_index(ImGui::FindWindowByName("On Air")),
           "cover window is drawn above On Air");
   }
  }
  finishFrame();
  if(frame==last)r.afterRender=UiKit::broadcastStateVisible();
 }
 dropContext();return r;
}
// KitBroadcastSection: Haskell owns the open state; one header click reports exactly one
// toggle, and a collapsed window (SkipItems) never reports one, or every rebuild would
// flip the section.
struct SectionResult{int toggles=0,skippedToggles=0;bool open=false;};
static SectionResult clickSection(UiKit::BroadcastPlant plant){
 auto* font=freshContext(false);auto& io=ImGui::GetIO();UiKit::broadcastPlant=plant;
 SectionResult r;ImVec2 target(0,0);
 // Input events trickle one per frame; the click completes by frame 6, collapse from 8.
 for(int frame=0;frame<12;++frame){
  if(frame==3){io.AddMousePosEvent(target.x,target.y);io.AddMouseButtonEvent(0,true);}
  if(frame==4)io.AddMouseButtonEvent(0,false);
  if(frame==6)io.AddMousePosEvent(1300,1000);
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  const bool collapse=frame>=8;
  ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(480,360),ImGuiCond_Always);
  ImGui::SetNextWindowCollapsed(collapse,ImGuiCond_Always);
  ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
  emit(command(UiKit::KitBroadcastBegin,"",1));
  auto header=command(UiKit::KitBroadcastSection,"Source and microphone",r.open?1.f:0.f);header.id=35510;
  emit(header);
  if(!collapse){const ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();target=ImVec2((lo.x+hi.x)*.5f,(lo.y+hi.y)*.5f);}
  emit(command(UiKit::KitBroadcastEnd));
  if(frame==11)refuse(ImGui::GetCurrentWindow()->Collapsed,"section fixture collapses On Air");
  ImGui::End();
  for(uint32_t i=0;i<n;++i)if(events[i].type==EVT_BUTTON_CLICKED&&events[i].id==35510){
   if(collapse)++r.skippedToggles;else{++r.toggles;r.open=!r.open;}
  }
  finishFrame();
 }
 dropContext();return r;
}
// F1: the On Air DJ body at 2x on the owner's 650-px client (production default size and
// a 54*s title bar), Failed, in the Haskell order (top row, pin, reason + next step,
// meters, clip row, setup). oldOrder = run-5 order (meters first) for the NEGCTL.
struct PinResult{bool labelVisible=false,labelInClip=false,faultTop=false,nextTop=false;
 int mode=0;float bodyScrollMax=0,labelBottom=0,regionH=0;};
static PinResult pinFixture(UiKit::BroadcastPlant plant,bool scrollBottom,bool oldOrder){
 auto* font=freshContext(false);
 UiKit::broadcastStateReset();UiKit::broadcastPlant=plant;
 const float scale=2;PinResult r;
 ImGui::GetStyle().ScaleAllSizes(scale);ImGui::GetStyle().FontScaleMain=scale; // the viewer's UI scale
 const ImVec2 size=UiKit::broadcastWindowSize(command(UiKit::KitBroadcastWindowSize,"",scale,1100,650),font);
 const int last=9;
 for(int frame=0;frame<=last;++frame){
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(size,ImGuiCond_Always);
  ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(12*scale,ImMax(0.f,(54*scale-ImGui::GetFontSize())*.5f)));
  ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
  ImGui::PopStyleVar();
  emit(command(UiKit::KitBroadcastBegin,"",scale));
  ImGuiWindow* body=ImGui::GetCurrentWindow();
  if(kit.pinMode==UiKit::Context::PinNone)body=body->ParentWindow;
  ImGui::Button("Go Live");ImGui::SameLine();ImGui::Button("Stop");ImGui::SameLine();
  emit(command(UiKit::KitBroadcastState,"FAILED",3));
  const ImRect label(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
  emit(command(UiKit::KitBroadcastMeta,"Time 0:00   Listeners --"));
  auto inside=[](const ImRect& item){const ImRect clip=ImGui::GetCurrentWindow()->InnerClipRect;
   return item.Min.y>=clip.Min.y-.5f&&item.Max.y<=clip.Max.y+.5f;};
  bool faultTop=false,nextTop=false;
  auto status=[&]{
   emit(command(UiKit::KitBroadcastState,"Server closed the connection.",3));
   faultTop=inside(ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax()));
   emit(command(UiKit::KitText,"Check the server and your settings, then press Go Live to try again."));
   nextTop=inside(ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax()));
  };
  auto meters=[&]{
   emit(command(UiKit::KitLevelMeter,"INPUT L",0,0,1));ImGui::SameLine();emit(command(UiKit::KitLevelMeter,"R",0,0));
   emit(command(UiKit::KitLevelMeter,"MIX L",0,0,1));ImGui::SameLine();emit(command(UiKit::KitLevelMeter,"R",0,0));
   ImGui::TextUnformatted("Peak markers: maximum since reset");ImGui::SameLine();ImGui::Button("Reset peaks");
  };
  if(oldOrder){meters();status();}else{emit(command(UiKit::KitBroadcastPin));status();meters();}
  ImGui::Separator();
  emit(command(UiKit::KitBroadcastSetupBegin));
  ImGuiWindow* region=ImGui::GetCurrentWindow();
  for(int line=0;line<40;++line)ImGui::TextUnformatted("setup line");
  emit(command(UiKit::KitBroadcastSetupEnd));
  // "Scrolled to the bottom" = every scrollable DJ window at its end (the old body too).
  if(scrollBottom&&frame>=3){ImGui::SetScrollY(region,1e5f);ImGui::SetScrollY(body,1e5f);}
  if(frame==last){
   r.labelInClip=label.Min.y>=body->InnerClipRect.Min.y-.5f&&label.Max.y<=body->InnerClipRect.Max.y+.5f;
   r.faultTop=faultTop;r.nextTop=nextTop;r.mode=int(kit.pinMode);r.bodyScrollMax=body->ScrollMax.y;
   r.labelBottom=label.Max.y-body->InnerClipRect.Min.y+body->Scroll.y;r.regionH=region->Size.y;
  }
  emit(command(UiKit::KitBroadcastEnd));
  ImGui::End();
  finishFrame();
  if(frame==last)r.labelVisible=UiKit::broadcastStateVisible();
 }
 dropContext();return r;
}
// F2: the FAILED badge through the production fit path (renderer UI_SET_WINDOW_POS id 1:
// last frame's auto-fit size set before Begin), starting narrow as a reappearing badge can.
// BadgeWrapAtWindow = run-5 rules: the label wraps at the badge edge and the buttons use
// the ButtonWrap preflight (renderer_c_api.cpp UI_BUTTON f[3]=1).
struct BadgeResult{bool oneRow=false,reasonInside=false;int reasonLines=0;float width=0;};
static BadgeResult badgeFixture(UiKit::BroadcastPlant plant,float scale){
 auto* font=freshContext(false);UiKit::broadcastPlant=plant;BadgeResult r;
 ImGui::GetStyle().ScaleAllSizes(scale);ImGui::GetStyle().FontScaleMain=scale;
 const bool old=plant==UiKit::BroadcastPlant::BadgeWrapAtWindow;
 const int last=9;
 for(int frame=0;frame<=last;++frame){
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  emit(command(UiKit::KitBroadcastBadgeBegin,"",scale));
  if(ImGuiWindow* w=ImGui::FindWindowByName("##dj_live"))
   ImGui::SetNextWindowSize(ImGui::CalcWindowNextAutoFitSize(w),ImGuiCond_Always);
  if(frame==0)ImGui::SetNextWindowSize(ImVec2(40*scale,40*scale),ImGuiCond_Always);
  ImGui::SetNextWindowPos(ImVec2(700,40),ImGuiCond_Always);
  ImGui::Begin("##dj_live",nullptr,UiKit::badgeWindowFlags()|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoResize
   |ImGuiWindowFlags_NoMove|ImGuiWindowFlags_AlwaysAutoResize);
  emit(command(UiKit::KitBroadcastState,"FAILED 0:00",3));
  const ImRect label(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
  auto button=[&](const char* text){
   if(old){
    const float need=ImGui::CalcTextSize(text,nullptr,true).x+2*ImGui::GetStyle().FramePadding.x;
    if(need>ImGui::GetContentRegionAvail().x&&ImGui::GetCursorPosX()>ImGui::GetCursorStartPos().x+1)ImGui::NewLine();
   }
   ImGui::Button(text);return ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
  };
  ImGui::SameLine();const ImRect dj=button("DJ");ImGui::SameLine();const ImRect dismiss=button("Dismiss");
  emit(command(UiKit::KitBroadcastState,"Server closed the connection.",3));
  const ImRect reason(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
  if(frame==last){
   const ImRect clip=ImGui::GetCurrentWindow()->InnerClipRect;
   r.oneRow=dj.Min.y<=label.Min.y+.5f&&dj.Max.y>=label.Max.y-.5f&&std::fabs(dismiss.Min.y-dj.Min.y)<.5f;
   r.reasonInside=reason.Max.y<=clip.Max.y+1&&reason.Max.x<=clip.Max.x+1&&reason.Min.y>=clip.Min.y-1;
   r.reasonLines=int(reason.GetHeight()/ImGui::GetTextLineHeight()+.5f);r.width=ImGui::GetWindowWidth();
  }
  ImGui::End();emit(command(UiKit::KitBroadcastBadgeEnd));
  finishFrame();
 }
 dropContext();return r;
}
// F3: Alt+D opens On Air on the DJ tab while the keyboard cursor is visible (the chord's
// Alt, or earlier keys). KitNavQuiet must leave no focus ring; NoNavQuiet = run-5 rules.
static bool navRingAfterOpen(UiKit::BroadcastPlant plant){
 auto* font=freshContext(false);ImGui::GetIO().ConfigFlags|=ImGuiConfigFlags_NavEnableKeyboard;
 UiKit::broadcastPlant=plant;
 for(int frame=0;frame<8;++frame){
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(480,360),ImGuiCond_Always);
  if(frame==3)ImGui::SetNextWindowFocus();
  ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
  if(ImGui::BeginTabBar("##dj_tabs")){
   if(ImGui::BeginTabItem("Listener"))ImGui::EndTabItem();
   if(ImGui::BeginTabItem("DJ",nullptr,frame==3?ImGuiTabItemFlags_SetSelected:0)){ImGui::Button("Go Live");ImGui::EndTabItem();}
   ImGui::EndTabBar();
  }
  ImGui::End();
  if(frame==2)GImGui->NavCursorVisible=true;
  if(frame==3)emit(command(UiKit::KitNavQuiet));
  finishFrame();
 }
 const bool visible=GImGui->NavCursorVisible;
 refuse(GImGui->NavWindow&&std::strcmp(GImGui->NavWindow->Name,"On Air")==0,"nav fixture focuses On Air");
 dropContext();return visible;
}
// F3: the badge appears (Alt+D hid the panel) while On Air has the focus; the badge must
// not take it (else its DJ button gets the nav ring). BadgeTakesFocus = run-5 flags.
static bool badgeTakesFocus(UiKit::BroadcastPlant plant){
 auto* font=freshContext(false);ImGui::GetIO().ConfigFlags|=ImGuiConfigFlags_NavEnableKeyboard;
 UiKit::broadcastPlant=plant;
 for(int frame=0;frame<8;++frame){
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(480,360),ImGuiCond_Always);
  if(frame==1)ImGui::SetNextWindowFocus();
  ImGui::Begin("Inventory",nullptr,ImGuiWindowFlags_NoSavedSettings);ImGui::Button("item");ImGui::End();
  if(frame>=4){
   emit(command(UiKit::KitBroadcastBadgeBegin,"",1));
   ImGui::SetNextWindowPos(ImVec2(900,40),ImGuiCond_Always);
   ImGui::Begin("##dj_live",nullptr,UiKit::badgeWindowFlags()|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_AlwaysAutoResize);
   emit(command(UiKit::KitBroadcastState,"LIVE 12:34",1));ImGui::SameLine();ImGui::Button("DJ");
   ImGui::End();emit(command(UiKit::KitBroadcastBadgeEnd));
  }
  finishFrame();
 }
 refuse(GImGui->NavWindow!=nullptr,"focus fixture has a focused window");
 const bool taken=std::strcmp(GImGui->NavWindow->Name,"##dj_live")==0;
 dropContext();return taken;
}
// F4: meter inks per theme, read inside the DJ colour scope.
struct InkResult{bool accentFill=false;float edgeContrast=0,fillTrack=0;};
static InkResult meterInks(int theme,UiKit::BroadcastPlant plant){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1440,1080);io.DeltaTime=1.f/60;
 io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
 auto* font=io.Fonts->AddFontDefault();UiPick::Apply(theme);UiKit::broadcastPlant=plant;InkResult r;
 ImGui::NewFrame();
 UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
 auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
 ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
 emit(command(UiKit::KitBroadcastBegin,"",1));
 const UiKit::MeterInks m=UiKit::broadcastMeterInks();
 const ImVec4 plate=ImGui::GetStyleColorVec4(ImGuiCol_ChildBg),accent=UiPick::Hex(UiPick::P().accent);
 r.accentFill=std::fabs(m.fill.x-accent.x)<1e-4f&&std::fabs(m.fill.y-accent.y)<1e-4f&&std::fabs(m.fill.z-accent.z)<1e-4f;
 r.edgeContrast=UiPick::Contrast(m.edge,plate);r.fillTrack=UiPick::Contrast(m.fill,m.track);
 emit(command(UiKit::KitLevelMeter,"INPUT L",.7f,.2f,1));
 emit(command(UiKit::KitBroadcastEnd));
 ImGui::End();finishFrame();
 dropContext();return r;
}
// 6b S1: 1x On Air tall enough for PinFull (status block pinned, setup scrolls). One wheel
// notch with the mouse inside the region must scroll it; over the pinned status block nothing
// scrolls. RegionNoWheel / NestedScroll are the plants that make each check fire.
struct WheelResult{int mode=0;float regionScroll=0,regionMax=0,bodyScroll=0,bodyMax=0;};
static WheelResult wheelFixture(UiKit::BroadcastPlant plant,bool inRegion,float height=640){
 auto* font=freshContext(false);UiKit::broadcastStateReset();UiKit::broadcastPlant=plant;WheelResult r;
 ImVec2 target(0,0);const int last=10;
 for(int frame=0;frame<=last;++frame){
  if(frame==4)ImGui::GetIO().AddMousePosEvent(target.x,target.y);
  if(frame==5)ImGui::GetIO().AddMouseWheelEvent(0,-1);
  ImGui::NewFrame();
  UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},lastText[256]{};
  auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,lastText,events,n,8);};
  ImGui::SetNextWindowPos(ImVec2(20,20),ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(720,height),ImGuiCond_Always);
  ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
  emit(command(UiKit::KitBroadcastBegin,"",1));
  ImGuiWindow* body=ImGui::GetCurrentWindow();
  if(kit.pinMode==UiKit::Context::PinNone)body=body->ParentWindow;
  ImGui::Button("Go Live");ImGui::SameLine();ImGui::Button("Stop");ImGui::SameLine();
  emit(command(UiKit::KitBroadcastState,"LIVE",1));
  emit(command(UiKit::KitBroadcastMeta,"Time 0:05   Listeners: 3"));
  emit(command(UiKit::KitBroadcastPin));
  emit(command(UiKit::KitLevelMeter,"INPUT L",.5f,.2f,1));
  ImGui::SameLine();emit(command(UiKit::KitLevelMeter,"R",.5f,.2f));
  ImGui::TextUnformatted("Peak markers: maximum since reset");
  const ImRect pinned(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
  ImGui::SameLine();ImGui::Button("Reset peaks");
  ImGui::Separator();
  emit(command(UiKit::KitBroadcastSetupBegin));
  ImGuiWindow* region=ImGui::GetCurrentWindow();
  for(int line=0;line<60;++line)ImGui::TextUnformatted("setup line");
  emit(command(UiKit::KitBroadcastSetupEnd));
  if(frame==3)target=inRegion?region->InnerClipRect.GetCenter():pinned.GetCenter();
  if(frame==last){r.mode=int(kit.pinMode);r.regionScroll=region->Scroll.y;r.regionMax=region->ScrollMax.y;r.bodyScroll=body->Scroll.y;r.bodyMax=body->ScrollMax.y;}
  emit(command(UiKit::KitBroadcastEnd));
  ImGui::End();
  finishFrame();
 }
 dropContext();return r;
}
// 6b (a): the floating On Air window is clamped into the band on its first frame (an
// off-band saved position) and when a move ends, never while it is being moved.
// NoClamp / ClampWhileMoving are the plants that make each check fire.
struct ClampResult{bool firstInside=false,midMoveOutside=false,releasedInside=false;float midRight=0,endRight=0;};
static ClampResult clampFixture(UiKit::BroadcastPlant plant){
 freshContext(false);UiKit::broadcastPlant=plant;ClampResult r;
 UiKit::workBand=ImRect(0,60,1440,1000);
 // Title bar of the clamped window: y 90 + half of 13 px font + 2*3 px padding.
 auto& io=ImGui::GetIO();const int last=10;const float titleY=UiKit::workBand.Min.y+30+9.5f;
 for(int frame=0;frame<=last;++frame){
  if(frame==2){io.AddMousePosEvent(1000,titleY);io.AddMouseButtonEvent(0,true);}
  if(frame>=3&&frame<=5)io.AddMousePosEvent(1000+120.f*(frame-2),titleY);
  if(frame==7)io.AddMouseButtonEvent(0,false);
  ImGui::NewFrame();
  // A saved position half off the right edge (imgui.ini), as an existing user may have.
  ImGui::SetNextWindowPos(ImVec2(1200,UiKit::workBand.Min.y+30),ImGuiCond_FirstUseEver);
  ImGui::SetNextWindowSize(ImVec2(500,400),ImGuiCond_FirstUseEver);
  ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
  UiKit::clampToBand(UiKit::workBand);
  ImGuiWindow* w=ImGui::GetCurrentWindow();
  ImGui::TextUnformatted("DJ");
  const float right=w->Pos.x+w->Size.x;
  if(frame==1)r.firstInside=right<=UiKit::workBand.Max.x+.5f&&w->Pos.y>=UiKit::workBand.Min.y-.5f;
  if(frame==6){r.midRight=right;r.midMoveOutside=right>UiKit::workBand.Max.x+.5f&&GImGui->MovingWindow==w;}
  if(frame==last){r.endRight=right;r.releasedInside=right<=UiKit::workBand.Max.x+.5f&&w->Pos.x>=UiKit::workBand.Min.x-.5f;}
  ImGui::End();
  finishFrame();
 }
 dropContext();return r;
}
// 6c P2: the LIVE badge never covers the COLLAPSED floating On Air title bar (6b 1xbg 32 / 2x 58:
// its top-right place hid the close X). A real collapsed window; the badge place is the
// renderer's (top-right of the client at the band top) through badgeClearOfOnAir.
// BadgeOverTitle is the plant that makes the check fire.
struct BadgeClearResult{bool wouldOverlap=false,overlap=true;float badgeTop=0,barTop=0,barBottom=0;};
static BadgeClearResult badgeClearFixture(UiKit::BroadcastPlant plant,float scale,ImVec2 barPos,float barW,bool collapsed,
                                          ImVec2 badge,float top,ImVec2 client){
 freshContext(false);UiKit::broadcastPlant=plant;BadgeClearResult r;
 ImGui::GetStyle().ScaleAllSizes(scale);ImGui::GetStyle().FontScaleMain=scale;
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();
  UiKit::onAirCollapsedTitle=ImRect();
  ImGui::SetNextWindowPos(barPos,ImGuiCond_Always);ImGui::SetNextWindowSize(ImVec2(barW,400),ImGuiCond_Always);
  ImGui::SetNextWindowCollapsed(collapsed,ImGuiCond_Always);
  ImGui::Begin("On Air##hs",nullptr,ImGuiWindowFlags_NoSavedSettings);
  UiKit::noteOnAirTitle();
  const ImRect bar=ImGui::GetCurrentWindow()->TitleBarRect();
  ImGui::End();
  const ImVec2 given(client.x-badge.x,top),pos=UiKit::badgeClearOfOnAir(given,badge,client);
  if(frame==2){
   r.wouldOverlap=bar.Overlaps(ImRect(given.x,given.y,given.x+badge.x,given.y+badge.y));
   r.overlap=bar.Overlaps(ImRect(pos.x,pos.y,pos.x+badge.x,pos.y+badge.y));
   r.badgeTop=pos.y;r.barTop=bar.Min.y;r.barBottom=bar.Max.y;
  }
  finishFrame();
 }
 UiKit::onAirCollapsedTitle=ImRect();dropContext();return r;
}
// F-CTR (lane-DEVTOOLS 2026-12-04): CenterWindowOnAppearance through the S3 floater, the way
// UI_BEGIN_WINDOW runs it: the centre branch of UI_SET_WINDOW_POS (id 0, f[3] = 1:
// SetNextWindowPos(viewport centre, Appearing, 0.5)), then UI_SET_WINDOW_SIZE (f[2] = 0:
// FirstUseEver; f[2] = 2: Appearing), then floaterBeforeBegin, then Begin, every frame. The band top
// (70) sits below ImGui's default first rect (60,60), as the in-world band does under the menu and
// status rows. height 0 = the notification modal (SetWindowSize 350 0): auto height, so the window is
// hidden on its first frame and ImGui holds the centre for the second. height > 0 = the import dialog
// / Preferences (SetWindowSizeOnAppearance): centred on the first frame. After the centred frames a
// user-set position (a drag's end) must stay put: centring is once, on appearance.
struct CentreReading{bool held=false,defaultOutside=false,userKept=false;ImVec2 centre{},pos{},size{};};
static CentreReading centreOnAppearance(float height){
 freshContext(false);UiKit::workBand=ImRect(0,70,1440,1000);
 const char* name="Notice##f_ctr";
 const ImVec2 userPos(100,200);
 CentreReading r;
 for(int frame=0;frame<10;++frame){
  ImGui::NewFrame();
  if(frame==1)if(ImGuiWindow* w=ImGui::FindWindowByName(name)){
   r.held=w->SetWindowPosVal.x!=FLT_MAX;
   r.defaultOutside=!UiKit::workBand.Contains(ImRect(w->Pos.x,w->Pos.y,w->Pos.x+w->SizeFull.x,w->Pos.y+w->SizeFull.y));
  }
  if(frame==6){
   ImGuiWindow* w=ImGui::FindWindowByName(name);
   r.centre=ImVec2(w->Pos.x+w->Size.x*.5f,w->Pos.y+w->Size.y*.5f);r.pos=w->Pos;r.size=w->Size;
   ImGui::SetWindowPos(name,userPos,ImGuiCond_Always);   // where a drag left it
  }
  ImGui::SetNextWindowPos(ImGui::GetMainViewport()->GetCenter(),ImGuiCond_Appearing,ImVec2(.5f,.5f));
  ImGui::SetNextWindowSize(ImVec2(height>0?640:350,height),height>0?ImGuiCond_Appearing:ImGuiCond_FirstUseEver);
  UiKit::floaterBeforeBegin(name,UiKit::workBand,false,ImVec2(0,0));
  ImGui::Begin(name);
  for(int line=0;line<6;++line)ImGui::Text("line %d of the notice body",line);
  ImGui::Button("Accept");
  ImGui::End();
  finishFrame();
 }
 ImGuiWindow* w=ImGui::FindWindowByName(name);
 r.userKept=w->Pos.x==userPos.x&&w->Pos.y==userPos.y;
 dropContext();return r;
}
int main(){
 int cases=0;
 for(int theme=0;theme<3;++theme)for(float scale:{.75f,1.f,1.5f,2.f})for(float width:{400.f,640.f})for(float height:{300.f,850.f}){
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1440,1080);io.DeltaTime=1.f/60;
  io.IniFilename=nullptr;io.LogFilename=nullptr;io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;
  auto* font=io.Fonts->AddFontDefault();
  UiPick::Apply(theme);ImGui::GetStyle().ScaleAllSizes(scale);ImGui::GetStyle().FontScaleMain=scale;
  for(int frame=0;frame<6;++frame){
   ImGui::NewFrame();
   UiKit::Context kit;UIEvent_C events[8]{};uint32_t n=0;char input[256]{},last[256]{};
   auto emit=[&](UICommand_C c){kit.dispatch(c,font,font,input,last,events,n,8);};
   // The production default must yield to a corner/restore command, and a
   // pull-out one-shot changes size without recentering the supplied position.
   auto sizing=command(UiKit::KitBroadcastWindowSize,"",scale,1440,1080);
   const ImVec2 dockPos(90,80),dockSize(320,240),floatPos(110,100);
   if(frame<3){
    ImGui::SetNextWindowPos(dockPos,ImGuiCond_Always);
    ImGui::SetNextWindowSize(dockSize,ImGuiCond_Always);
   }else{
    sizing.id=1;
    ImGui::SetNextWindowPos(floatPos,ImGuiCond_Always);
   }
   emit(sizing);
   const ImVec2 expected=frame<3?dockSize:UiKit::broadcastWindowSize(sizing,font);
   ImGui::Begin("##DJ geometry control",nullptr,ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoInputs);
   const auto measured=ImGui::GetWindowSize(),position=ImGui::GetWindowPos();
   check(std::fabs(measured.x-expected.x)<=1 && std::fabs(measured.y-expected.y)<=1,
         "DJ default yields to dock and restores font-sized pull-out");
   const ImVec2 wantedPos=frame<3?dockPos:floatPos;
   check(std::fabs(position.x-wantedPos.x)<=1 && std::fabs(position.y-wantedPos.y)<=1,
         "DJ default preserves dock/pull-out position");
   ImGui::End();
   ImGui::SetNextWindowPos(ImVec2(0,0),ImGuiCond_Always);
   ImGui::SetNextWindowSize(ImVec2(width,height),ImGuiCond_Always);
   ImGui::Begin("On Air",nullptr,ImGuiWindowFlags_NoSavedSettings);
   const int colorDepth=ImGui::GetCurrentContext()->ColorStack.Size;
   const int styleDepth=ImGui::GetCurrentContext()->StyleVarStack.Size;
   emit(command(UiKit::KitBroadcastBegin,"",scale));
   const ImVec4 plate=ImGui::GetStyleColorVec4(ImGuiCol_ChildBg);
   check(UiPick::Contrast(ImGui::GetStyleColorVec4(ImGuiCol_Text),plate)>=4.5f,"normal DJ text contrast");
   check(UiPick::Contrast(UiKit::broadcastStateInk(1),plate)>=4.5f,"LIVE text contrast");
   check(UiPick::Contrast(UiKit::broadcastStateInk(2),plate)>=4.5f,"CLIP text contrast");
   check(std::fabs(plate.x-plate.z)<.03f,"near-neutral DJ plate");
   // A body shorter than the top row + 4 em (e.g. 2x in 400 x 300) has no pin: Begin already
   // opened the region inside it, so the body is the region's parent.
   auto* root=ImGui::GetCurrentWindow();
   if(kit.pinMode==UiKit::Context::PinNone)root=root->ParentWindow;
   check(std::strstr(root->Name,"##dj_body")&&(root->Flags&ImGuiWindowFlags_NoScrollbar)&&(root->Flags&ImGuiWindowFlags_NoScrollWithMouse),
         "the DJ body never scrolls: one scroll region");
   ImGui::Button("Go Live");ImGui::SameLine();ImGui::Button("Stop");ImGui::SameLine();
   emit(command(UiKit::KitBroadcastState,"LIVE",1));
   emit(command(UiKit::KitBroadcastMeta,"Time 1:23:45   Listeners --"));
   emit(command(UiKit::KitBroadcastPin));
   emit(command(UiKit::KitLevelMeter,"INPUT L",.71f,.18f,1));ImGui::SameLine();
   emit(command(UiKit::KitLevelMeter,"R",.56f,.14f));
   if(frame>0){
    const auto item=ImGui::GetItemRectMax(),clip=ImGui::GetCurrentWindow()->InnerClipRect.Max;
    check(item.x<=clip.x+1,"meter fits the live child width");
   }
   emit(command(UiKit::KitLevelMeter,"MIX L",.56f,.14f,1));ImGui::SameLine();
   emit(command(UiKit::KitLevelMeter,"R",.45f,.11f));
   ImGui::TextUnformatted("Peak markers: maximum since reset");ImGui::SameLine();ImGui::Button("Reset");
   ImGui::Separator();
   emit(command(UiKit::KitBroadcastSetupBegin));
   auto* region=ImGui::GetCurrentWindow();
   check(region==kit.broadcastRegion&&std::strstr(region->Name,"##broadcast_setup")&&
         !(region->Flags&ImGuiWindowFlags_NoScrollWithMouse),"setup is the one scroll region");
   if(frame>=3){
    check(kit.pinMode!=UiKit::Context::PinUndecided&&kit.pinMode!=UiKit::Context::PinLegacy,"the pin is decided");
    if(kit.pinMode==UiKit::Context::PinFull)
     check(region->Size.y+1>=8*ImGui::GetFontSize(),"a pinned full block leaves an eight-em region");
   }
   ImGui::Button("Source and microphone");
   ImGui::TextUnformatted("Profile / password / title");
   emit(command(UiKit::KitBroadcastSetupEnd));
   if(frame>=2&&height==300&&scale>=1.5f){
    check(region->ScrollMax.y>0,"short high-scale dock exposes vertical overflow");
    if(frame>=4)check(region->Scroll.y>0,"mouse wheel inside the region reaches the overflow");
    io.AddMousePosEvent((region->InnerClipRect.Min.x+region->InnerClipRect.Max.x)*.5f,
                        (region->InnerClipRect.Min.y+region->InnerClipRect.Max.y)*.5f);
    io.AddMouseWheelEvent(0,-10);
   }
   emit(command(UiKit::KitBroadcastEnd));
   check(ImGui::GetCurrentContext()->ColorStack.Size==colorDepth,"DJ colours restored");
   check(ImGui::GetCurrentContext()->StyleVarStack.Size==styleDepth,"DJ style restored");
   ImGui::End();
   emit(command(UiKit::KitBroadcastBadgeBegin,"",scale));
   ImGui::SetNextWindowPos(ImVec2(900,40),ImGuiCond_Always); // clear of the On Air wheel point
   ImGui::Begin("##dj_live",nullptr,ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_AlwaysAutoResize);
   emit(command(UiKit::KitBroadcastState,"Connecting 123:59:59",3));
   ImGui::SameLine();ImGui::Button("DJ");ImGui::SameLine();ImGui::Button("Stop");
   if(frame>=3)check(ImGui::GetItemRectMax().x<=ImGui::GetCurrentWindow()->InnerClipRect.Max.x+1,
                     "auto-sized badge keeps long-state Stop inside its clip");
   ImGui::TextUnformatted("OFF AIR: device disconnected");
   ImGui::End();
   emit(command(UiKit::KitBroadcastBadgeEnd));
   check(ImGui::GetCurrentContext()->ColorStack.Size==0,"badge colours restored");
   check(ImGui::GetCurrentContext()->StyleVarStack.Size==0,"badge style restored");
   ImGui::Render();
   if(frame>0)check(ImGui::GetDrawData()->TotalVtxCount>0,"real draw commands");
   for(auto* tex:ImGui::GetPlatformIO().Textures)
    if(tex->Status==ImTextureStatus_WantCreate||tex->Status==ImTextureStatus_WantUpdates){tex->SetTexID(1);tex->SetStatus(ImTextureStatus_OK);}
  }
  ++cases;UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 std::printf("DJ_UI_CPU_PASS cases=%d theme_neutral_contrast_short_dock_wheel_setup_long_badge_meter_bounds_balanced_stacks\n",cases);

 using Plant=UiKit::BroadcastPlant;
 const struct{Fixture fixture;bool visible;}expected[]={
  {Fixture::Open,true},{Fixture::Collapsed,false},{Fixture::Scrolled,false},{Fixture::Absent,false},
  {Fixture::Covered,false},{Fixture::UnderBadge,true},{Fixture::DockFront,true},{Fixture::DockBehind,false}};
 int fixtures=0;
 for(const auto& e:expected){
  const Reading r=readVisibility(e.fixture,Plant::None);
  std::printf("DJ_STATE_VISIBLE fixture=%s expected=%d afterNewFrame=%d afterRender=%d\n",
              fixtureName(e.fixture),e.visible,r.afterNewFrame,r.afterRender);
  check(r.afterNewFrame==e.visible&&r.afterRender==e.visible,"badge yields only while the On Air phase label is on screen");
  if(e.fixture==Fixture::Collapsed)check(r.beforeCollapse,"the same label read visible before its window collapsed");
  ++fixtures;
 }
 // Negative controls: each planted rule must read a hidden label as visible (fires).
 const struct{Plant plant;const char* name;Fixture fixture;}plants[]={
  {Plant::ReachedIsVisible,"reached-is-visible",Fixture::Collapsed},{Plant::ReachedIsVisible,"reached-is-visible",Fixture::Scrolled},
  {Plant::ReachedIsVisible,"reached-is-visible",Fixture::DockBehind},{Plant::ReachedIsVisible,"reached-is-visible",Fixture::Covered},
  {Plant::NoCoverCheck,"no-cover-check",Fixture::Covered}};
 int fired=0;
 for(const auto& p:plants){
  const Reading r=readVisibility(p.fixture,p.plant);
  std::printf("DJ_STATE_NEGCTL plant=%s fixture=%s afterNewFrame=%d afterRender=%d\n",p.name,fixtureName(p.fixture),r.afterNewFrame,r.afterRender);
  check(r.afterNewFrame&&r.afterRender,"NEGCTL fires: the planted rule reads a hidden label as visible");
  ++fired;
 }
 const SectionResult section=clickSection(Plant::None);
 std::printf("DJ_SECTION toggles=%d open=%d collapsedToggles=%d\n",section.toggles,section.open,section.skippedToggles);
 check(section.toggles==1&&section.open,"one header click reports exactly one toggle and the section follows it");
 check(section.skippedToggles==0,"a collapsed window never reports a section toggle");
 const SectionResult planted=clickSection(Plant::NoSectionSkipGuard);
 std::printf("DJ_SECTION_NEGCTL plant=no-section-skip-guard collapsedToggles=%d\n",planted.skippedToggles);
 check(planted.skippedToggles>0,"NEGCTL fires: without the SkipItems guard a collapsed window reports toggles");
 std::printf("DJ_STATE_VISIBLE_PASS fixtures=%d negctl_fired=%d/%d section_negctl_fired=1\n",fixtures,fired,int(sizeof(plants)/sizeof(plants[0])));

 // F1 (a): 2x, 650-px client, every DJ scroll at its end: the phase label stays pinned and
 // on screen (no badge). NEGCTL: the run-5 nested scroll carries it out.
 const PinResult bottom=pinFixture(Plant::None,true,false);
 std::printf("DJ_PIN_BOTTOM mode=%d labelVisible=%d labelInClip=%d regionH=%.0f\n",bottom.mode,bottom.labelVisible,bottom.labelInClip,bottom.regionH);
 check(bottom.labelVisible&&bottom.labelInClip,"2x 650-px client scrolled to the bottom keeps the phase label on screen");
 check(bottom.mode==int(UiKit::Context::PinRow),"2x 650-px client pins the top row (the full block does not fit)");
 const PinResult oldBottom=pinFixture(Plant::NestedScroll,true,true);
 std::printf("DJ_PIN_NEGCTL plant=nested-scroll bodyScrollMax=%.0f labelBottom=%.0f labelVisible=%d\n",
             oldBottom.bodyScrollMax,oldBottom.labelBottom,oldBottom.labelVisible);
 refuse(oldBottom.bodyScrollMax>oldBottom.labelBottom,"run-5 layout overflows past the label at 2x on the 650-px client");
 check(!oldBottom.labelVisible,"NEGCTL fires: the nested scroll carries the phase label out (the badge would show)");
 // F1 (b): 2x FAILED at scroll-top shows the whole reason and the next-step line.
 const PinResult top=pinFixture(Plant::None,false,false),oldTop=pinFixture(Plant::NestedScroll,false,true);
 std::printf("DJ_PIN_FAILED_TOP mode=%d fault=%d next=%d (run-5 layout: fault=%d next=%d)\n",
             top.mode,top.faultTop,top.nextTop,oldTop.faultTop,oldTop.nextTop);
 check(top.faultTop&&top.nextTop,"2x FAILED at scroll-top shows the whole reason and the next step");
 // F2: the FAILED badge grows to fit its wrapped reason. NEGCTL: run-5 wrap rules.
 for(float scale:{1.f,2.f}){
  const BadgeResult b=badgeFixture(Plant::None,scale);
  std::printf("DJ_BADGE scale=%.0f oneRow=%d reasonInside=%d reasonLines=%d width=%.0f\n",scale,b.oneRow,b.reasonInside,b.reasonLines,b.width);
  check(b.oneRow,"FAILED badge keeps its label, DJ and Dismiss on one row");
  check(b.reasonInside,"FAILED badge grows to fit its wrapped reason: nothing clipped");
  check(b.reasonLines<=2,"FAILED badge reason wraps at the badge width, not down a column");
 }
 const BadgeResult oldBadge=badgeFixture(Plant::BadgeWrapAtWindow,1);
 std::printf("DJ_BADGE_NEGCTL plant=badge-wrap-at-window oneRow=%d reasonInside=%d reasonLines=%d width=%.0f\n",
             oldBadge.oneRow,oldBadge.reasonInside,oldBadge.reasonLines,oldBadge.width);
 check(!oldBadge.oneRow,"NEGCTL fires: run-5 wrap rules keep a narrow start a narrow column");
 // F3: no keyboard-focus ring on a hotkey/mouse open; the badge never takes the focus.
 const bool ring=navRingAfterOpen(Plant::None),oldRing=navRingAfterOpen(Plant::NoNavQuiet);
 const bool taken=badgeTakesFocus(Plant::None),oldTaken=badgeTakesFocus(Plant::BadgeTakesFocus);
 std::printf("DJ_NAV ring=%d badgeFocus=%d (NEGCTL no-nav-quiet ring=%d, badge-takes-focus badgeFocus=%d)\n",ring,taken,oldRing,oldTaken);
 check(!ring,"Alt+D / mouse open leaves no keyboard-focus ring");
 check(!taken,"the appearing badge does not take the focus");
 check(oldRing,"NEGCTL fires: without KitNavQuiet the ring stays visible");
 check(oldTaken,"NEGCTL fires: run-5 badge flags take the focus on appearing");
 // F4: meters = greys + the theme accent, with a visible track, in every theme.
 for(int theme=0;theme<3;++theme){
  const InkResult m=meterInks(theme,Plant::None),o=meterInks(theme,Plant::OldMeterInks);
  std::printf("DJ_METER theme=%d accentFill=%d edge=%.2f fillTrack=%.2f (NEGCTL old-meter-inks accentFill=%d edge=%.2f)\n",
              theme,m.accentFill,m.edgeContrast,m.fillTrack,o.accentFill,o.edgeContrast);
  check(m.accentFill,"meter fill is the theme accent");
  check(m.edgeContrast>=3,"meter track edge holds 3:1 on the plate");
  check(m.fillTrack>=2,"meter level reads against its track");
  check(!o.accentFill&&o.edgeContrast<3,"NEGCTL fires: run-5 meters (ink bars, track lost in the plate)");
 }
 std::printf("DJ_F1F4_PASS pin_bottom pin_failed_top badge_fit nav_quiet badge_no_focus meter_accent negctl_fired=5\n");

 // 6b S1: the 1x PinFull region takes the wheel; the pinned status block scrolls nothing.
 const WheelResult wIn=wheelFixture(Plant::None,true),wOut=wheelFixture(Plant::None,false);
 std::printf("DJ_WHEEL_PINFULL mode=%d regionMax=%.0f inRegion=%.0f/%.0f overPinned=%.0f/%.0f (region/body scroll)\n",
             wIn.mode,wIn.regionMax,wIn.regionScroll,wIn.bodyScroll,wOut.regionScroll,wOut.bodyScroll);
 refuse(wIn.mode==int(UiKit::Context::PinFull)&&wOut.mode==int(UiKit::Context::PinFull)&&wIn.regionMax>0,
        "1x tall On Air pins the full status block and its setup overflows");
 check(wIn.regionScroll>0,"a wheel notch inside the PinFull region scrolls it");
 check(wOut.regionScroll==0&&wOut.bodyScroll==0,"a wheel over the pinned status block scrolls nothing");
 // Run 5's body only scrolls when the 8-em setup child no longer fits under the status block:
 // at 300 px it filled the rest (bodyMax 0, B2 3c905bf7), so the plant is 200 px.
 const WheelResult nIn=wheelFixture(Plant::RegionNoWheel,true),nOut=wheelFixture(Plant::NestedScroll,false,200);
 std::printf("DJ_WHEEL_NEGCTL region-no-wheel inRegion=%.0f | nested-scroll(200 px) bodyMax=%.0f overStatus=%.0f/%.0f\n",
             nIn.regionScroll,nOut.bodyMax,nOut.regionScroll,nOut.bodyScroll);
 refuse(nOut.bodyMax>0,"the nested-scroll plant's body overflows (else its wheel NEGCTL proves nothing)");
 check(nIn.regionScroll==0,"NEGCTL fires: a region that refuses the wheel stays at the top");
 check(nOut.regionScroll>0||nOut.bodyScroll>0,"NEGCTL fires: the run-5 scrolling body takes a wheel over the status block");
 // 6b (a): clamp on the first frame and when a move ends; never mid-move.
 const ClampResult c=clampFixture(Plant::None),cMove=clampFixture(Plant::ClampWhileMoving),cNone=clampFixture(Plant::NoClamp);
 std::printf("DJ_CLAMP firstInside=%d midMoveOutside=%d midRight=%.0f releasedInside=%d endRight=%.0f "
             "(NEGCTL clamp-while-moving midMoveOutside=%d; no-clamp firstInside=%d releasedInside=%d)\n",
             c.firstInside,c.midMoveOutside,c.midRight,c.releasedInside,c.endRight,cMove.midMoveOutside,cNone.firstInside,cNone.releasedInside);
 check(c.firstInside,"a saved position off the band is clamped on the window's first frame");
 check(c.midMoveOutside,"a window being moved is never clamped (a corner-wedge drop lands where released)");
 check(c.releasedInside,"after the move ends the window is whole inside the band");
 check(!cMove.midMoveOutside,"NEGCTL fires: clamping mid-move pulls the dragged window back");
 check(!cNone.firstInside&&!cNone.releasedInside,"NEGCTL fires: without the clamp the window stays off the band");
 std::printf("DJ_6B_PASS wheel_pinfull wheel_pinned_neg clamp_first clamp_not_mid_move clamp_release negctl_fired=4\n");

 // 6c P2 at the 6b geometry (client 1136x642; 1x bar x 195 w 744 at the band top 65, badge 219x43;
 // 2x bar x 37 w 1061 at 95, badge 429x85).
 const ImVec2 client(1136,642);
 const BadgeClearResult b1=badgeClearFixture(Plant::None,1,ImVec2(195,65),744,true,ImVec2(219,43),65,client);
 const BadgeClearResult b2=badgeClearFixture(Plant::None,2,ImVec2(37,95),1061,true,ImVec2(429,85),95,client);
 for(const auto* b:{&b1,&b2}){
  std::printf("DJ_BADGE_CLEAR scale=%d wouldOverlap=%d overlap=%d badgeTop=%.0f barBottom=%.0f\n",
              b==&b1?1:2,b->wouldOverlap,b->overlap,b->badgeTop,b->barBottom);
  refuse(b->wouldOverlap,"the top-right badge place covers the collapsed On Air bar (else the fixture proves nothing)");
  check(!b->overlap&&b->badgeTop>=b->barBottom,"the badge hangs below the collapsed On Air bar, clear of its X and arrow");
 }
 // (Names avoid windows.h's empty `far`/`near` macros.)
 const BadgeClearResult expanded=badgeClearFixture(Plant::None,1,ImVec2(195,65),744,false,ImVec2(219,43),65,client);
 const BadgeClearResult away=badgeClearFixture(Plant::None,1,ImVec2(10,65),300,true,ImVec2(219,43),65,client);
 const BadgeClearResult edge=badgeClearFixture(Plant::None,1,ImVec2(800,612),300,true,ImVec2(219,43),600,client);
 std::printf("DJ_BADGE_CLEAR_CTRL expandedTop=%.0f awayTop=%.0f edgeWould=%d edgeOverlap=%d edgeBottom=%.0f edgeBarTop=%.0f\n",
             expanded.badgeTop,away.badgeTop,edge.wouldOverlap,edge.overlap,edge.badgeTop+43,edge.barTop);
 check(expanded.badgeTop==65,"an expanded On Air leaves the badge where it was given");
 check(!away.wouldOverlap&&away.badgeTop==65,"a collapsed bar elsewhere leaves the badge where it was given");
 refuse(edge.wouldOverlap,"the edge fixture's badge place covers the bar");
 check(!edge.overlap&&edge.badgeTop+43<=edge.barTop,"at the client bottom the badge goes above the collapsed bar");
 const BadgeClearResult badgePlant=badgeClearFixture(Plant::BadgeOverTitle,1,ImVec2(195,65),744,true,ImVec2(219,43),65,client);
 std::printf("DJ_BADGE_CLEAR_NEGCTL plant=badge-over-title overlap=%d\n",badgePlant.overlap);
 check(badgePlant.overlap,"NEGCTL fires: without the rule the badge covers the collapsed bar (6b 1xbg 32 / 2x 58)");
 std::printf("DJ_6C_PASS badge_clear_1x badge_clear_2x badge_ctrl_expanded badge_ctrl_far badge_edge negctl_fired=1\n");
 // F-CTR: the viewport centre is (720,540) (freshContext: 1440x1080).
 const CentreReading modal=centreOnAppearance(0),sized=centreOnAppearance(552);
 for(const auto* c:{&modal,&sized})
  std::printf("F_CTR %s held=%d defaultOutside=%d pos=%.1f,%.1f size=%.1fx%.1f centre=%.1f,%.1f userKept=%d\n",
              c==&modal?"modal-auto-height":"sized-on-appearance",c->held,c->defaultOutside,c->pos.x,c->pos.y,
              c->size.x,c->size.y,c->centre.x,c->centre.y,c->userKept);
 refuse(modal.held&&modal.defaultOutside,"the modal fixture holds its centre past frame 1 with the default rect outside the band (else it proves nothing)");
 refuse(!sized.held,"the sized fixture takes its centre on frame 1 (the import / Preferences path)");
 check(std::fabs(modal.centre.x-720)<=1&&std::fabs(modal.centre.y-540)<=1,"an auto-height window centred on appearance lands centred, not at the band's top-left");
 check(std::fabs(sized.centre.x-720)<=1&&std::fabs(sized.centre.y-540)<=1,"a window sized on appearance stays centred");
 check(modal.userKept&&sized.userKept,"after the centred frame a user-set position stays put (centring is once, on appearance)");
 std::printf("F_CTR_PASS modal_centred sized_centred user_pos_kept\n");
}
