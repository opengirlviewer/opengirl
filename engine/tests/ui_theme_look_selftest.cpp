// The look of the three themes (ui_theme_look.h): every word and every control can be seen, on the pixels the textures
// really bake and with a black or a white scene behind the 10 percent glass. CPU only. The look before 12-27 fails
// this (tick box edges 1.1:1, Cottage links = body text): run with --old to see it fail.
#include "../ui_pick_theme.h"
#include "../ui_window_chrome.h"
#include "../ui_status_layout.h"
#include <cstdio>
#include <cstring>
#include <string>
using namespace UiPick;
static int bad=0,checks=0;
static void need(int th,const char* what,float got,float bar){++checks;if(got<bar){++bad;std::printf("FAIL theme=%d %s %.2f (bar %.2f)\n",th,what,got,bar);}}
static ImVec4 mix(ImVec4 a,ImVec4 b,float t){ImVec4 r=ImLerp(a,b,t);r.w=1;return r;}
// Worst of: as it is, black scene, white scene behind the glass.
static float worst(ImVec4 ink,ImVec4 fill){
 return ImMin(Contrast(ink,fill),ImMin(Contrast(ink,mix(fill,Hex(0),.1f)),Contrast(ink,mix(fill,Hex(0xFFFFFF),.1f))));
}
// The darkest / lightest pixel a texture makes of a fill.
static float textured(ImVec4 ink,ImVec4 fill,TexSpec t,unsigned col,float keep){
 float low=99;
 for(int y=0;y<512;y+=3)for(int x=0;x<512;x+=3){
  const ImVec4 px=ImGui::ColorConvertU32ToFloat4(UiLook::TilePixel(t,col,x,y));
  low=ImMin(low,Contrast(ink,mix(fill,px,px.w*keep)));
 }return low;
}
static bool MarkWidthIsZero(){return UiLook::MarkWidth(800,30)==0&&UiLook::StripHeight(false)==0&&UiLook::TitleLift(false)==0;}
// The title of a real window, on the triangles ImGui emits: its letters (tails too) stand above the edge that fills the
// bottom of the bar; minimized there is no edge, and the cover beside the buttons hides the whole of a long title.
static void titleBar(int th,float scale,bool minimized){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();
 auto& s=ImGui::GetStyle();Apply(th);UiLook::Metrics(s,scale);s.FontScaleMain=scale;s.FramePadding=ImVec2(4*scale,4*scale);
 s.WindowMenuButtonPosition=ImGuiDir_None;
 char name[200];for(int i=0;i<199;++i)name[i]="gypqj"[i%5];name[199]=0;
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,50));ImGui::SetNextWindowSize(ImVec2(700,400));ImGui::SetNextWindowCollapsed(minimized);
  bool open=true;ImGui::Begin(name,&open);ImGuiWindow* w=ImGui::GetCurrentWindow();ImDrawList* dl=w->DrawList;
  const ImRect tb=w->TitleBarRect();const ImVec2 white=ImGui::GetDrawListSharedData()->TexUvWhitePixel;
  float top=1e9f,bottom=0;int letters=0;
  for(const auto& v:dl->VtxBuffer)if(v.col==ImGui::GetColorU32(TitleInk())&&v.uv.x!=white.x&&v.uv.y!=white.y&&v.pos.y<=tb.Max.y+1){
   top=ImMin(top,v.pos.y);bottom=ImMax(bottom,v.pos.y);++letters;}
  const int v0=dl->VtxBuffer.Size;
  UiChrome::titleButtons(0,true,ImGui::GetFontSize(),s.FramePadding,ImGui::CalcTextSize(name).x,ImVec2(700,400),true,ImRect(0,0,1600,900));
  if(frame==2){
   const bool fills=L().edge==EdgeGingham||L().edge==EdgeLine;
   const float edgeTop=tb.Max.y-(fills&&!minimized?L().edgeH*scale:0);
   need(th,"title letters were drawn",float(letters),40);
   need(th,"title inside its bar",top-tb.Min.y,0);need(th,"room between title and edge",edgeTop-bottom,0);
   float cover=0;for(int i=v0;i<v0+4&&i<dl->VtxBuffer.Size;++i)cover=ImMax(cover,dl->VtxBuffer[i].pos.y);
   need(th,"cover over a long title",cover-bottom,0);
  }
  ImGui::End();ImGui::Render();
 }
 ForgetMaterials();ImGui::DestroyContext();
}
// A real window with a list in it: the page runs from its top colour to its bottom colour, the list is solid and has its line.
static void ground(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 frostFramePercent=10;const Look& l=L();
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,50));ImGui::SetNextWindowSize(ImVec2(700,600));ImGui::Begin("page");
  ImGuiWindow* w=ImGui::GetCurrentWindow();int top=0,bot=0;
  // The soft edge puts a corner half a pixel inside, where the run of colour is one step on.
  auto near=[](ImU32 a,ImU32 b){for(int k=0;k<32;k+=8)if(std::abs(int(a>>k&255)-int(b>>k&255))>1)return false;return true;};
  for(const auto& v:w->DrawList->VtxBuffer){if(near(v.col,UiLook::Col(l.pageTop)))++top;if(near(v.col,UiLook::Col(l.pageBot)))++bot;}
  // ImGui draws the background of a child into its parent's list.
  const int from=w->DrawList->VtxBuffer.Size;
  ImGui::BeginChild("list",ImVec2(300,300));int line=0,glass=0,white=0;
  for(int i=from;i<w->DrawList->VtxBuffer.Size;++i){
   const ImU32 col=w->DrawList->VtxBuffer[i].col,a=col>>IM_COL32_A_SHIFT&255;
   if(col==UiLook::Col(l.cardLine))++line;if(col==UiLook::Col(l.p.well))++white;if((col|IM_COL32_A_MASK)==UiLook::Col(0xFFFFFF)&&a&&a<255)++glass;
  }
  ImGui::EndChild();
  const ImVec2 margin=UiLook::ListMargin("##chat_scroll",0),low=UiLook::ListMargin("##friends_scroll",40);
  need(th,"list: words clear of its edge",margin.x>=8&&margin.y>0&&low.x>=8&&low.y==0?1.f:0.f,1);
  for(const char* own:{"##inv_tree","##worldmapcanvas","##ellie_head","##ellie_scrollback","##babysuite-body"})need(th,"list: contents with their own places stay",UiLook::ListMargin(own,0).x==0?1.f:0.f,1);
  w->WindowRounding=7;w->WindowBorderSize=1;const ImVec2 lo=w->Pos,hi(w->Pos.x+w->Size.x,w->Pos.y+w->Size.y);const int before=w->DrawList->VtxBuffer.Size;
  need(th,"a plate over the whole window",UiLook::WholePlate(w,lo,hi,0xFF123456)?1.f:0.f,1);
  float corner=1e9f;for(int i=before;i<w->DrawList->VtxBuffer.Size;++i){const ImVec2 p=w->DrawList->VtxBuffer[i].pos;corner=ImMin(corner,p.x-lo.x+p.y-lo.y);}
  need(th,"its corner is round",corner,3);
  need(th,"a plate over a part is left alone",UiLook::WholePlate(w,ImVec2(lo.x+9,lo.y),hi,0xFF123456)?0.f:1.f,1);
  ImGui::End();ImGui::Render();
  if(frame<2)continue;
  need(th,"page: top colour",float(top),1);need(th,"page: bottom colour",float(bot),1);
  need(th,"list: solid card",float(white),4);need(th,"list: its line",float(line),4);need(th,"list: the scene in it",float(glass),4);
 }
 frostFramePercent=0;ForgetMaterials();ImGui::DestroyContext();
}
// Chat at its newest line: some box height cuts a line at the top edge; with the clip no line is cut there, and never a whole one is hidden.
static void wholeLines(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 int cutBefore=0;
 for(int extra=0;extra<24;++extra)for(int frame=0;frame<4;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,50));ImGui::SetNextWindowSize(ImVec2(700,600));ImGui::Begin("page");
  ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(8,4));ImGui::BeginChild("##chat_scroll",ImVec2(400,float(200+extra)),ImGuiChildFlags_AlwaysUseWindowPadding);ImGui::PopStyleVar();
  const ImGuiWindow* w=ImGui::GetCurrentWindow();const float cut=UiLook::WholeLines("##chat_scroll"),edge=w->InnerRect.Min.y,step=ImTrunc(ImGui::GetTextLineHeight()+ImGui::GetStyle().ItemSpacing.y);
  bool before=false,after=false;float first=1e9f;
  for(int i=0;i<40;++i){
   ImGui::Text("line %d",i);const float a=ImGui::GetItemRectMin().y,b=ImGui::GetItemRectMax().y;
   if(a<edge-1&&b>edge+1)before=true;if(a<edge+cut-1&&b>edge+cut+1)after=true;if(a>=edge+cut-1)first=ImMin(first,a);
  }
  ImGui::SetScrollHereY(1);
  if(frame==3){
   cutBefore+=before;
   need(th,"chat: no line cut at the top",after?0.f:1.f,1);need(th,"chat: no whole line hidden",first-edge<step+1?1.f:0.f,1);
   need(th,"another list is left alone",UiLook::WholeLines("##friends_scroll")==0?1.f:0.f,1);
  }
  ImGui::EndChild();ImGui::End();ImGui::Render();
 }
 need(th,"chat: without it lines were cut",float(cutBefore),8);
 ForgetMaterials();ImGui::DestroyContext();
}
// GothGirl keeps her look, but a plate over a whole window has the window's corners and "on" has its dot.
static void oldLookParts(int th,bool old){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);
 ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,50));ImGui::SetNextWindowSize(ImVec2(400,200));ImGui::Begin("page");
 ImGuiWindow* w=ImGui::GetCurrentWindow();w->WindowRounding=7;w->WindowBorderSize=1;const ImVec2 lo=w->Pos,hi(w->Pos.x+w->Size.x,w->Pos.y+w->Size.y);
 need(th,"a plate over a whole window",UiLook::WholePlate(w,lo,hi,0xFF123456)!=old?1.f:0.f,1);
 const float more=UiLook::BarSwitchWidth("Sound",true,true)-UiLook::BarSwitchWidth("Sound",true,false);
 need(th,"room for the dot of Sound and Music",more==(UiLook::PartsOnly()?UiLook::SwitchDotW:0)?1.f:0.f,1);
 need(th,"chat as before with the old look",!old||UiLook::WholeLines("##chat_scroll")==0?1.f:0.f,1);
 ImGui::End();ImGui::Render();ForgetMaterials();ImGui::DestroyContext();
}
// Real buttons: the picked one has its rim and lip, pressed the lip is gone, a plain one has only the pale line, and a
// box to type in keeps the darker edge.
static void buttons(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 const Look& l=L();ImVec2 at(0,0);
 for(int frame=0;frame<8;++frame){
  const bool press=frame>=5;if(press){io.AddMousePosEvent(at.x,at.y);if(frame==6)io.AddMouseButtonEvent(0,true);}
  ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,50));ImGui::SetNextWindowSize(ImVec2(700,600));ImGui::Begin("page");
  auto* dl=ImGui::GetWindowDrawList();auto count=[&](int from,unsigned h){int n=0;for(int i=from;i<dl->VtxBuffer.Size;++i)if(dl->VtxBuffer[i].col==UiLook::Col(h))++n;return float(n);};
  int v=dl->VtxBuffer.Size;for(int c:{ImGuiCol_Button,ImGuiCol_ButtonHovered,ImGuiCol_ButtonActive})ImGui::PushStyleColor(c,Hex(l.p.selected));
  ImGui::Button("Picked");ImGui::PopStyleColor(3);at=ImVec2((ImGui::GetItemRectMin().x+ImGui::GetItemRectMax().x)*.5f,(ImGui::GetItemRectMin().y+ImGui::GetItemRectMax().y)*.5f);
  if(frame==4){need(th,"picked button: rim",count(v,l.onRim),4);if(l.onLipH>0)need(th,"picked button: lip",count(v,l.onLip),4);}
  if(frame==7){need(th,"pressed button: rim",count(v,l.onRim),4);need(th,"pressed button: no lip",l.onLipH>0&&count(v,l.onLip)?0.f:1.f,1);}
  v=dl->VtxBuffer.Size;ImGui::Button("Plain");
  if(frame==4){need(th,"plain button: its line",count(v,l.line),4);need(th,"plain button: no rim, no lip",count(v,l.onRim)+(l.onLipH>0?count(v,l.onLip):0)?0.f:1.f,1);}
  static bool tick=false;v=dl->VtxBuffer.Size;ImGui::Checkbox("Tick",&tick);
  if(frame==4)need(th,"tick box: the darker edge",count(v,l.p.border),4);
  v=dl->VtxBuffer.Size;if(ImGui::BeginTabBar("tabs")){if(ImGui::BeginTabItem("One"))ImGui::EndTabItem();if(ImGui::BeginTabItem("Two"))ImGui::EndTabItem();ImGui::EndTabBar();}
  if(frame==4)need(th,"picked tab: rim",count(v,l.onRim),4);
  if(UiLook::HasRows()){
   const float left=ImGui::GetCursorScreenPos().x,wide=ImGui::GetContentRegionAvail().x;
   v=dl->VtxBuffer.Size;UiLook::RowButton("  a row",false);const ImVec2 a0=ImGui::GetItemRectMin(),a1=ImGui::GetItemRectMax();
   if(frame==4){
    need(th,"row: the whole width",a1.x-a0.x,wide-1);need(th,"row: starts at the left",a0.x==left?1.f:0.f,1);
    need(th,"row: no plate, no line",count(v,l.p.button)+count(v,l.line)?0.f:1.f,1);need(th,"row: tall enough for its words",a1.y-a0.y,ImGui::GetTextLineHeight());
   }
   const std::string name(200,'m');UiLook::RowButton(name.c_str(),false);
   if(frame==4)need(th,"row: a long name is not cut",ImGui::GetItemRectSize().x,ImGui::CalcTextSize(name.c_str()).x);
   v=dl->VtxBuffer.Size;UiLook::RowButton("  picked",true);
   if(frame==4){
    need(th,"rows touch",ImGui::GetItemRectMin().y==a1.y+(a1.y-a0.y)?1.f:0.f,1);
    need(th,"picked row: tint",count(v,l.rowPick),4);need(th,"picked row: its bar",count(v,l.p.accent),4);
   }
  }
  ImGui::End();ImGui::Render();
 }
 ForgetMaterials();ImGui::DestroyContext();
}
// The page shows more of the scene than the user's number, and every word on it still reads over a black scene. A
// window's shadow lies outside it. A strip is one plate, and the plain buttons in it have no line.
static void parts(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);const Look& l=L();
 for(float user:{0.f,10.f,20.f})for(int frame=0;frame<3;++frame){
  frostPercent=user;BeginFrostFrame();ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(400,300));ImGui::SetNextWindowSize(ImVec2(500,400));ImGui::Begin("page");
  auto* dl=ImGui::GetWindowDrawList();if(frame<2){ImGui::End();ImGui::Render();continue;}
  float glass=0;for(const auto& d:dl->CmdBuffer)if(d.ElemCount&&d.TexRef._TexID==frostTextureId)glass=float(dl->VtxBuffer[d.VtxOffset+dl->IdxBuffer[d.IdxOffset]].col>>IM_COL32_A_SHIFT&255)/255;
  const float want=UiLook::SceneShare(UiLook::GroundPage);need(th,"page: the theme's own strength at 10",user!=10||std::fabs(want-.1f*l.pageScene)<.001f?1.f:0.f,1);need(th,"page: its share of the scene",std::fabs(glass-want)<.006f?1.f:0.f,1);
  ImVec4 back=Hex(l.pageTop);back.x*=1-want;back.y*=1-want;back.z*=1-want;
  need(th,"on the page",UiLook::OnPage()?1.f:0.f,1);need(th,"text on the page, black scene",Contrast(Hex(l.p.text),back),4.5f);
  for(ImVec4 c:{Hex(l.p.secondary),Hex(l.info),Hex(l.warn),Hex(l.danger),Hex(l.p.hint)}){
   need(th,"quiet word on the page, black scene",Contrast(UiLook::PageInk(c),back),4.5f);need(th,"a name on the page, black scene",Contrast(UiLook::PageInk(c,false),back),4.5f);
   need(th,"quiet word on the page, thin strokes",Contrast(ImLerp(back,UiLook::PageInk(c),UiLook::QuietCover),back),4.5f);}
  int out=0,in=0;for(const auto& v:dl->VtxBuffer)if((v.col&~IM_COL32_A_MASK)==(UiLook::Col(l.shadow)&~IM_COL32_A_MASK)){
   if(v.pos.x>406&&v.pos.x<894&&v.pos.y>306&&v.pos.y<694)++in;else ++out;}
  need(th,"window: its shadow",float(out),60);need(th,"window: no shadow under it",in?0.f:1.f,1);
  ImGui::BeginChild("list",ImVec2(200,60));need(th,"a card is not the page",UiLook::WordsOn()==UiLook::GroundCard?1.f:0.f,1);
  {// the scene in a list too, and every word on it reads over a black scene; the plain inks would not
   const float in=UiLook::SceneShare(UiLook::GroundCard);int panes=0;float last=0;
   for(const auto& d:dl->CmdBuffer)if(d.ElemCount&&d.TexRef._TexID==frostTextureId){++panes;last=float(dl->VtxBuffer[d.VtxOffset+dl->IdxBuffer[d.IdxOffset]].col>>IM_COL32_A_SHIFT&255)/255;}
   need(th,"card: glass of its own",float(panes),user>0?2.f:0.f);need(th,"card: its share of the scene",!user||std::fabs(last-in)<.006f?1.f:0.f,1);
   need(th,"card: the theme's own strength at 10",user!=10||std::fabs(in-.1f*l.cardScene)<.001f?1.f:0.f,1);need(th,"more glass, more scene",user!=20||(in>.1f*l.cardScene&&want>.1f*l.pageScene)?1.f:0.f,1);
   ImVec4 card=Hex(l.p.well);card.x*=1-in;card.y*=1-in;card.z*=1-in;float plain=99;
   need(th,"text on a card, black scene",Contrast(Hex(l.p.text),card),4.5f);need(th,"a picked row is lighter than the glass over black",!user||Luma(Hex(l.rowPick))>Luma(card)?1.f:0.f,1);
   for(ImVec4 c:{Hex(l.p.secondary),Hex(l.info),Hex(l.warn),Hex(l.danger),Hex(l.p.hint)}){need(th,"quiet word on a card, black scene",Contrast(UiLook::InkHere(c),card),4.5f);need(th,"a name on a card, black scene",Contrast(UiLook::InkHere(c,false),card),4.5f);
    need(th,"quiet word on a card, thin strokes",Contrast(ImLerp(card,UiLook::InkHere(c),UiLook::QuietCover),card),4.5f);plain=ImMin(plain,Contrast(c,card));}
   need(th,"the plain inks would fail there",!user||plain<4.5f?1.f:0.f,1);
  }
  ImGui::EndChild();
  int v=dl->VtxBuffer.Size;UiLook::StripPlate(300);auto lines=[&]{int n=0;for(int i=v;i<dl->VtxBuffer.Size;++i)n+=dl->VtxBuffer[i].col==UiLook::Col(l.line);return float(n);};
  need(th,"strip: one plate",lines(),4);v=dl->VtxBuffer.Size;UiLook::inStrip=true;ImGui::Button("Say");UiLook::inStrip=false;
  need(th,"strip: a plain button in it has no line",lines()?0.f:1.f,1);
  ImGui::End();ImGui::Render();
 }
 frostPercent=frostFramePercent=0;ForgetMaterials();ImGui::DestroyContext();
}
// The top of the screen as pieces: nothing overlaps, everything stays inside, at every width and scale.
static void pieces(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DeltaTime=1.f/60;io.IniFilename=nullptr;io.DisplaySize=ImVec2(1920,1061);
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 for(float wide:{900.f,1280.f,1920.f,3840.f})for(float s:{1.f,1.5f,2.f})for(int frame=0;frame<3;++frame){
  io.DisplaySize=ImVec2(wide,1061);ImGui::GetStyle().FontScaleMain=s;ImGui::NewFrame();
  ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(15,7.5f));ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(18,15));
  ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(12,9));ImGui::PushFont(nullptr,20/s);
  const char* words[]={"Communicate","World","Avatar","Build","Develop","Help"};const char* sw[]={"Sound","Music"};
  float menus=0,buttons=0;for(auto* t:words)menus+=UiLook::MenuWidth(t);for(auto* t:sw)buttons+=UiLook::SwitchWidth(t,t==sw[0]);
  const float h=ImGui::GetFrameHeight();
  if(UiLook::BeginMenuPieces(menus,buttons)){
   // The real items, as the renderer draws them: the last word and both switches lie on their plates.
   for(auto* t:words)if(ImGui::BeginMenu(t))ImGui::EndMenu();
   const float wordEnd=ImGui::GetItemRectMax().x-ImGui::GetStyle().ItemSpacing.x;   // the highlight reaches half a gap further
   UiLook::BeginSwitches();float first=0,last=0,low=0;
   for(auto* t:sw){ImGui::Button(t);if(t==sw[0])first=ImGui::GetItemRectMin().x;else ImGui::SameLine();last=ImGui::GetItemRectMax().x;low=ImMax(low,ImGui::GetItemRectMax().y);}
   UiLook::EndSwitches();ImGui::EndMainMenuBar();
   const float over=UiLook::top.menuEnd-wordEnd;
   need(th,"top: the last menu ends on its plate",over,8);need(th,"top: and the plate ends just after it",20,over);
   need(th,"top: the switches fill their plate",std::fabs(first-UiLook::top.rightBegin-4)<1&&std::fabs(wide-UiLook::TopMargin-4-last)<1?1.f:0.f,1);
   need(th,"top: the switches stay on it from top to bottom",UiLook::TopMargin+UiLook::top.rowH,low+2);
  }
  ImGui::PopStyleVar();ImGui::PopFont();ImGui::PopStyleVar(2);
  const auto p=UiLook::StatusPlace(wide,s);const bool one=UiLook::top.oneRow;
  if(frame==2){
   need(th,"top: one row exactly where it fits",one==(UiLook::top.rightBegin-UiLook::top.menuEnd-16>=1000*s)?1.f:0.f,1);
   need(th,"top: 1920 at scale 1 is one row, 1280 is two",wide==1920&&s==1?float(one):wide==1280?float(!one):1.f,1);
   need(th,"top: the status row stays in the client",p.x>=0&&p.x+p.w<=wide?1.f:0.f,1);
   if(one)need(th,"top: status between menu and switches",p.x>=UiLook::top.menuEnd&&p.x+p.w<=UiLook::top.rightBegin?1.f:0.f,1);
   else need(th,"top: status below the menu",p.y,UiLook::TopMargin+h);
   const float reserve=std::ceil(30*s),band=ImGui::GetMainViewport()->WorkPos.y+UiLook::TopShift(reserve)+reserve;
   const float bottom=one?UiLook::TopMargin+UiLook::top.rowH:p.y+30*s;
   need(th,"top: panels begin below the pieces",band,bottom+1);need(th,"top: and not far below",bottom+16,band);
   need(th,"top: the published height is above zero",ImGui::GetMainViewport()->WorkPos.y+UiLook::TopShift(reserve),1);
   // place, money, time, two counts | stepper, two switches, alerts, menu
   UiKit::StatusMeasure m[]={{120*s,60*s,90},{80*s,0,8},{70*s,0,7},{60*s,0,40,0,false,true},{60*s,0,4,0,false,true},
    {150*s,0,50,1,false,true},{60*s,0,20},{60*s,0,20},{50*s,0,80},{26*s,0,100,0,true}};
   auto lay=UiKit::layoutStatus(p.w-28*s,s,m,10);const auto q=UiKit::splitStatus(lay,m,5,p.w,s,wide*.5f-p.x);
   need(th,"top: two pieces apart",q.lo[1]-q.hi[0],q.hi[0]>q.lo[0]?7*s:-1e9f);
   need(th,"top: pieces inside the row",q.lo[0]>=0&&q.hi[1]<=p.w+.01f?1.f:0.f,1);
   float end=-1;bool ok=true;for(unsigned i=0;i<10;++i)if(lay.items[i].visible){const auto& t=lay.items[i];const int k=i>=5;
    ok&=t.x>=end-.01f&&t.x>=q.lo[k]+5*s&&t.x+t.width<=q.hi[k]-5*s;end=t.x+t.width;}
   need(th,"top: every item in its piece, none on another",ok?1.f:0.f,1);
  }
  ImGui::Render();
 }
 ImGui::GetStyle().FontScaleMain=1;UiLook::top=UiLook::TopState();ForgetMaterials();ImGui::DestroyContext();
}
// What a row and a title are painted as, and that nothing a user wrote is lost on the way.
static void words(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);
 const struct{const char* label;int level;char arrow;bool link;const char* tag;const char* name;const char* tail;} rows[]={
  {"> [CLO] Clothing (6)##f1",0,'>',false,"[CLO]","Clothing"," (6)"},{"  v [LM] Landmarks ...##f1",1,'v',false,"[LM]","Landmarks"," ..."},
  {"> [BP] Body Parts##f1",0,'>',false,"[BP]","Body Parts",""},{"> Shoes##f1",0,'>',false,"[DIR]","Shoes",""},
  {"> [OBJ] Chairs (3)##f1",0,'>',false,"[DIR]","[OBJ] Chairs"," (3)"},{"> [OBJ] Objects old##f1",0,'>',false,"[DIR]","[OBJ] Objects old",""},
  {"> [FIT] Summer (4)##f1",0,'>',false,"[DIR]","[FIT] Summer"," (4)"},
  {"    [OBJ] Brass Lantern (worn)##i1",2,0,false,"[OBJ]","Brass Lantern"," (worn)"},{"[NC] [OBJ] rules##ri1",0,0,false,"[NC]","[OBJ] rules",""},
  {"  ->[CLO] Hat##i1",1,0,true,"[CLO]","Hat",""},{"  ->[DIR][CLO]  Clothing##i1",1,0,true,"[DIR]","Clothing",""},{"  ->[DIR] [CLO] mine##i1",1,0,true,"[DIR]","[CLO] mine",""},
  {"  [---] odd##i1",1,0,false,"","[---] odd",""},{"  ->[?] gone##i1",1,0,false,"","->[?] gone",""},{"  [LNK] far##i1",1,0,false,"","[LNK] far",""}};
 for(const auto& w:rows){
  UiLook::RowParts p;const bool ok=UiLook::RowRead(w.label,p);if(!ok){need(th,w.label,0,1);continue;}
  const std::string name(p.name,p.tail?p.tail:p.nameEnd),tail(p.tail?std::string(p.tail,p.nameEnd):"");
  need(th,w.label,p.level==w.level&&p.arrow==w.arrow&&p.link==w.link&&name==w.name&&tail==w.tail&&(p.icon<0?!*w.tag:!std::strcmp(UiLook::rowIcons[p.icon].tag,w.tag))?1.f:0.f,1);
 }
 UiLook::RowParts p;need(th,"a row without a tag is drawn as it was",UiLook::RowRead("  plain",p)?0.f:1.f,1);
 for(const auto& i:UiLook::rowIcons){bool ok=true;for(const char* s=i.lines;*s;){if(*s==' '||*s=='z'){++s;continue;}auto h=[](char c){return (c>='0'&&c<='9')||(c>='a'&&c<='f');};ok=ok&&h(s[0])&&h(s[1]);if(!ok)break;s+=2;}need(th,i.tag,ok?1.f:0.f,1);}
 auto title=[](const char* t){const char* e=UiLook::TitleEnd(t);return std::string(t,e?e:ImGui::FindRenderedTextEnd(t));};
 if(lookOn)need(th,"title without its key",title("Chat  [Ctrl+H]##chat_panel")=="Chat"&&title("Area Search  [Ctrl+B]##hs")=="Area Search"?1.f:0.f,1);
 need(th,"any other title is whole",title("People Search##x")=="People Search"&&title("My  [Ctrl+H] notes")=="My  [Ctrl+H] notes"?1.f:0.f,1);
 // Two rows and a named window on the triangles: same height as before, an icon in the quiet ink, one id each.
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowSize(ImVec2(400,300));ImGui::Begin("rows");auto* dl=ImGui::GetWindowDrawList();
  const int v=dl->VtxBuffer.Size;UiLook::RowButton("    [OBJ] Lamp##i1",false);const ImGuiID a=ImGui::GetItemID();const float h=ImGui::GetItemRectSize().y;
  int quiet=0,ink=0;for(int i=v;i<dl->VtxBuffer.Size;++i){quiet+=dl->VtxBuffer[i].col==UiLook::Col(P().secondary);ink+=dl->VtxBuffer[i].col==UiLook::Col(P().text);}
  UiLook::RowButton("    [OBJ] Lamp##i2",true);
  if(frame==2){need(th,"row: its icon",float(quiet),12);need(th,"row: only the name in letters",ink==16?1.f:0.f,1);
   need(th,"row: id",a==ImGui::GetCurrentWindow()->GetID("    [OBJ] Lamp##i1")&&a!=ImGui::GetItemID()?1.f:0.f,1);need(th,"row: height",h==UiLook::RowHeight()?1.f:0.f,1);}
  // Greyed: the same triangles as live, so its words are there once.
  auto triangles=[&](bool grey){const int from=dl->IdxBuffer.Size;ImGui::BeginDisabled(grey);UiLook::RowButton(grey?"    [OBJ] Lamp##i3":"    [OBJ] Lamp##i4",false);ImGui::EndDisabled();return dl->IdxBuffer.Size-from;};
  const int live=triangles(false),grey=triangles(true);if(frame==2)need(th,"row: greyed, its words once",live>0&&live==grey?1.f:0.f,1);
  ImGui::End();ImGui::Render();
 }
 ForgetMaterials();ImGui::DestroyContext();
}
// A long list: a row out of sight keeps its place and its id and draws nothing, a click lands on the row under the mouse,
// and a row that is held while the list moves on lets go with the button.
static void longList(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 constexpr int rows=400;const float h0=100;int hits=0,hit=-1,wanted=-1,other=0;ImGuiID held=0;
 for(int frame=0;frame<16;++frame){
  // 2: to the middle. 5 / 7: press and let go on a row. 9: press, 11: the list moves away under it, 13: let go.
  if(frame==5||frame==9)io.AddMouseButtonEvent(0,true);
  if(frame==7||frame==13)io.AddMouseButtonEvent(0,false);
  io.AddMousePosEvent(120,h0+150);ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(50,h0));ImGui::SetNextWindowSize(ImVec2(400,300));
  ImGui::Begin("long");ImGui::BeginChild("##list");ImGuiWindow* w=ImGui::GetCurrentWindow();
  if(frame==2)ImGui::SetScrollY(rows*.5f*UiLook::RowHeight());if(frame==11)ImGui::SetScrollY(0);
  const float top=ImGui::GetCursorPosY();
  for(int i=0;i<rows;++i){
   const std::string label="    [OBJ] Lamp##i"+std::to_string(i);const int v=w->DrawList->VtxBuffer.Size;const float y=ImGui::GetCursorScreenPos().y;
   const bool away=y>w->ClipRect.Max.y||y+UiLook::RowHeight()<w->ClipRect.Min.y;
   if(UiLook::RowButton(label.c_str(),i==1||i==rows-2)){++hits;hit=i;}
   if(frame==4){
    if(!away&&ImGui::IsItemHovered())wanted=i;
    if(away&&(w->DrawList->VtxBuffer.Size!=v||ImGui::GetItemID()!=w->GetID(label.c_str())||ImGui::GetItemRectMin().y!=y||ImGui::GetItemRectSize().y!=UiLook::RowHeight()))++other;
   }
  }
  if(frame==4){need(th,"long list: rows out of sight draw nothing",other?0.f:1.f,1);
   need(th,"long list: every row has its place",ImAbs(ImGui::GetCursorPosY()-top-rows*UiLook::RowHeight())<1?1.f:0.f,1);}
  if(frame==8)need(th,"long list: the click lands on its row",hits==1&&hit==wanted&&wanted>rows/4?1.f:0.f,1);
  if(frame==10)held=ImGui::GetActiveID();
  if(frame==15)need(th,"long list: a row held out of sight lets go",held&&hits==1&&!ImGui::GetActiveID()?1.f:0.f,1);
  ImGui::EndChild();ImGui::End();ImGui::Render();
 }
 ForgetMaterials();ImGui::DestroyContext();
}
// The menu as one bar: Sound and Music lie inside it with room above and below, clear of the menu words, and are as wide
// as was announced.
static void bar(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DeltaTime=1.f/60;io.IniFilename=nullptr;io.DisplaySize=ImVec2(1920,1061);
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 for(float wide:{900.f,1280.f,1920.f})for(float s:{1.f,1.5f,2.f})for(int frame=0;frame<3;++frame){
  io.DisplaySize=ImVec2(wide,1061);ImGui::GetStyle().FontScaleMain=s;ImGui::NewFrame();
  ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(15,7.5f));ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(18,15));
  ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(12,9));ImGui::PushFont(nullptr,20/s);
  const char* sw[]={"Sound","Music"};float buttons=0;for(auto* t:sw)buttons+=UiLook::BarSwitchWidth(t,t==sw[0]);
  if(ImGui::BeginMainMenuBar()){
   float wordEnd=0;for(auto* t:{"Communicate","World","Avatar","Build","Develop","Help"}){if(ImGui::BeginMenu(t))ImGui::EndMenu();wordEnd=ImGui::GetItemRectMax().x;}
   ImGuiWindow* w=ImGui::GetCurrentWindow();const float full=ImGui::GetFrameHeight();
   UiLook::BeginBarSwitches(buttons);float first=0,last=0,top=1e9f,low=0;
   for(auto* t:sw){if(t!=sw[0])ImGui::SameLine();ImGui::Button(t);if(t==sw[0])first=ImGui::GetItemRectMin().x;last=ImGui::GetItemRectMax().x;
    top=ImMin(top,ImGui::GetItemRectMin().y);low=ImMax(low,ImGui::GetItemRectMax().y);need(th,"bar: its word fits",ImGui::GetItemRectSize().x,ImGui::CalcTextSize(t).x+2*UiLook::BarPad-1);}
   UiLook::EndSwitches();
   if(UiLook::HasStrips()){float a=1e9f,b=0;for(const auto& v:w->DrawList->VtxBuffer)if(v.col==UiLook::Col(P().raised)){a=ImMin(a,v.pos.y);b=ImMax(b,v.pos.y);}
    if(frame==2){need(th,"bar: their plate has room above",a-w->Pos.y,1);need(th,"bar: and below",w->Pos.y+w->Size.y-b,1);}}
   if(frame==2){
    need(th,"bar: the switches are lower than a full button",full-(low-top),7);need(th,"bar: room above",top-w->Pos.y,3.5f);need(th,"bar: room below",w->Pos.y+w->Size.y-low,3);
    need(th,"bar: clear of the menu words",first,wordEnd);need(th,"bar: inside the window",wide,last+4);need(th,"bar: as wide as announced",1.5f,std::fabs(last-first-buttons));
   }
   ImGui::EndMainMenuBar();
  }
  ImGui::PopStyleVar();ImGui::PopFont();ImGui::PopStyleVar(2);ImGui::Render();
 }
 need(th,"bar: nothing left of the strip",UiLook::inStrip?0.f:1.f,1);
 ImGui::GetStyle().FontScaleMain=1;ForgetMaterials();ImGui::DestroyContext();
}
// CottageGirl's two bars: the status bar has its own fill, one line below it and no shadow; a window has the red line.
static void bars(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);const Look& l=L();
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(0,40));ImGui::SetNextWindowSize(ImVec2(1600,40));
  ImGui::Begin("##statsbar",nullptr,ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoSavedSettings);ImGuiWindow* s=ImGui::GetCurrentWindow();ImGui::End();
  ImGui::SetNextWindowPos(ImVec2(100,200));ImGui::SetNextWindowSize(ImVec2(400,300));ImGui::Begin("Window");ImGuiWindow* w=ImGui::GetCurrentWindow();ImGui::End();ImGui::Render();
  if(frame<2)continue;
  auto count=[](ImGuiWindow* of,unsigned h,float y0,float y1){int n=0;for(const auto& v:of->DrawList->VtxBuffer)n+=(v.col|IM_COL32_A_MASK)==UiLook::Col(h)&&v.pos.y>=y0&&v.pos.y<=y1;return float(n);};
  need(th,"status bar: its own fill",count(s,l.bar,0,900),4);need(th,"status bar: not the page",count(s,l.p.body,0,900)?0.f:1.f,1);
  need(th,"status bar: a line below",count(s,l.winLine,77,81),4);need(th,"status bar: and only there",count(s,l.winLine,0,76)?0.f:1.f,1);
  need(th,"status bar: no shadow",count(s,l.shadow,0,900)?0.f:1.f,1);need(th,"window: the red line around it",count(w,l.winLine,480,501),4);
 }
 ForgetMaterials();ImGui::DestroyContext();
}
// The small letters of the status row: a stroke of theirs fills about 80 percent of a pixel (measured on pictures of 12-22).
static void stripWords(int th){
 Apply(th);const Look& l=L();
 for(float user:{0.f,10.f,20.f}){
  frostFramePercent=user;const ImVec4 back=UiLook::StripGround(l.pieces),on=Hex(l.p.selected);
  auto seen=[&](ImVec4 ink,ImVec4 of){return Contrast(ImLerp(of,ink,UiLook::StripCover),of);};
  need(th,"grey word in the status row",seen(UiLook::StripInk(Hex(l.p.secondary),back),back),4.5f);need(th,"word on a raised button there",seen(UiLook::StripInk(Ink(on),on),on),4.5f);
  if(user==10)need(th,"both would be too weak without it",seen(Hex(l.p.secondary),back)<4.5f||seen(Ink(on),on)<4.5f?1.f:0.f,1);
  need(th,"quiet ink keeps its alpha",UiLook::StripInk(ImVec4(.4f,.3f,.2f,.5f),back).w==.5f?1.f:0.f,1);
 }
 frostFramePercent=0;
}
// GothGirl keeps her look; her picked tab stands out from the flat ones beside it, in her own colours.
static void tabs(int th){
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(1600,900);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();Apply(th);UiLook::Metrics(ImGui::GetStyle(),1.5f);
 need(th,"parts only: the old look",UiLook::PartsOnly()&&!lookOn&&!UiLook::HasStrips()&&UiLook::HasTabs()&&UiLook::HasRows()?1.f:0.f,1);
 const ImVec4 body=ImGui::GetStyle().Colors[ImGuiCol_WindowBg],on=UiLook::QuietTint(ImGuiCol_Button);
 need(th,"picked tab against the page",Contrast(on,body),1.5f);need(th,"its gold line on it",Contrast(Hex(P().hint),on),3);need(th,"its word",Contrast(Ink(on),on),4.5f);
 for(int frame=0;frame<3;++frame){
  ImGui::NewFrame();ImGui::SetNextWindowSize(ImVec2(400,300));ImGui::Begin("tabs");auto* dl=ImGui::GetWindowDrawList();
  const ImU32 plate=ImGui::GetColorU32(ImGuiCol_Button);auto plates=[&](int from){int n=0;for(int i=from;i<dl->VtxBuffer.Size;++i)n+=dl->VtxBuffer[i].col==plate;return float(n);};
  int v=dl->VtxBuffer.Size;UiLook::inStrip=true;ImGui::Button("Say");UiLook::inStrip=false;if(frame==2)need(th,"the other tabs have no plate",plates(v)?0.f:1.f,1);
  v=dl->VtxBuffer.Size;ImGui::Button("Clear");if(frame==2)need(th,"a button elsewhere keeps its plate",plates(v),4);
  v=dl->VtxBuffer.Size;UiLook::RowButton("> [CLO] Clothing (6)##f1",false);if(frame==2)need(th,"a row is no button",plates(v)?0.f:1.f,1);
  ImGui::End();ImGui::Render();
 }
 ForgetMaterials();ImGui::DestroyContext();
}
int main(int argc,char** argv){
 const bool old=argc>1&&!std::strcmp(argv[1],"--old");
 lookWanted=!old;ImGui::CreateContext();PrepareCottagePanelField();
 for(int th=0;th<3;++th){
  if(!lookHas[th])continue;
  auto& s=ImGui::GetStyle();s=ImGuiStyle();s.FrameBorderSize=0;Apply(th);UiLook::Metrics(s,1.5f);
  const Palette& p=P();const Look& l=L();const ImVec4 page=Hex(p.body),picked=Hex(p.selected);
  // A picked fill with words of every colour on it: a picked row. Where the raised button is a strong colour of its own,
  // nothing but its label stands on that.
  const ImVec4 wordy=lookOn&&l.bar?Hex(l.rowPick):picked;
  auto grey=[](float v){return ImVec4(v,v,v,1);};
  const struct{const char* name;ImVec4 src;} words[]={{"help grey 0.4",grey(.4f)},{"help grey 0.5",grey(.5f)},{"help grey 0.6",grey(.6f)},{"text 0.9",grey(.9f)},
   {"link",ImVec4(.4f,.7f,1,1)},{"warning",ImVec4(.95f,.78f,.42f,1)},{"error",ImVec4(1,.3f,.3f,1)},{"good",ImVec4(.3f,1,.3f,1)}};
  for(const auto& w:words){
   const ImVec4 ink=WindowTextColor(w.src);frostFramePercent=10;
   const ImVec4 pageInk=lookOn&&l.pageTop?UiLook::PageInk(ink):ink;frostFramePercent=0;   // what the renderer puts on the page itself
   need(th,w.name,worst(pageInk,page),4.5f);need(th,w.name,worst(ink,s.Colors[ImGuiCol_ChildBg]),4.5f);
   need(th,w.name,Contrast(ink,wordy),4.5f);need(th,w.name,Contrast(ink,Hex(p.raised)),4.5f);
   if(lookOn)need(th,w.name,textured(pageInk,page,l.bodyTex,l.plaid,1),4.5f);
  }
  need(th,"help told apart from text",Contrast(WindowTextColor(grey(.5f)),Hex(p.text)),1.35f);
  need(th,"link told apart from text",Contrast(WindowTextColor(words[4].src),Hex(p.text)),1.2f);
  need(th,"typed text",Contrast(Hex(p.text),Hex(p.input)),4.5f);need(th,"placeholder",Contrast(s.Colors[ImGuiCol_TextDisabled],Hex(p.input)),4.5f);
  need(th,"box edge",s.FrameBorderSize>=1?worst(UiLook::BoxEdge(),page):Contrast(Hex(p.input),page),3);
  need(th,"scrollbar on the page",Contrast(s.Colors[ImGuiCol_ScrollbarGrab],page),3);need(th,"scrollbar on a card",Contrast(s.Colors[ImGuiCol_ScrollbarGrab],Hex(p.well)),3);
  if(lookOn){
   const ImVec4 gold(.9f,.7f,.3f,1),name=WindowTextColor(gold);
   need(th,"name in the chat",Contrast(name,Hex(p.well)),4.5f);need(th,"name on a menu or a tip",Contrast(name,Hex(p.raised)),4.5f);
   need(th,"a name is not a warning",NameInk(gold)&&!NameInk(words[5].src)&&ImGui::GetColorU32(name)!=ImGui::GetColorU32(Hex(l.warn))?1.f:0.f,1);
   need(th,"a name is not a link",ImGui::GetColorU32(name)!=ImGui::GetColorU32(Hex(l.info))?1.f:0.f,1);
  }need(th,"slider knob",Contrast(s.Colors[ImGuiCol_SliderGrab],Hex(p.input)),3);
  need(th,"tick",Contrast(s.Colors[ImGuiCol_CheckMark],Hex(p.input)),3);
  need(th,"picked tab against the others",lookOn&&L().onTop?Contrast(Hex(L().onRim),s.Colors[ImGuiCol_Tab]):Contrast(s.Colors[ImGuiCol_TabSelected],s.Colors[ImGuiCol_Tab]),lookOn&&L().onTop?3.f:1.4f);
  if(lookOn&&L().onTop){
   need(th,"rim of a raised button on the page",Contrast(Hex(l.onRim),page),3);need(th,"rim of a raised button on a card",Contrast(Hex(l.onRim),Hex(p.well)),3);
   for(unsigned f:{l.onTop,p.selected,l.onBot,0xFFFFFFu})need(th,"label on a raised button",Contrast(Ink(Hex(p.selected)),Hex(f)),4.5f);
   need(th,"danger words are the danger ink",Contrast(Ink(Hex(l.dangerPlate)),Hex(l.danger))<1.01f?1.f:0.f,1);
   for(const auto& w:words)need(th,"word on a picked row",Contrast(WindowTextColor(w.src),s.Colors[ImGuiCol_Header]),4.5f);
  }
  // Switches say on / off and picked / not picked with a colour or a grey: the two may never look the same.
  const struct{const char* name;ImVec4 on,off;} pairs[]={
   {"friend may see me online",ImVec4(.2f,.8f,.2f,1),grey(.4f)},{"friend may see me on the map",ImVec4(.2f,.6f,.9f,1),grey(.4f)},
   {"friend may edit my things",ImVec4(.9f,.6f,.2f,1),grey(.4f)},{"inventory tab",ImVec4(.2f,.7f,.2f,1),grey(.4f)},
   {"group title",ImVec4(.4f,1,.4f,1),grey(.7f)},{"sky",ImVec4(.2f,.2f,.4f,1),grey(.4f)},
   {"SND in CaliGirl",ImVec4(.95f,.62f,.78f,1),ImVec4(.90f,.84f,.87f,1)},{"SND in CottageGirl",ImVec4(.66f,.57f,.44f,1),ImVec4(.80f,.74f,.62f,1)},
   {"SND in GothGirl",ImVec4(.2f,.5f,.2f,1),ImVec4(.086f,.086f,.094f,1)}};
  for(const auto& w:pairs){
   const ImVec4 on=ChoicePlate(w.on),off=ChoicePlate(w.off);
   need(th,w.name,ImGui::GetColorU32(on)!=ImGui::GetColorU32(off)?1.f:0.f,1);
   need(th,"the bar of a picked button",Contrast(UiLook::PickedBarInk(),on),3);
   need(th,"a grey button is an ordinary one",ImGui::GetColorU32(off)==ImGui::GetColorU32(Hex(p.button))?1.f:0.f,1);
  }
  need(th,"CottageGirl's theme button is picked, not danger",ImGui::GetColorU32(ChoicePlate(ImVec4(.74f,.50f,.27f,1)))==ImGui::GetColorU32(picked)?1.f:0.f,1);
  // Under the mouse: every row, link, tab and menu name still reads, and the fill is neither the box nor the picked row.
  if(lookOn){
   const ImVec4 row=s.Colors[ImGuiCol_HeaderHovered];
   for(const auto& w:words)need(th,"word on the row under the mouse",Contrast(WindowTextColor(w.src),row),4.5f);
   need(th,"row under the mouse against the menu box",Contrast(row,Hex(p.raised)),1.12f);
   need(th,"menu name under the mouse",Contrast(Hex(l.menuInk),MenuHover()),4.5f);
   need(th,"menu name's fill against the bar",Contrast(MenuHover(),Hex(p.chrome)),1.12f);
   need(th,"open panel's button",Contrast(Ink(picked),picked),4.5f);need(th,"on switch in the status strip",Contrast(Ink(Hex(p.button)),Hex(p.button)),4.5f);
   need(th,"the release line on the login window",Contrast(Hex(l.menuInk),ImLerp(Hex(p.chrome),Hex(p.accent),.12f)),4.5f);
   need(th,"text box keeps the theme's edge",ImGui::GetColorU32(EntryEdgeColor(page,false,false))==ImGui::GetColorU32(Hex(p.border))?1.f:0.f,1);
  }
  // Settings that are on, and Accept on an offered thing: picked, never danger.
  for(ImVec4 on:{ImVec4(1,.65f,.2f,1),ImVec4(.5f,.35f,.2f,1),ImVec4(.6f,.4f,.1f,1)})
   need(th,"Accept, Sunset, chat scroll lock are picked, not danger",ImGui::GetColorU32(ChoicePlate(on))==ImGui::GetColorU32(picked)?1.f:0.f,1);
  need(th,"danger is neither",ImGui::GetColorU32(ChoicePlate(ImVec4(.8f,.2f,.2f,1)))==ImGui::GetColorU32(Hex(l.dangerPlate))?1.f:0.f,1);
  need(th,"picked tab label",Contrast(Ink(picked),picked),4.5f);
  for(unsigned f:{p.button,p.hover,l.dangerPlate,p.selected,p.raised})need(th,"label on a fill",Contrast(Ink(Hex(f)),Hex(f)),4.5f);
  if(lookOn){
   // One ink per button, chosen on its flat colour, read on the whole shaded plate.
   for(unsigned f:{l.btnTop,l.btnBot})need(th,"label on the shaded button",Contrast(Ink(Hex(p.button)),Hex(f)),4.5f);
   need(th,"label on the shaded button, mouse over",Contrast(Ink(Hex(p.button)),Hex(p.hover)),4.5f);
   for(unsigned f:{l.titleTop,l.titleBot}){
    need(th,"window title",Contrast(Hex(l.titleInk),Hex(f)),4.5f);
    need(th,"window title on its texture, behind the words",textured(Hex(l.titleInk),Hex(f),l.titleTex,l.plaid,1-UiLook::TitleVeil),4.5f);
   }
   need(th,"menu words",worst(Hex(l.menuInk),Hex(p.chrome)),4.5f);
   if(!l.pieces)need(th,"menu words on the grain of their bar",textured(Hex(l.menuInk),Hex(p.chrome),l.titleTex,l.plaid,1),4.5f);
   if(l.bar){need(th,"news on the bottom bar",Contrast(ImLerp(Hex(l.rowPick),Hex(p.selected),.5f),Hex(l.bar)),1.3f);need(th,"its line",Contrast(Hex(p.hint),ImLerp(Hex(l.rowPick),Hex(p.selected),.5f)),2.5f);
    need(th,"words on a progress bar",Contrast(Hex(p.text),s.Colors[ImGuiCol_PlotHistogram]),4.5f);
    for(unsigned ink:{p.text,p.secondary})need(th,"words on the status bar",worst(Hex(ink),Hex(l.bar)),4.5f);
    need(th,"the line under the status bar",Contrast(Hex(l.winLine),Hex(l.bar)),3);}
  }
 }
 // Who gets the look: every viewer, not OpenSuite, not the opt-out.
 need(0,"viewer has the look",LookWanted(nullptr,"opengirl.exe")&&LookWanted("1","\"C:/OpenGirl/opengirl.exe\" --replay-mode x")?1.f:0.f,1);
 need(0,"OpenSuite and =0 have the look before",!LookWanted(nullptr,"opengirl.exe --suite C:/suite")&&!LookWanted("0","opengirl.exe")?1.f:0.f,1);
 // A theme without a new look is drawn exactly as with OPENGIRL_THEME_LOOK=0, also when the theme before it has one.
 for(int th=0;th<3;++th)if(!lookHas[th]||old)for(float scale:{1.f,1.5f,3.f}){
  auto& s=ImGui::GetStyle();
  auto base=[&]{s=ImGuiStyle();s.WindowRounding=s.PopupRounding=7;s.ChildRounding=s.FrameRounding=s.GrabRounding=s.TabRounding=6;s.FrameBorderSize=0;s.ScrollbarSize=12;s.ScaleAllSizes(scale);};
  // Apply leaves some roles of the old CottageGirl at the theme before: the same way round in both.
  base();lookWanted=false;Apply(0);UiLook::Metrics(s,scale);Apply(2);Apply(th);UiLook::Metrics(s,scale);const ImGuiStyle before=s;const Palette pal=P();
  base();lookWanted=!old;Apply(0);UiLook::Metrics(s,scale);Apply(2);Apply(th);UiLook::Metrics(s,scale);
  need(th,"no new look: the palette is the old one",std::memcmp(&pal,&P(),sizeof pal)?0.f:1.f,1);
  need(th,"no new look: the colours are the old ones",std::memcmp(before.Colors,s.Colors,sizeof s.Colors)?0.f:1.f,1);
  need(th,"no new look: the corners are the old ones",before.WindowRounding==s.WindowRounding&&before.PopupRounding==s.PopupRounding&&before.ChildRounding==s.ChildRounding&&
   before.FrameRounding==s.FrameRounding&&before.GrabRounding==s.GrabRounding&&before.TabRounding==s.TabRounding&&before.FrameBorderSize==s.FrameBorderSize&&before.ScrollbarSize==s.ScrollbarSize?1.f:0.f,1);
  need(th,"no new look: no mark, no edge, no lift in the title",MarkWidthIsZero()?1.f:0.f,1);
 }
 // Straight from a theme with a new look to one without, with no other in between.
 for(int th=1;th<3;++th)if(!lookHas[th]){
  auto& s=ImGui::GetStyle();s=ImGuiStyle();lookWanted=false;Apply(2);Apply(th);const ImGuiStyle before=s;
  s=ImGuiStyle();lookWanted=!old;Apply(2);Apply(0);Apply(th);
  need(th,"no new look: nothing left of the theme before",std::memcmp(before.Colors,s.Colors,sizeof s.Colors)?0.f:1.f,1);
 }
 for(ImVec4 quiet:{ImVec4(.1f,.3f,.5f,1),ImVec4(.7f,.5f,.2f,1),ImVec4(.5f,.5f,.2f,1)})if(!old){
  Apply(0);need(0,"a link, Freeze and Unfreeze are not raised",UiLook::IsRaised(ImGui::ColorConvertFloat4ToU32(ChoicePlate(quiet)))?0.f:1.f,1);
 }
 Apply(2);if(old)need(2,"the look before has no parts either",!partsOn&&!UiLook::HasRows()&&!UiLook::HasTabs()?1.f:0.f,1);
 Apply(0);
 // Changing theme and scale back and forth ends where it began: corners never add up.
 if(lookOn){
  auto& s=ImGui::GetStyle();Apply(0);UiLook::Metrics(s,1.5f);const float w=s.WindowRounding,f=s.FrameRounding;
  Apply(2);UiLook::Metrics(s,3);Apply(0);UiLook::Metrics(s,1.5f);
  need(0,"corners after a theme and scale round trip",w==s.WindowRounding&&f==s.FrameRounding?1.f:0.f,1);
 }
 ForgetMaterials();ImGui::DestroyContext();
 if(!old)for(int th=0;th<3;++th)if(lookHas[th])for(float scale:{1.f,1.5f,2.f})for(bool minimized:{false,true})titleBar(th,scale,minimized);
 if(!old)for(int th=0;th<3;++th)if(lookHas[th]&&looks[th].cardLine)ground(th);
 for(int th=0;th<3;++th){oldLookParts(th,old);if(!old)wholeLines(th);}
 if(!old)for(int th=0;th<3;++th)if(lookHas[th]&&looks[th].onTop)buttons(th);
 if(!old)for(int th=0;th<3;++th)if(lookHas[th]&&looks[th].shadowA>0&&looks[th].strip)parts(th);
 if(!old)for(int th=0;th<3;++th)if(lookHas[th]&&looks[th].pieces)pieces(th);
 if(!old)for(int th=0;th<3;++th)words(th);   // the rows are the same in all three
 if(!old)for(int th=0;th<3;++th)longList(th);
 if(!old)for(int th=0;th<3;++th)if(!lookHas[th]||!looks[th].pieces)bar(th);
 if(!old)for(int th=0;th<3;++th)if(lookHas[th]&&looks[th].bar)bars(th);
 if(!old){ImGui::CreateContext();for(int th=0;th<3;++th)if(lookHas[th]&&(looks[th].bar||looks[th].pieces))stripWords(th);ForgetMaterials();ImGui::DestroyContext();}
 if(!old)for(int th=0;th<3;++th)if(!lookHas[th])tabs(th);
 std::printf("%s ui-theme-look: %d of %d checks failed\n",bad?"FAIL":"PASS",bad,checks);return bad?1:0;
}
