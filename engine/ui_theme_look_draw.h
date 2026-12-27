#pragma once
// Draws the parts of a theme look that are more than a flat colour. PIN_RENDER only.
// Included by ui_pick_theme.h after the grain fields; see ui_theme_look.h for the values.
namespace UiLook {
using namespace UiPick;
inline ImU32 Col(unsigned h,float a=1){return IM_COL32(h>>16&255,h>>8&255,h&255,int(ImClamp(a,0.f,1.f)*255+.5f));}
// The style's corners and the one-pixel edge on boxes. scale = 1 before ScaleAllSizes, else the scale in force.
// A theme without a new look gets the corners OverlaySystem::init gives everyone back, not those of the theme before it.
inline void Metrics(ImGuiStyle& s,float scale){
 if(!lookWanted)return;
 if(!lookOn){
  s.WindowRounding=s.PopupRounding=ImTrunc(7*scale);s.ChildRounding=s.FrameRounding=s.GrabRounding=s.TabRounding=ImTrunc(6*scale);
  s.FrameBorderSize=0;s.ScrollbarSize=ImTrunc(12*scale);return;
 }
 const float w=ImTrunc(L().windowRound*scale),f=ImTrunc(L().frameRound*scale);
 s.WindowRounding=s.PopupRounding=w;s.ChildRounding=s.FrameRounding=s.GrabRounding=s.TabRounding=f;
 s.FrameBorderSize=ImMax(1.f,ImTrunc(scale));s.ScrollbarSize=ImTrunc(L().scrollW*scale);
}
inline void ClosePath(ImDrawList* dl){
 ImVector<ImVec2>& p=dl->_Path;
 if(p.Size>2&&std::fabs(p[p.Size-1].x-p[0].x)<.01f&&std::fabs(p[p.Size-1].y-p[0].y)<.01f)p.pop_back();
}
/* The theme marks: the same outlines as ui_suite_kit.h. */
inline void Heart(ImDrawList* dl,ImVec2 c,float size,ImU32 col){
 const float k=size/16.f;auto P=[&](float x,float y){return ImVec2(c.x+(x-29.f)*k,c.y+(y-28.3f)*k);};
 dl->PathLineTo(P(29,35));
 dl->PathBezierCubicCurveTo(P(27,33),P(21.5f,29.8f),P(21.5f,25.8f));
 dl->PathBezierCubicCurveTo(P(21.5f,23.2f),P(23.5f,21.5f),P(25.8f,21.5f));
 dl->PathBezierCubicCurveTo(P(27.3f,21.5f),P(28.5f,22.4f),P(29,23.5f));
 dl->PathBezierCubicCurveTo(P(29.5f,22.4f),P(30.7f,21.5f),P(32.2f,21.5f));
 dl->PathBezierCubicCurveTo(P(34.5f,21.5f),P(36.5f,23.2f),P(36.5f,25.8f));
 dl->PathBezierCubicCurveTo(P(36.5f,29.8f),P(31,33),P(29,35));
 ClosePath(dl);dl->PathFillConcave(col);
}
inline void Bat(ImDrawList* dl,ImVec2 c,float size,ImU32 col){
 const float k=size/20.8f;auto P=[&](float x,float y){return ImVec2(c.x-x*k,c.y+(y-.1f)*k);};
 dl->PathLineTo(P(0,-2));dl->PathLineTo(P(-1.6f,-4.6f));dl->PathLineTo(P(-2.4f,-1.9f));
 dl->PathBezierCubicCurveTo(P(-4.4f,-3.6f),P(-7.4f,-4.6f),P(-10,-3));
 dl->PathBezierQuadraticCurveTo(P(-7.7f,-1.6f),P(-7.3f,.9f));
 dl->PathBezierQuadraticCurveTo(P(-6,-.6f),P(-4.7f,.7f));
 dl->PathBezierQuadraticCurveTo(P(-3,.3f),P(-2.1f,2));
 dl->PathLineTo(P(-1,3.6f));dl->PathLineTo(P(0,4.8f));dl->PathLineTo(P(1,3.6f));dl->PathLineTo(P(2.1f,2));
 dl->PathBezierQuadraticCurveTo(P(3,.3f),P(4.7f,.7f));
 dl->PathBezierQuadraticCurveTo(P(6,-.6f),P(7.3f,.9f));
 dl->PathBezierQuadraticCurveTo(P(7.7f,-1.6f),P(10,-3));
 dl->PathBezierCubicCurveTo(P(7.4f,-4.6f),P(4.4f,-3.6f),P(2.4f,-1.9f));
 dl->PathLineTo(P(1.6f,-4.6f));
 ClosePath(dl);dl->PathFillConcave(col);
}
inline void Flower(ImDrawList* dl,ImVec2 c,float size){
 const float k=size/14.4f,stroke=ImMax(1.f,.45f*k);
 for(int i=0;i<8;++i){
  const float a=float(i)*IM_PI/4;const ImVec2 pc(c.x+3.6f*k*std::sin(a),c.y-3.6f*k*std::cos(a));
  dl->AddEllipseFilled(pc,ImVec2(1.75f*k,3.3f*k),Col(0xFFFFFF),a);
  dl->AddEllipse(pc,ImVec2(1.75f*k,3.3f*k),Col(0x3B2416,.5f),a,0,stroke);
 }
 dl->AddCircleFilled(c,2.3f*k,Col(0xF2B53C));dl->AddCircle(c,2.3f*k,Col(0x8A5A12),0,stroke);
}
inline void Gradient(ImDrawList* dl,ImVec2 lo,ImVec2 hi,unsigned top,unsigned bot,float round,ImDrawFlags flags,float alpha=1){
 const int v0=dl->VtxBuffer.Size;
 dl->AddRectFilled(lo,hi,IM_COL32(255,255,255,int(alpha*255+.5f)),round,flags);
 ImGui::ShadeVertsLinearColorGradientKeepAlpha(dl,v0,dl->VtxBuffer.Size,lo,ImVec2(lo.x,hi.y),Col(top),Col(bot));
}
// A soft edge around a rounded box: a ring from the box outward, nothing under the box itself. drop moves its outer side.
inline void Halo(ImDrawList* dl,ImVec2 lo,ImVec2 hi,float round,float spread,float drop,unsigned col,float alpha){
 alpha*=ImGui::GetStyle().Alpha;if(alpha<=0||spread<=0||hi.x<=lo.x||hi.y<=lo.y)return;
 constexpr int N=6,P=4*N;round=ImClamp(round,0.f,ImMin(hi.x-lo.x,hi.y-lo.y)*.5f);
 const ImVec2 mid[4]={{hi.x-round,hi.y-round},{lo.x+round,hi.y-round},{lo.x+round,lo.y+round},{hi.x-round,lo.y+round}};
 constexpr float at[3]={0,.4f,1},part[3]={1,.38f,0};const ImVec2 uv=ImGui::GetFontTexUvWhitePixel();
 dl->PrimReserve(P*12,P*3);const unsigned v=dl->_VtxCurrentIdx;
 for(int j=0;j<P;++j){
  const float t=(j/N+float(j%N)/(N-1))*IM_PI*.5f,x=std::cos(t),y=std::sin(t);
  for(int k=0;k<3;++k)dl->PrimWriteVtx(ImVec2(mid[j/N].x+x*(round+spread*at[k]),mid[j/N].y+y*(round+spread*at[k])+drop*at[k]),uv,Col(col,alpha*part[k]));
 }
 for(int j=0;j<P;++j){const unsigned a=v+j*3,b=v+(j+1)%P*3;
  for(unsigned k=0;k<2;++k)for(unsigned i:{a+k,b+k,b+k+1,a+k,b+k+1,a+k+1})dl->PrimWriteIdx(ImDrawIdx(i));}
}
inline float Scale(){return ImMax(.5f,ImGui::GetStyle().FontScaleMain);}
inline void WindowShadow(ImDrawList* dl,ImVec2 lo,ImVec2 hi,float round){
 if(lookOn&&L().shadowA>0)Halo(dl,lo,hi,round,L().shadowSpread*Scale(),L().shadowDrop*Scale(),L().shadow,L().shadowA);
}
// A texture is a see-through 512 px tile (white where lighter, black where darker), so it sits on any colour.
struct Tile{int kind;float gain;unsigned col;ImTextureData* tex;};
inline std::vector<Tile> tiles;
inline void Forget(){for(auto& t:tiles){ImGui::UnregisterUserTexture(t.tex);IM_DELETE(t.tex);}tiles.clear();}
inline float Band(int v){                 // tartan, 128 px repeat: one wide band, thin lines
 v&=127;return v<44?.55f:(v>=62&&v<66)||(v>=72&&v<76)?.9f:(v>=100&&v<103)?.6f:0;
}
inline ImU32 TilePixel(TexSpec t,unsigned col,int x,int y){
 float d=0;
 if(t.kind==TexPaper)d=Noise(x,y)*.5f+Noise(x/3,y/3)*.5f;
 else if(t.kind==TexLinen){
  const bool over=((x>>1)+(y>>1))&1;
  d=(over?.55f:-.55f)+(over?Noise(x/16,y>>1):Noise(x>>1,y/16))*.65f;
 }else if(t.kind==TexWood)d=CottagePanelField(x,y);
 else if(t.kind==TexPlaid){                // twill: warp and weft show on alternating diagonals
  const bool twill=((x+y)>>1)&1;const float v=(Band(x)+Band(y))*.5f+(twill?Band(x):Band(y))*.35f;
  return Col(col,v*t.gain/255.f);
 }
 d*=t.gain/255.f;return Col(d>0?0xFFFFFF:0x000000,std::fabs(d));
}
inline ImTextureData* Texture(TexSpec t,unsigned col){
 for(auto& m:tiles)if(m.kind==t.kind&&m.gain==t.gain&&m.col==col)return m.tex;
 auto* tex=IM_NEW(ImTextureData)();tex->Create(ImTextureFormat_RGBA32,512,512);auto* px=(ImU32*)tex->Pixels;
 for(int y=0;y<512;++y)for(int x=0;x<512;++x)px[y*512+x]=TilePixel(t,col,x,y);
 tex->UseColors=true;tex->UsedRect.x=tex->UsedRect.y=0;tex->UsedRect.w=tex->UsedRect.h=512;
 ImGui::RegisterUserTexture(tex);tiles.push_back({t.kind,t.gain,col,tex});return tex;
}
inline void PaintTex(ImDrawList* dl,ImVec2 lo,ImVec2 hi,TexSpec t,float round){
 if(t.kind==TexNone||t.gain<=0||!GImGui)return;
 auto* tex=Texture(t,L().plaid);const float in=std::ceil(round*.3f);lo.x+=in;lo.y+=in;hi.x-=in;hi.y-=in;
 for(float y=lo.y;y<hi.y;y+=512)for(float x=lo.x;x<hi.x;x+=512){
  const ImVec2 end(ImMin(x+512,hi.x),ImMin(y+512,hi.y));
  dl->AddImage(tex->GetTexRef(),ImVec2(x,y),end,ImVec2(0,0),ImVec2((end.x-x)/512,(end.y-y)/512));
 }
}
// Stands in for UiPick::Paint: grain on the page only, never on boxes, lists or buttons.
inline void PaintBody(ImDrawList* dl,ImVec2 lo,ImVec2 hi,ImU32 fill,float round){
 if(solidInputDepth>0||fill!=Col(P().body))return;
 PaintTex(dl,lo,hi,L().bodyTex,round);
}
// A bar in the title's colour: the menu at the top of the screen (clear where the menu is a floating piece).
inline void PaintBar(ImDrawList* dl,ImVec2 lo,ImVec2 hi,ImU32 fill){if(fill&IM_COL32_A_MASK)PaintTex(dl,lo,hi,L().titleTex,0);}
// The two bars across the screen, in a theme that has them.
inline bool IsBar(const ImGuiWindow* w){return !std::strcmp(w->Name,"##statsbar")||!std::strcmp(w->Name,"##MainMenuBar");}
inline ImU32 BarFill(const ImGuiWindow* w,ImU32 fill){
 return lookOn&&L().bar&&!std::strcmp(w->Name,"##statsbar")?(fill&IM_COL32_A_MASK)|(Col(L().bar)&~IM_COL32_A_MASK):fill;
}
// The line around a window. A bar across the screen has one along its lower edge only (true = drawn here).
inline ImU32 WindowLine(const ImGuiWindow* w){
 const bool own=lookOn&&L().winLine&&!(w->Flags&(ImGuiWindowFlags_ChildWindow|ImGuiWindowFlags_Popup|ImGuiWindowFlags_Tooltip));
 return own?Col(L().winLine,ImGui::GetStyle().Alpha):ImGui::GetColorU32(ImGuiCol_Border);
}
inline bool BarLine(ImGuiWindow* w,float size){
 if(!lookOn||!L().winLine||!IsBar(w))return false;
 const float y=w->Pos.y+w->Size.y-size;w->DrawList->AddRectFilled(ImVec2(w->Pos.x,y),ImVec2(w->Pos.x+w->Size.x,y+size),WindowLine(w));return true;
}
// The background of a window: the page with its run of colour, or a card for a list and a reading pane. under = the draw
// list of the window the card lies on (its shadow falls there). False = neither: the caller fills it flat. A bar is too
// low for a run of colour.
enum Ground{GroundFlat,GroundPage,GroundCard};
inline Ground GroundOf(ImVec2 lo,ImVec2 hi,ImU32 fill,bool child){
 const Look& l=L();const ImU32 rgb=fill|IM_COL32_A_MASK;
 if(!lookOn)return GroundFlat;
 if(child&&l.cardLine&&rgb==Col(l.p.well))return GroundCard;
 return (l.pageTop||l.pageBot)&&rgb==Col(l.p.body)&&hi.y-lo.y>ImGui::GetFontSize()*5?GroundPage:GroundFlat;
}
inline Ground PaintGround(ImDrawList* dl,ImDrawList* under,ImVec2 lo,ImVec2 hi,ImU32 fill,float round,ImDrawFlags flags,bool child){
 const Ground g=GroundOf(lo,hi,fill,child);const Look& l=L();const float a=float(fill>>IM_COL32_A_SHIFT&255)/255;
 if(g==GroundPage)Gradient(dl,lo,hi,l.pageTop,l.pageBot,round,flags,a);
 else if(g==GroundCard){
  const float s=ImMax(1.f,ImGui::GetStyle().FontScaleMain);
  if(under)Halo(under,lo,hi,round,4*s,s,0x965A8C,l.cardShadow*a);
  dl->AddRectFilled(lo,hi,fill,round,flags);
  dl->AddRect(ImVec2(lo.x+s*.5f,lo.y+s*.5f),ImVec2(hi.x-s*.5f,hi.y-s*.5f),Col(l.cardLine,a),round,flags,s);
 }
 return g;
}
// A list without a border of its own had none of its words clear of the card's edge. Not where the contents have their own
// places from the left: the tree of the inventory (its arrows), the map (names and picture would part), Ellie's rows, OpenSuite. A low strip of a fixed height keeps its height for its contents.
inline bool OwnPlaces(const char* name){return std::strstr(name,"##inv_tree")||std::strstr(name,"##worldmapcanvas")||std::strstr(name,"##ellie_")||std::strstr(name,"##babysuite");}
inline ImVec2 ListMargin(const char* name,float height){
 const ImVec4 bg=ImGui::GetStyle().Colors[ImGuiCol_ChildBg];
 if(!lookOn||!L().cardLine||bg.w<=0||(ImGui::ColorConvertFloat4ToU32(bg)|IM_COL32_A_MASK)!=Col(L().p.well)||OwnPlaces(name))return ImVec2(0,0);
 const float s=ImMax(1.f,ImGui::GetStyle().FontScaleMain);return ImVec2(8*s,height>0?0:4*s);
}
// A plate a panel draws over its whole window follows the window's round corners and leaves its line in sight.
// Also in a theme that keeps its old look: its other windows are round too.
inline bool WholePlate(const ImGuiWindow* w,ImVec2 lo,ImVec2 hi,ImU32 col){
 if(!partsOn||w->WindowBorderSize<=0||lo.x>w->Pos.x||lo.y>w->Pos.y||hi.x<w->Pos.x+w->Size.x||hi.y<w->Pos.y+w->Size.y)return false;
 const float b=w->WindowBorderSize;
 w->DrawList->AddRectFilled(ImVec2(w->Pos.x+b,w->Pos.y+b),ImVec2(w->Pos.x+w->Size.x-b,w->Pos.y+w->Size.y-b),col,ImMax(0.f,w->WindowRounding-b));return true;
}
// Chat and IM stand at their newest line, so the box cut the oldest one in sight in two. What to leave free above the first
// whole line (all lines there have one height); 0 while someone reads further up. Called just after the child began.
inline float WholeLines(const char* name){
 if(!partsOn||(std::strcmp(name,"##chat_scroll")&&std::strncmp(name,"##im_msgs_",10)))return 0;
 const ImGuiWindow* w=ImGui::GetCurrentWindow();const float line=ImGui::GetTextLineHeight(),step=ImTrunc(line+ImGui::GetStyle().ItemSpacing.y),left=w->ScrollMax.y-w->Scroll.y;
 if(w->SkipItems||w->ScrollMax.y<=0||left>step||step<=0)return 0;
 const float cut=std::fmod(w->InnerRect.GetHeight()-w->WindowPadding.y-line+left,step)-1;   // 1: positions are whole pixels
 return cut>0&&cut<step-2.5f?cut:0;
}
// How much of the blurred scene a surface shows: the user's own percentage on a bar, a menu, a tip; on a page and on a
// card that times the theme's factor, because on a light surface the same share is hardly seen. It stops where the
// theme's text would no longer read at 4.7:1 over a black scene, on the darkest line of the page's grain.
inline constexpr float MaxPageScene=.36f;
inline constexpr float GrainMost=128.f/42.f;   // the field's largest value
inline ImVec4 OverBlack(Ground g,float share){
 ImVec4 c=Hex(g==GroundCard?P().well:L().pageTop?L().pageTop:P().body);
 const float left=(1-share)*(1-(g==GroundPage&&L().bodyTex.kind==TexWood?L().bodyTex.gain*GrainMost/255:0));c.x*=left;c.y*=left;c.z*=left;return c;
}
inline float MostScene(Ground g){
 static float most[3][2]={};float& m=most[theme][g==GroundCard];   // PIN_RENDER
 if(m<=0)for(m=MaxPageScene;m>.02f&&Contrast(Hex(P().text),OverBlack(g,m))<4.7f;m-=.005f){}
 return m;
}
inline float SceneShare(Ground g){
 const float user=frostFramePercent*.01f;if(g==GroundFlat)return user;
 const float gain=g==GroundCard?L().cardScene:L().pageScene,most=MostScene(g),low=ImMin(.1f*gain,most),high=ImMin(.2f*gain,most);
 return user<=.1f?low*user*10:low+(high-low)*(user*10-1);
}
inline float SceneGain(Ground g){return frostFramePercent>0?SceneShare(g)/(frostFramePercent*.01f):0;}
// What are the words on that are being drawn: the page itself, a card, or something solid (a bar, a menu, the login)?
inline Ground WordsOn(){
 if(!lookOn||!L().pageTop)return GroundFlat;
 const ImGuiWindow* w=ImGui::GetCurrentWindow();
 for(;w&&(w->Flags&ImGuiWindowFlags_ChildWindow)&&!(w->Flags&ImGuiWindowFlags_Popup);w=w->ParentWindow)
  if(!(w->Flags&ImGuiWindowFlags_NoBackground)&&ImGui::GetStyle().Colors[ImGuiCol_ChildBg].w>0)
   return L().cardLine&&L().cardScene>0&&(ImGui::GetColorU32(ImGuiCol_ChildBg)|IM_COL32_A_MASK)==Col(P().well)?GroundCard:GroundFlat;
 return w&&!(w->Flags&(ImGuiWindowFlags_Popup|ImGuiWindowFlags_Tooltip|ImGuiWindowFlags_NoBackground))&&!(w->Name[0]=='#'&&w->Name[1]=='#')?GroundPage:GroundFlat;
}
inline bool OnPage(){return WordsOn()==GroundPage;}
// An ink pushed darker until it reads at `want` on `back`. cover: how much of a pixel a letter's stroke fills (thin small
// letters never reach their own colour).
inline ImVec4 InkUntil(ImVec4 ink,ImVec4 back,float want,float cover=1){
 struct Seen{ImU32 ink,back;float want,cover;ImVec4 out;};static Seen seen[32]={};static int next=0;   // PIN_RENDER
 const ImU32 a=ImGui::ColorConvertFloat4ToU32(ink),b=ImGui::ColorConvertFloat4ToU32(back);
 for(const auto& e:seen)if(e.ink==a&&e.back==b&&e.want==want&&e.cover==cover)return e.out;
 ImVec4 c=ink;for(int n=0;n<80&&Contrast(ImLerp(back,c,cover),back)<want;++n){c.x*=.97f;c.y*=.97f;c.z*=.97f;}
 seen[next]={a,b,want,cover,c};next=(next+1)&31;return c;
}
// Quiet and coloured words on a page or a card read at 5:1 with a black scene behind the window (its letters lose a little of it).
// On wood that is 4.6 on its darkest line, which is 5.1 between the lines. Thin small words fill about 91 % of a pixel (4.35-4.47
// measured at 5:1), so for them the bar holds for what is seen; the heavier letters of a name keep their colour.
inline constexpr float QuietCover=.91f;
inline ImVec4 SceneInk(ImVec4 ink,Ground g,bool thin=true){
 if(g==GroundFlat)return ink;
 const bool wood=g==GroundPage&&L().bodyTex.kind==TexWood;const ImVec4 back=OverBlack(g,SceneShare(g));
 return thin?InkUntil(ink,back,wood?4.25f:4.65f,QuietCover):InkUntil(ink,back,wood?4.6f:5);
}
inline ImVec4 PageInk(ImVec4 ink,bool thin=true){return SceneInk(ink,GroundPage,thin);}
inline ImVec4 InkHere(ImVec4 ink,bool thin=true){return SceneInk(ink,WordsOn(),thin);}
// The small thin letters of the status row, on its own colour (a floating piece is solid, a bar shows the user's share) or on a raised button there.
inline constexpr float StripCover=.8f;
inline ImVec4 StripInk(ImVec4 ink,ImVec4 back){const float w=ink.w;ink.w=1;ImVec4 c=InkUntil(ink,back,4.6f,StripCover);c.w=w;return c;}
inline ImVec4 StripGround(bool piece){
 ImVec4 c=Hex(L().bar?L().bar:P().raised);const float left=piece?1:1-ImMin(SceneShare(GroundFlat),MaxPageScene);c.x*=left;c.y*=left;c.z*=left;return c;
}
// Where the words of a title end: "Chat  [Ctrl+H]##chat_panel" is painted as "Chat". The whole text stays the window's
// identity (layouts, tests), and the menus show the keys. Null = paint all of it, as CalcTextSize takes it.
inline const char* TitleEnd(const char* name){
 if(!lookOn)return nullptr;
 const char* key=std::strstr(name,"  [Ctrl+");const char* shut=key?std::strchr(key,']'):nullptr;
 return shut&&(!shut[1]||(shut[1]=='#'&&shut[2]=='#'))?key:nullptr;
}
// Room the theme mark takes left of the title; 0 = the bar is too narrow and has none.
inline float MarkWidth(float barW,float barH){
 return lookOn&&L().motif!=MotifNone&&barW>barH*9?barH*.86f:0;
}
// How much of a title texture is left behind the words: they stand on a nearly plain bar.
inline constexpr float TitleVeil=.72f;
// The part of the bar's own height that its bottom edge fills (scallops and lace hang below the bar instead). Title,
// mark and window buttons are centred in what is left: half this height above the middle.
inline float StripHeight(bool minimized){
 return lookOn&&!minimized&&(L().edge==EdgeGingham||L().edge==EdgeLine)?L().edgeH*ImMax(.5f,ImGui::GetStyle().FontScaleMain):0;
}
inline float TitleLift(bool minimized){return ImTrunc(StripHeight(minimized)*.5f);}
// A minimized window is only its bar: round all over and without the edge that hangs below it.
inline void TitleBar(ImDrawList* dl,ImVec2 lo,ImVec2 hi,float round,float textEnd,bool minimized=false){
 const Look& l=L();const float s=ImMax(.5f,ImGui::GetStyle().FontScaleMain),barH=hi.y-lo.y;
 Gradient(dl,lo,hi,l.titleTop,l.titleBot,round,minimized?ImDrawFlags_RoundCornersAll:ImDrawFlags_RoundCornersTop);
 if(l.titleTex.kind!=TexNone){
  PaintTex(dl,lo,hi,l.titleTex,round);
  const float in=std::ceil(round*.3f),a=ImMin(textEnd,hi.x-in),b=ImMin(a+barH*1.6f,hi.x-in);
  const ImVec2 vlo(lo.x+in,lo.y+in);const ImU32 t1=Col(l.titleTop,TitleVeil),b1=Col(l.titleBot,TitleVeil),t0=Col(l.titleTop,0),b0=Col(l.titleBot,0);
  if(a>vlo.x)dl->AddRectFilledMultiColor(vlo,ImVec2(a,hi.y-in),t1,t1,b1,b1);
  if(b>a)dl->AddRectFilledMultiColor(ImVec2(a,vlo.y),ImVec2(b,hi.y-in),t1,t0,b0,b1);
 }
 const float h=l.edgeH*s;const ImU32 c=Col(l.edgeCol),c2=Col(l.edgeCol2);
 if(minimized){}
 else if(l.edge==EdgeLine)dl->AddRectFilled(ImVec2(lo.x,hi.y-h),hi,c);
 else if(l.edge==EdgeScallop||l.edge==EdgeLace){
  // Whole scallops across the width: no cut one at the right edge.
  const int n=ImMax(1,int((hi.x-lo.x)/(l.edgeH*2.2f*s)+.5f));const float w=(hi.x-lo.x)/n,r=w*.5f;
  for(int i=0;i<n;++i){
   const ImVec2 m(lo.x+w*(i+.5f),hi.y-.5f);
   dl->PathArcTo(m,r,0,IM_PI,10);dl->PathFillConvex(c);
   if(l.edge==EdgeLace){
    dl->AddCircleFilled(ImVec2(m.x,m.y+r*.42f),r*.24f,Col(l.p.body),8);
    dl->PathArcTo(m,r-.5f,0,IM_PI,10);dl->PathStroke(c2,0,1);
   }
  }
  if(l.edge==EdgeLace)dl->AddRectFilled(ImVec2(lo.x,hi.y-1.5f*s),hi,c2);
 }else if(l.edge==EdgeGingham){
  const float q=h*.5f;int row=0;
  dl->AddRectFilled(ImVec2(lo.x,hi.y-h),hi,c2);
  for(float y=hi.y-h;y<hi.y-.1f;y+=q,++row){int col=0;
   for(float x=lo.x;x<hi.x;x+=q,++col){
    const float k=(row&1)&&(col&1)?1.f:((row&1)||(col&1))?.5f:0.f;
    if(k>0)dl->AddRectFilled(ImVec2(x,y),ImVec2(ImMin(x+q,hi.x),ImMin(y+q,hi.y)),Col(l.edgeCol,k));
   }}
 }
 const float mark=MarkWidth(hi.x-lo.x,barH);
 if(mark>0){
  const float size=barH*.52f;
  const ImVec2 at(lo.x+ImGui::GetStyle().FramePadding.x+mark*.42f,(lo.y+hi.y)*.5f-TitleLift(minimized));
  if(l.motif==MotifHeart)Heart(dl,at,size,Col(l.motifCol));
  else if(l.motif==MotifBat)Bat(dl,at,size*1.35f,Col(l.motifCol));
  else Flower(dl,at,size);
 }
}
// Hides a long title behind the window buttons in the bar's own colours; the edge along the bottom stays.
inline void TitleCover(ImDrawList* dl,ImVec2 lo,ImVec2 hi,bool minimized){
 const Look& l=L();const float s=ImMax(.5f,ImGui::GetStyle().FontScaleMain);
 hi.y-=!minimized&&l.edge==EdgeLace?1.5f*s:StripHeight(minimized);
 if(hi.y>lo.y&&hi.x>lo.x)Gradient(dl,lo,hi,l.titleTop,l.titleBot,0,0);
}
// A plate in the theme's own button colour gets its shading; a coloured or see-through button keeps its fill.
inline void Button(ImDrawList* dl,ImVec2 lo,ImVec2 hi,ImU32 fill,float round){
 const Look& l=L();
 const bool rest=fill==ImGui::GetColorU32(Hex(l.p.button)),hover=!rest&&fill==ImGui::GetColorU32(Hex(l.p.hover));
 if((!rest&&!hover)||l.btnTop==l.btnBot)return;
 const float a=ImGui::GetStyle().Alpha,e=hi.y-lo.y>14?l.btnEdgeH*ImGui::GetStyle().FontScaleMain:0;
 if(e>0)dl->AddRectFilled(lo,hi,Col(l.btnEdge,a),round);
 Gradient(dl,lo,ImVec2(hi.x,hi.y-e),hover?l.p.hover:l.btnTop,l.btnBot,round,0,a);
}
// A theme that keeps its old look, with the rows, tabs and switches of the new one in its own colours.
inline bool PartsOnly(){return partsOn&&!lookOn&&theme==2;}
// What is on there: the button a little toward gold, and a thin gold line inside it. The bottom bar has said "open" so
// since 12-05; the picked tab says it the same way.
inline ImVec4 QuietTint(ImGuiCol of){const ImVec4 base=ImGui::GetStyleColorVec4(of);ImVec4 c=ImLerp(base,Hex(P().hint),.18f);c.w=base.w;return c;}
inline void QuietLine(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 const float in=ImGui::GetStyle().FramePadding.x;
 dl->AddRectFilled(ImVec2(lo.x+in,hi.y-3),ImVec2(hi.x-in,hi.y-1),ImGui::ColorConvertFloat4ToU32(Hex(P().hint)),1);
}
// The raised button: main action, picked, on, open. The words stand in the middle of its face, not of face and lip.
inline bool IsRaised(ImU32 fill){
 return lookOn&&L().onTop&&(fill&IM_COL32_A_MASK)&&(fill|IM_COL32_A_MASK)==Col(P().selected);
}
// The one big button of a page (Log in): rounder, a deeper lip, a glow, and the theme's mark before its words.
inline bool IsBig(float h){return h>ImGui::GetFontSize()*2.2f;}
inline float RaisedRound(float h){return IsBig(h)?h*.33f:ImGui::GetStyle().FrameRounding;}
inline void BigMark(ImDrawList* dl,ImVec2 lo,ImVec2 hi,float words){
 const float size=ImGui::GetFontSize()*1.1f,x=(lo.x+hi.x-words)*.5f-size;
 if(IsBig(hi.y-lo.y)&&L().motif==MotifHeart&&x-size*.6f>lo.x+ImGui::GetStyle().FramePadding.x)Heart(dl,ImVec2(x,(lo.y+hi.y)*.5f),size,Col(L().motifCol));
}
inline float LipHeight(float h){return L().onLipH<=0?0:IsBig(h)?ImTrunc(h*.075f+.5f):h>14?ImTrunc(L().onLipH*ImMax(1.f,ImGui::GetStyle().FontScaleMain)+.5f):0;}
inline float LabelShift(float h,bool down){return ImTrunc(LipHeight(h)*(down?.5f:-.5f));}
inline void Raised(ImDrawList* dl,ImVec2 lo,ImVec2 hi,ImU32 fill,float round,float lip,bool hover,bool down){
 const Look& l=L();const float a=float(fill>>IM_COL32_A_SHIFT&255)/255,w=ImMax(1.f,ImTrunc(1.5f*ImGui::GetStyle().FontScaleMain));
 if(IsBig(hi.y-lo.y)&&l.loginRim)Halo(dl,lo,hi,round,(hi.y-lo.y)*.35f,0,0xE86EAC,.36f);
 if(down)lo.y+=lip;
 else if(lip>0){dl->AddRectFilled(ImVec2(lo.x,lo.y+lip),hi,Col(l.onLip,a),round);hi.y-=lip;}
 // Two runs that meet at 55 %, on a whole pixel. Under the mouse the face is one step lighter. A flat face stays flat.
 const float m=ImFloor(lo.y+(hi.y-lo.y)*.55f);const unsigned top=hover&&!down?0xFFFFFF:l.onTop,mid=hover&&!down?l.onTop:l.p.selected,bot=hover&&!down?l.p.selected:l.onBot;
 if(l.onTop==l.onBot)dl->AddRectFilled(lo,hi,(ImGui::ColorConvertFloat4ToU32(ImLerp(Hex(l.onTop),ImVec4(1,1,1,1),hover&&!down?.2f:0.f))&~IM_COL32_A_MASK)|(fill&IM_COL32_A_MASK),round);
 else{
 Gradient(dl,lo,ImVec2(hi.x,m),top,mid,round,ImDrawFlags_RoundCornersTop,a);
 Gradient(dl,ImVec2(lo.x,m),hi,mid,bot,round,ImDrawFlags_RoundCornersBottom,a);
 }
 dl->AddRect(ImVec2(lo.x+w*.5f,lo.y+w*.5f),ImVec2(hi.x-w*.5f,hi.y-w*.5f),Col(l.onRim,a),ImMax(0.f,round-w*.5f),0,w);
}
// The line around a box to type in, tick or slide: darker than the one around windows and plain buttons.
inline ImVec4 BoxEdge(){
 const ImVec4 c=ImGui::GetStyle().Colors[ImGuiCol_Border];
 if(!lookOn||!L().line||ImGui::ColorConvertFloat4ToU32(c)!=Col(L().line))return c;
 return Hex(P().border);
}
// A row in a list (UI_BUTTON mode 6): a button with a button's id and events, drawn flat over the whole width. Its words
// start at the left; picked = the row tint and a bar at its left. False = this theme has no rows: draw a button.
inline bool HasRows(){return lookOn?L().rowPick!=0:PartsOnly();}
inline ImVec4 RowPick(){return Hex(lookOn?L().rowPick:P().selected);}
inline float RowHeight(){return ImTrunc(ImGui::GetTextLineHeight()*1.4f);}
// An inventory row says what it is with a tag: "> [CLO] Clothing (6)", "    [OBJ] Brass Lantern", "->[NC] Rules". Here the
// tag becomes a small drawing and "> " / "v " a chevron. Lines on a 16 x 16 grid, two hex digits a point, z = closed.
struct RowIcon{const char* tag;const char* folder;const char* lines;};
inline constexpr RowIcon rowIcons[]={
 {"[TEX]","Textures","22d2dd2dz 2b66aac8db"},{"[SND]","Sounds","2656929d5a2az b5c7c9bb"},{"[LM]","Landmarks","7e37345191b4b7z 64848666z"},
 {"[CLO]","Clothing","521327464dada6c7d39274z"},{"[OBJ]","Objects","71d4db7e1b14z 1477d4 777e"},{"[NC]","Notecards","3191c4ce3ez 57a7 5aaa"},
 {"[LSL]","Scripts","52175c a2e7ac"},{"[BP]","Body Parts","6181a3a587674543z 1e2a5999cade"},{"[TRS]","Trash","23d3 53519193 334ebec3"},
 {"[ANI]","Animations","31d73dz"},{"[GES]","Gestures","22d2da7a4d4a2az 567896"},{"[CUR]","Current Outfit","53526182847577 77dc1cz"},
 {"[OUT]","My Outfits","53526182847577 77dc1cz"},{"[MAT]","Materials","5191d5d99d5d1915z 7455"},{"[MKT]","Marketplace Listings","25d5ce3ez 5552a2a5"},
 {"[DIR]","","226284d4dd2dz"}};
inline constexpr int RowFolder=sizeof(rowIcons)/sizeof(rowIcons[0])-1;
inline void DrawLines(ImDrawList* dl,const char* s,ImVec2 at,float size,ImU32 col,float w){
 auto hex=[](char c){return float(c<='9'?c-'0':c-'a'+10);};
 for(;*s;){while(*s==' ')++s;
  while(*s&&*s!=' '&&*s!='z'){dl->PathLineTo(ImVec2(at.x+(hex(s[0])+.5f)*size/16,at.y+(hex(s[1])+.5f)*size/16));s+=2;}
  const bool shut=*s=='z';if(shut)++s;dl->PathStroke(col,shut?ImDrawFlags_Closed:0,w);
 }
}
// A row taken apart. Only a tag the viewer itself put there counts: an item always has one before its name, a folder
// only when it is one of the system's own ("[CLO] " then its fixed name); anything else stays the words it was.
struct RowParts{int level=0;char arrow=0;bool link=false;int icon=-1;const char* name=nullptr;const char* nameEnd=nullptr;const char* tail=nullptr;};
inline bool RowRead(const char* label,RowParts& r){
 r=RowParts();const char* s=label;while(*s==' ')++s;r.level=int(s-label)/2;
 auto tagAt=[](const char* at){for(int i=0;i<=RowFolder;++i)if(!std::strncmp(at,rowIcons[i].tag,std::strlen(rowIcons[i].tag)))return i;return -1;};
 const char* end=ImGui::FindRenderedTextEnd(label);r.nameEnd=end;
 if((s[0]=='>'||s[0]=='v')&&s[1]==' '){
  r.arrow=s[0];s+=2;r.icon=RowFolder;
  // " (12)" and " ..." behind a folder's name.
  const char* t=end;if(t-s>3&&t[-1]==')'){--t;while(t>s&&t[-1]>='0'&&t[-1]<='9')--t;if(t-s>2&&t[-1]=='('&&t[-2]==' '&&t<end-1)r.tail=t-2;}
  else if(end-s>4&&!std::strncmp(end-4," ...",4))r.tail=end-4;
  const int i=tagAt(s);
  if(i>=0&&i!=RowFolder){const char* n=s+std::strlen(rowIcons[i].tag);const size_t len=std::strlen(rowIcons[i].folder);
   if(*n==' '&&!std::strncmp(n+1,rowIcons[i].folder,len)&&n+1+len==(r.tail?r.tail:end)){r.icon=i;s=n+1;}}
 }else{
  if(s[0]=='-'&&s[1]=='>'){r.link=true;s+=2;}
  r.icon=tagAt(s);if(r.icon<0){if(r.link)s-=2;r.link=false;if(s[0]!='['&&!(s[0]=='-'&&s[1]=='>'))return false;}   // "[?]", "[---]": as written
  else{s+=std::strlen(rowIcons[r.icon].tag);
   if(r.icon==RowFolder){const int i=tagAt(s);if(i>=0&&i!=RowFolder)s+=std::strlen(rowIcons[i].tag)+1;}
   if(*s==' ')++s;}
  if(end-s>7&&!std::strncmp(end-7," (worn)",7))r.tail=end-7;
 }
 r.name=s;return s<end;
}
// Its width; with a draw list also the drawing, from at (the top left of the words).
inline float RowDraw(const RowParts& r,ImDrawList* dl,ImVec2 at){
 const float em=ImGui::GetFontSize(),step=em*1.05f,w=ImMax(1.f,em/15);const ImU32 ink=ImGui::GetColorU32(Hex(P().text)),quiet=ImGui::GetColorU32(InkHere(Hex(P().secondary))),mark=ImGui::GetColorU32(InkHere(Hex(P().hint)));
 float x=at.x+r.level*step;
 if(r.arrow){
  if(dl){const float a=em*.17f,cx=x+em*.34f,cy=at.y+em*.52f;
   if(r.arrow=='v'){dl->PathLineTo(ImVec2(cx-a*1.5f,cy-a*.75f));dl->PathLineTo(ImVec2(cx,cy+a*.75f));dl->PathLineTo(ImVec2(cx+a*1.5f,cy-a*.75f));}
   else{dl->PathLineTo(ImVec2(cx-a*.75f,cy-a*1.5f));dl->PathLineTo(ImVec2(cx+a*.75f,cy));dl->PathLineTo(ImVec2(cx-a*.75f,cy+a*1.5f));}
   dl->PathStroke(mark,0,w*1.3f);}
  x+=step;
 }
 auto word=[&](const char* a,const char* b,ImU32 col){if(dl)dl->AddText(ImVec2(x,at.y),col,a,b);x+=ImGui::CalcTextSize(a,b,false).x;};
 if(r.link){word("->",nullptr,quiet);x+=em*.2f;}
 if(r.icon>=0){if(dl)DrawLines(dl,rowIcons[r.icon].lines,ImVec2(x,at.y+em*.08f),em*.88f,quiet,w);x+=em*1.15f;}
 word(r.name,r.tail?r.tail:r.nameEnd,ink);if(r.tail)word(r.tail,r.nameEnd,quiet);
 return x-at.x;
}
// A row above or below what the window shows: its place in the list and its id, no words measured (a search can open thousands
// of rows). The row that is held down or has the keyboard goes the whole way, as ImGui::Button does with it.
inline bool RowAway(const char* label){
 const ImGuiContext& g=*ImGui::GetCurrentContext();ImGuiWindow* w=ImGui::GetCurrentWindow();
 const ImVec2 at=w->DC.CursorPos,size(ImMax(1.f,ImGui::GetContentRegionAvail().x),RowHeight());
 if(at.y<=w->ClipRect.Max.y&&at.y+size.y>=w->ClipRect.Min.y)return false;
 const ImGuiID id=w->GetID(label);if(id==g.ActiveId||id==g.ActiveIdPreviousFrame||id==g.NavId||id==g.NavActivateId)return false;
 ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(ImGui::GetStyle().ItemSpacing.x,0));ImGui::ItemSize(size,0);ImGui::PopStyleVar();
 ImGui::ItemAdd(ImRect(at,ImVec2(at.x+size.x,at.y+size.y)),id);return true;
}
inline bool RowButton(const char* label,bool picked){
 if(RowAway(label))return false;
 RowParts parts;const bool drawn=RowRead(label,parts);
 const float s=ImMax(1.f,ImGui::GetStyle().FontScaleMain);ImVec4 rest=RowPick();if(!picked)rest.w=0;
 ImGui::PushStyleColor(ImGuiCol_Button,rest);ImGui::PushStyleColor(ImGuiCol_ButtonHovered,picked?rest:ImGui::GetStyleColorVec4(ImGuiCol_HeaderHovered));
 ImGui::PushStyleColor(ImGuiCol_ButtonActive,RowPick());ImGui::PushStyleColor(ImGuiCol_Text,Hex(P().text));
 ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize,0.f);ImGui::PushStyleVar(ImGuiStyleVar_ButtonTextAlign,ImVec2(0,.5f));
 ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(ImGui::GetStyle().FramePadding.x,0));
 ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(ImGui::GetStyle().ItemSpacing.x,0));
 // A long name in a narrow window stays as wide as its words, as a button is.
 const float wide=ImMax(ImGui::GetContentRegionAvail().x,(drawn?RowDraw(parts,nullptr,ImVec2(0,0)):ImGui::CalcTextSize(label,nullptr,true).x)+2*ImGui::GetStyle().FramePadding.x);
 if(drawn)ImGui::PushStyleColor(ImGuiCol_Text,ImVec4(0,0,0,0));   // the button keeps its id, its events and its log text
 const bool hit=ImGui::Button(label,ImVec2(wide,RowHeight()));
 if(drawn){
  ImGui::PopStyleColor();const ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();
  if(ImGui::IsItemVisible())RowDraw(parts,ImGui::GetWindowDrawList(),ImVec2(ImTrunc(lo.x+ImGui::GetStyle().FramePadding.x),ImTrunc(lo.y+(hi.y-lo.y-ImGui::GetFontSize())*.5f)));
 }
 ImGui::PopStyleVar(4);ImGui::PopStyleColor(4);
 if(picked){
  const ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();
  ImGui::GetWindowDrawList()->AddRectFilled(ImVec2(lo.x,lo.y+2*s),ImVec2(lo.x+4*s,hi.y-2*s),ImGui::GetColorU32(Hex(P().accent)),2*s);
 }
 return hit;
}
// A strip: tabs, filters or the bottom bar's buttons side by side on one white plate. The plain ones in it have no line.
inline bool inStrip=false;                // PIN_RENDER, within one submit
inline bool HasStrips(){return lookOn&&L().strip;}
// Tabs in one strip: on a plate, or where a theme keeps its old look only flat, without one.
inline bool HasTabs(){return HasStrips()||PartsOnly();}
// Does a plain button in a strip have no plate of its own? (On a plate of the same colour it makes no difference.)
inline bool BareInStrip(ImU32 fill){return inStrip&&(PartsOnly()||(lookOn&&L().bar))&&fill==ImGui::GetColorU32(Hex(P().button));}
inline float StripPad(){return ImTrunc(2*ImMax(1.f,ImGui::GetStyle().FontScaleMain));}
inline float StripGap(){return ImTrunc(3*ImMax(1.f,ImGui::GetStyle().FontScaleMain));}
// width = that of its buttons and the gaps. The next button starts inside the plate.
inline void StripPlate(float width,float pad=StripPad()){
 const float w=ImMax(1.f,ImTrunc(Scale()));ImVec2 at=ImGui::GetCursorScreenPos();auto* dl=ImGui::GetWindowDrawList();
 const ImVec2 lo(at.x,at.y-pad),hi(at.x+width+2*pad,at.y+ImGui::GetFrameHeight()+pad);const float round=ImGui::GetStyle().FrameRounding+pad;
 dl->AddRectFilled(lo,hi,Col(P().raised),round);dl->AddRect(ImVec2(lo.x+w*.5f,lo.y+w*.5f),ImVec2(hi.x-w*.5f,hi.y-w*.5f),Col(L().line),round,0,w);
 ImGui::SetCursorScreenPos(ImVec2(at.x+pad,at.y));
}
// The top of the screen as floating pieces with the world between them: the menu at the left, sound and music at the
// right, and the status row's two pieces between those where the client is wide enough, else in a row of their own.
inline bool HasPieces(){return lookOn&&L().pieces;}
inline constexpr float TopMargin=8,TopGap=8,OneRowMin=1000;   // OneRowMin: before the UI scale; narrower = two rows
struct TopState{int menuFrame=-9,statusFrame=-9;float menuEnd=0,rightBegin=0,rowH=0;bool oneRow=false;};
inline TopState top;                      // PIN_RENDER
inline void Piece(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 if(hi.x<=lo.x)return;
 const float s=Scale(),w=ImMax(1.f,ImTrunc(s)),round=ImMin(10*ImMax(1.f,s),(hi.y-lo.y)*.3f);
 dl->PushClipRectFullScreen();
 Halo(dl,lo,hi,round,L().shadowSpread*.6f*s,L().shadowDrop*.4f*s,L().shadow,L().shadowA*.7f);
 dl->AddRectFilled(lo,hi,Col(L().bar?L().bar:P().raised),round);
 dl->AddRect(ImVec2(lo.x+w*.5f,lo.y+w*.5f),ImVec2(hi.x-w*.5f,hi.y-w*.5f),Col(L().winLine?L().winLine:L().line),round,0,w);
 dl->PopClipRect();
}
// Is there room for menu, status and switches side by side? s = the status row's scale; the menu keeps its size.
inline bool OneRow(float menuEnd,float rightBegin,float s){return rightBegin-menuEnd-2*TopGap>=OneRowMin*s;}
// What one word takes in the bar: BeginMenu leaves two gaps between two menus (it doubles ItemSpacing for them).
inline float MenuWidth(const char* word){return ImGui::CalcTextSize(word,nullptr,true).x+2*ImGui::GetStyle().ItemSpacing.x;}
inline float SwitchWidth(const char* word,bool first){return ImGui::CalcTextSize(word,nullptr,true).x+2*ImGui::GetStyle().FramePadding.x+(first?0:StripGap());}
// In place of BeginMainMenuBar: the same window without a background. menus / buttons = the sums of the two above. The mouse goes through to the world between the two pieces.
inline bool BeginMenuPieces(float menus,float buttons){
 auto* vp=(ImGuiViewportP*)ImGui::GetMainViewport();auto& next=GImGui->NextWindowData;const int now=ImGui::GetFrameCount();
 const float h=ImGui::GetFrameHeight(),s=Scale(),wide=vp->Size.x,pad=ImGui::GetStyle().WindowPadding.x;
 top.menuFrame=now;top.menuEnd=pad+menus-2;top.rightBegin=buttons>0?wide-TopMargin-buttons-8:wide-TopMargin;
 top.oneRow=top.statusFrame>=now-1&&OneRow(top.menuEnd,top.rightBegin,s);
 top.rowH=top.oneRow?ImMax(h,ImTrunc(30*s)):h;
 next.MenuBarOffsetMinVal=ImVec2(pad,TopMargin+ImTrunc((top.rowH-h)*.5f));
 ImGui::PushStyleColor(ImGuiCol_MenuBarBg,ImVec4(0,0,0,0));
 const bool open=ImGui::BeginViewportSideBar("##MainMenuBar",vp,ImGuiDir_Up,TopMargin+top.rowH+TopGap,
  ImGuiWindowFlags_NoScrollbar|ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_MenuBar|ImGuiWindowFlags_NoBackground);
 ImGui::PopStyleColor();next.MenuBarOffsetMinVal=ImVec2(0,0);
 if(!open){ImGui::End();return false;}
 ImGuiWindow* w=ImGui::GetCurrentWindow();const ImVec2 o=w->Pos;const float y0=o.y+TopMargin,y1=y0+top.rowH;
 Piece(w->DrawList,ImVec2(o.x+TopMargin,y0),ImVec2(o.x+top.menuEnd,y1));
 if(buttons>0)Piece(w->DrawList,ImVec2(o.x+top.rightBegin,y0),ImVec2(o.x+wide-TopMargin,y1));
 if(top.rightBegin>top.menuEnd)ImGui::SetWindowHitTestHole(w,ImVec2(o.x+top.menuEnd,o.y),ImVec2(top.rightBegin-top.menuEnd,w->Size.y));
 w->Flags&=~ImGuiWindowFlags_NoSavedSettings;   // as BeginMainMenuBar does; EndMainMenuBar puts it back
 ImGui::BeginMenuBar();return true;
}
// The switches at the right of the menu: two pixels lower than a full button at each side, so the piece shows around them.
inline constexpr float SwitchInset=4;
inline void BeginSwitches(){
 ImGuiWindow* w=ImGui::GetCurrentWindow();const ImVec2 pad=ImGui::GetStyle().FramePadding;
 const float h=ImGui::GetFrameHeight();
 ImGui::SetCursorScreenPos(ImVec2(w->Pos.x+top.rightBegin+4,w->Pos.y+TopMargin+ImTrunc((top.rowH-h)*.5f)+SwitchInset));
 w->DC.IsSameLine=false;w->DC.CurrLineTextBaseOffset=0;
 ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(pad.x,ImMax(0.f,pad.y-SwitchInset)));
 ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(StripGap(),0));inStrip=true;
}
// The same two in a menu bar across the whole screen: at its right end, four pixels clear of its edges.
inline constexpr float BarPad=10,BarMargin=8;
inline float BarGap(){return HasStrips()?3.f:6.f;}
// In a theme with its old look "on" has the dot that HUDs and Text have in the row below (there 2.5 and 11 at a smaller letter).
inline constexpr float SwitchDotR=3,SwitchDotW=13;
inline float SwitchDot(bool on){return on&&PartsOnly()?SwitchDotW:0;}
inline float BarSwitchWidth(const char* word,bool first,bool on=false){return ImGui::CalcTextSize(word,nullptr,true).x+2*BarPad+SwitchDot(on)+(first?0:BarGap());}
inline void BeginBarSwitches(float buttons){
 ImGuiWindow* w=ImGui::GetCurrentWindow();const float pad=HasStrips()?2.f:0.f;   // the menu bar keeps its size at every UI scale
 // Never over the menu words: in a very narrow window they begin right after them.
 ImGui::SetCursorScreenPos(ImVec2(ImMax(w->DC.CursorPos.x,w->Pos.x+w->Size.x-BarMargin-2*pad-buttons),w->Pos.y+SwitchInset));
 w->DC.IsSameLine=false;w->DC.CurrLineTextBaseOffset=0;
 ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(BarPad,ImMax(0.f,ImGui::GetStyle().FramePadding.y-SwitchInset)));
 ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(BarGap(),0));
 if(HasStrips())StripPlate(buttons,pad);
 inStrip=HasStrips();
}
inline void EndSwitches(){ImGui::PopStyleVar(2);inStrip=false;}
// Where the status row goes. It is submitted after the menu of the same frame.
struct TopPlace{float x,y,w,plateH;};
inline TopPlace StatusPlace(float wide,float s){
 const int now=ImGui::GetFrameCount();const bool menu=top.menuFrame==now;top.statusFrame=now;
 if(!menu)top.oneRow=false;
 if(top.oneRow)return{top.menuEnd+TopGap,TopMargin+(top.rowH-30*s)*.5f,top.rightBegin-top.menuEnd-2*TopGap,top.rowH};
 return{TopMargin,menu?TopMargin+top.rowH+TopGap:TopMargin,wide-2*TopMargin,30*s};
}
// The viewer puts everything at work area + status row (reserve). In one row the status takes no height of its own;
// in two rows it takes a gap more. Used once per frame by overlay_system.cpp, for last frame's rows.
inline float TopShift(float reserve){
 if(!HasPieces()||reserve<=0)return 0;
 if(top.oneRow)return -reserve;
 return top.menuFrame>=ImGui::GetFrameCount()-1?TopGap:TopMargin+TopGap;
}
// The login page (LoginMenu.hs draws it with plain shapes): the page with hearts, the picture in its frame, and the
// words on a card of their own to the right of it.
inline bool HasLogin(){return lookOn&&L().loginFrame;}
inline void Sparkle(ImDrawList* dl,ImVec2 c,float size,ImU32 col){
 for(int i=0;i<8;++i){const float a=i*IM_PI/4,r=size*(i&1?.10f:.5f);dl->PathLineTo(ImVec2(c.x+r*std::sin(a),c.y-r*std::cos(a)));}
 dl->PathFillConcave(col);
}
inline void LoginPage(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 const Look& l=L();Gradient(dl,lo,hi,l.pageTop,l.pageBot,0,0);
 const float sx=(hi.x-lo.x)/1920,sy=(hi.y-lo.y)/1080,s=ImMin(sx,sy);
 static constexpr float hearts[][3]={{120,246,54},{178,378,26},{84,617,32},{150,796,62},{1790,227,38},{1846,416,58},{1764,598,24},{1810,817,46},{620,1022,20},{1000,1008,26},{1300,1023,18}};
 static constexpr float stars[][3]={{196,170,22},{92,470,28},{190,690,20},{60,900,22},{1750,330,24},{1860,640,28},{1740,900,20}};
 for(const auto& h:hearts)Heart(dl,ImVec2(lo.x+h[0]*sx,lo.y+h[1]*sy),h[2]*s,Col(l.loginMark,.55f));
 for(const auto& h:stars)Sparkle(dl,ImVec2(lo.x+h[0]*sx,lo.y+h[1]*sy),h[2]*s,Col(0xFFFFFF,.9f));
}
inline float loginScale=1,loginCardH=0;   // PIN_RENDER: LoginMenu.hs' own scale, read from its shapes
inline constexpr float LoginShift=26,LoginGrow=14;
// lo, hi = the light plate behind the picture (9 units around it; the dark card around both is 28 units bigger).
inline void LoginPicture(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 if(loginCardH>hi.y-lo.y)loginScale=(loginCardH-(hi.y-lo.y))/38;
 const float s=loginScale,g=5*s,r=34*s;const Look& l=L();
 const ImVec2 a(lo.x-g,lo.y-g),b(hi.x+g,hi.y+g);
 Halo(dl,a,b,r,30*s,0,0xE86EAC,.45f);dl->AddRectFilled(a,b,Col(l.loginRim),r);
 const float w=1.5f*s;dl->AddRectFilled(ImVec2(a.x+w,a.y+w),ImVec2(b.x-w,b.y-w),Col(l.loginFrame),r-w);
 dl->AddRectFilled(ImVec2(lo.x+3*s,lo.y+3*s),ImVec2(hi.x-3*s,hi.y-3*s),Col(0xFFFFFF),r-8*s);
}
// Called just before the child with the words begins: moves it to the right and lays its card under it. A theme with
// cards but no login page of its own: the card stands a little outside the words, which stay where they are.
inline bool HasLoginCard(){return lookOn&&L().cardLine;}
inline void LoginCard(float w,float h){
 if(!HasLogin()){
  const ImVec2 at=ImGui::GetCursorScreenPos();const float out=ImMax(6.f,ImTrunc(h*.013f)),line=ImMax(1.f,ImTrunc(Scale()));auto* dl=ImGui::GetWindowDrawList();
  const ImVec2 lo(at.x-out,at.y-out),hi(at.x+w+out,at.y+h+out);
  dl->AddRectFilled(lo,hi,Col(P().well),out);dl->AddRect(ImVec2(lo.x+line*.5f,lo.y+line*.5f),ImVec2(hi.x-line*.5f,hi.y-line*.5f),Col(L().cardLine),out,0,line);return;
 }
 const float s=loginScale;const ImVec2 p=ImGui::GetCursorScreenPos(),at(p.x+LoginShift*s,p.y);auto* dl=ImGui::GetWindowDrawList();
 const ImVec2 lo(at.x-20*s,at.y-LoginGrow*s),hi(at.x+w+6*s,at.y+h+LoginGrow*s);
 Halo(dl,lo,hi,14*s,20*s,3*s,0xE86EAC,.30f);dl->AddRectFilled(lo,hi,Col(P().well),14*s);
 dl->AddRect(lo,hi,Col(L().cardLine),14*s,0,ImMax(1.f,ImTrunc(s)));ImGui::SetCursorScreenPos(at);
}
// The bar under a button that is picked or on: the two fills alone can be too close to tell apart.
inline ImVec4 PickedBarInk(){return Hex(Contrast(Hex(P().hint),Hex(P().selected))>=3?P().hint:P().text);}
inline void PickedBar(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 if(L().onTop)return;   // a raised button needs no bar
 const float s=ImMax(1.f,ImGui::GetStyle().FontScaleMain),in=ImMin(ImGui::GetStyle().FrameRounding+2*s,(hi.x-lo.x)*.25f);
 dl->AddRectFilled(ImVec2(lo.x+in,hi.y-4*s),ImVec2(hi.x-in,hi.y-2*s),ImGui::GetColorU32(PickedBarInk()),s);
}
}
