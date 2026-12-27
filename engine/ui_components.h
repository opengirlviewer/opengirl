#pragma once
// UI-PS2 shared primitives. PIN_RENDER; data/action decisions stay in Haskell.
#include "ui_pick_theme.h"
#include "ui_status_strip.h"
#include "ui_suite_kit.h"
#include "ui_shape_slider.h"
#include <string>
#include <cmath>
#include <atomic>
#include <climits>
#include <cstring>
#include <cstdio>
namespace UiKit {
enum Op { KitStyleBegin, KitStyleEnd, KitToolbarBegin, KitToolbarEnd, KitSearchField, KitTabsBegin, KitTabsEnd, KitTab, KitBodyBegin, KitBodyEnd, KitListBegin, KitListEnd, KitListHeading, KitDetailBegin, KitDetailEnd, KitRow, KitDetailIdentity, KitIdentityUsername, KitIdentityInitials, KitMetaLabel, KitMetaValue, KitButton, KitText, KitActionsBegin, KitFooterBegin, KitFooterEnd, KitFooterLabel, KitStatusBegin, KitStatusEnd, KitStatusText, KitStatusButton, KitStatusSeparator, KitChoiceBegin, KitChoiceItem, KitChoiceEnd, KitDisabledButton, KitHeaderMeta, KitPagerBegin, KitBroadcastBegin, KitBroadcastEnd, KitLevelMeter, KitBroadcastState, KitBroadcastBadgeBegin, KitBroadcastBadgeEnd, KitBroadcastSetupBegin, KitBroadcastSetupEnd, KitBroadcastMeta, KitBroadcastWindowSize, KitBroadcastSection, KitBroadcastPin, KitNavQuiet,
 // [SUITE] OpenSuite window (UITypes KitSuite*, same order; drawn by ui_suite_kit.h).
 KitSuiteBegin, KitSuiteEnd, KitSuitePlate, KitSuiteInk, KitSuiteInkPop, KitSuiteButton, KitSuiteTile, KitSuiteCardIcon,
 KitSuiteSwitch, KitSuiteMark, KitSuiteThemePicker, KitSuitePersona, KitSuiteCaption, KitSuiteToast, KitSuiteMore,
 // [SHAPE] a slider row of the window "My avatar" (ui_shape_slider.h).
 KitShapeSlider };
static_assert(int(KitShapeSlider)==66,"append-only wire order, = UITypes KitOp");
static_assert(int(KitSuiteBegin)==51&&int(KitSuiteMore)-int(KitSuiteBegin)+1==int(UiSuite::OpCount),
              "Suite ops: append-only wire order, = UITypes KitOp");
inline float statusHeight=30;
// The live dock band in screen px (below the menu and status rows, above the bottom bar),
// set by renderer_submit_ui every frame; empty before the band exists. The DJ window is
// placed and kept inside it (clampToBand).
inline ImRect workBand{};
// DJ v4: the ImGui frame in which the On Air phase label (the first KitBroadcastState
// inside KitBroadcastBegin..End) was really on screen: its window not collapsed or a
// hidden dock tab (SkipItems), the label inside the clip rect (not scrolled away) and
// not under another window. Haskell hides the duplicate LIVE badge only then.
// PIN_RENDER: written by renderer_submit_ui and read by renderer_broadcast_state_visible
// during the panel build, both on hs-render; atomic so no other reader can tear it.
inline std::atomic<int> broadcastStateFrame{INT_MIN};
// Selftest negative controls only; production never changes it.
enum class BroadcastPlant { None, ReachedIsVisible, NoCoverCheck, NoSectionSkipGuard,
 NestedScroll, BadgeWrapAtWindow, NoNavQuiet, OldMeterInks, BadgeTakesFocus,
 RegionNoWheel, ClampWhileMoving, NoClamp, BadgeOverTitle };
inline BroadcastPlant broadcastPlant=BroadcastPlant::None;
inline void broadcastStateReset(){broadcastStateFrame.store(INT_MIN,std::memory_order_relaxed);}
inline bool broadcastStateVisible(){
 if(!ImGui::GetCurrentContext())return false;
 const int seen=broadcastStateFrame.load(std::memory_order_relaxed);
 // Current or previous frame, whichever side of NewFrame the reader runs on.
 return seen!=INT_MIN&&seen>=ImGui::GetFrameCount()-1;
}
// A root window drawn above the label's window that overlaps it (display order and
// activity of the previous frame; ImGui's implicit Debug window is never active then).
// Popups, tooltips, background-less overlays and the badge itself never count.
inline bool broadcastCovered(ImGuiWindow* window,const ImRect& rect){
 const ImGuiContext& g=*ImGui::GetCurrentContext();
 const ImGuiWindow* root=window->RootWindowDockTree;
 for(int i=g.Windows.Size-1;i>=0;--i){
  const ImGuiWindow* w=g.Windows[i];
  if(w==root)return false;
  if(!w->WasActive||w->Hidden||w->RootWindowDockTree==root)continue;
  if(w->Flags&(ImGuiWindowFlags_ChildWindow|ImGuiWindowFlags_Popup|ImGuiWindowFlags_Tooltip|ImGuiWindowFlags_NoBackground))continue;
  if(std::strcmp(w->Name,"##dj_live")==0)continue;
  if(w->Rect().Overlaps(rect))return true;
 }
 return false;
}
inline void noteBroadcastState(){
 ImGuiWindow* window=ImGui::GetCurrentWindow();
 if(broadcastPlant!=BroadcastPlant::ReachedIsVisible){
  // SkipItems first: a skipped window submits no item, so the last item is stale.
  if(window->SkipItems||!ImGui::IsItemVisible())return;
  // A window can process items yet not render (just-focused hidden tab, first auto-fit frame).
  for(const ImGuiWindow* w=window;w;w=w->ParentWindow)if(w->Hidden)return;
  if(broadcastPlant!=BroadcastPlant::NoCoverCheck &&
     broadcastCovered(window,ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax())))return;
 }
 broadcastStateFrame.store(ImGui::GetFrameCount(),std::memory_order_relaxed);
}
inline float fitWidth(float wanted,float available){
 return ImMax(1.f,ImMin(wanted,ImMax(1.f,available)));
}
inline void wrapButton(float width){
 if(ImGui::GetContentRegionAvail().x<width &&
    ImGui::GetCursorPosX()>ImGui::GetCursorStartPos().x+1)ImGui::NewLine();
}
inline ImU32 color(ImGuiCol role){return ImGui::GetColorU32(role);}
inline void pushBare(){
 ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize,0.f);
 ImGui::PushStyleColor(ImGuiCol_ButtonHovered,UiPick::RowHover());ImGui::PushStyleColor(ImGuiCol_ButtonActive,UiPick::RowHover());
}
inline void popBare(){ImGui::PopStyleColor(2);ImGui::PopStyleVar();}
// Have the last `lines` rows of the list that begins at cmds[0] all the height of a line of words? A button with a plate (a web
// link) is taller. Rows further up do not matter: the list is measured from its end.
inline bool plainRows(const UICommand_C* cmds,uint32_t count,float lines){
 uint32_t end=0;int depth=0;
 for(;end<count;++end){
  if(cmds[end].type==UI_BEGIN_CHILD)++depth;else if(cmds[end].type==UI_END_CHILD&&--depth<=0)break;
 }
 float rows=0;
 for(uint32_t i=end;i-->1&&rows<lines;){
  const auto t=cmds[i].type;const bool words=t==UI_BUTTON&&cmds[i].f[0]==3;
  if(t==UI_COLOR_BUTTON||t==UI_COLOR_BUTTON_SIZED||(t==UI_BUTTON&&!words))return false;
  if((t==UI_TEXT||t==UI_COLOR_TEXT||words)&&cmds[i-1].type!=UI_SAME_LINE)++rows;   // the first item of a row; a wrapped one counts as one, on the safe side
 }
 return true;
}
inline ImVec4 secondaryInk(){
 return UiLook::InkHere(ImGui::GetStyleColorVec4(ImGuiCol_TextDisabled));
}
inline ImVec4 presenceInk(){return UiPick::theme==2&&!UiPick::lookOn?ImGui::GetStyleColorVec4(ImGuiCol_Text):UiLook::InkHere(UiPick::TextColor(ImVec4(.4f,.7f,1,1)));}
// Online full, offline a ring: two dark dots of this size look alike. A theme that keeps its look keeps its dots.
inline void presenceDot(ImDrawList* dl,ImVec2 c,float radius,bool online){
 const ImU32 ink=ImGui::ColorConvertFloat4ToU32(online?presenceInk():secondaryInk());const float line=radius*.36f;
 if(online||!UiPick::lookOn)dl->AddCircleFilled(c,radius,ink);else dl->AddCircle(c,radius-line*.5f,ink,0,line);
}
inline ImVec4 inputEdge(){
 const auto panel=ImGui::GetStyleColorVec4(ImGuiCol_WindowBg);
 const auto well=ImGui::GetStyleColorVec4(ImGuiCol_ChildBg);
 ImVec4 edge=secondaryInk();
 if(UiPick::Contrast(edge,panel)<3 || UiPick::Contrast(edge,well)<3)
   edge=ImGui::GetStyleColorVec4(ImGuiCol_Text);
 return edge;
}
// CSS comps size an em; stb sizes ascent-minus-descent. Read the actual font's
// public SFNT metrics so Segoe (2724/2048) and fallback fonts keep the same em.
inline float emScale(const ImFont* face){
 if(!face||face->Sources.empty())return 1;
 const auto* source=face->Sources[0];
 const auto* data=static_cast<const unsigned char*>(source->FontData);
 const size_t size=source->FontDataSize>0?size_t(source->FontDataSize):0;
 auto u16=[&](size_t at)->unsigned{return at+2<=size?(unsigned(data[at])<<8)|data[at+1]:0;};
 auto u32=[&](size_t at)->unsigned{return at+4<=size?(unsigned(data[at])<<24)|(unsigned(data[at+1])<<16)|(unsigned(data[at+2])<<8)|data[at+3]:0;};
 if(!data||size<12)return 1;
 size_t start=0;
 if(u32(0)==0x74746366){if(source->FontNo>=u32(8))return 1;start=u32(12+4*source->FontNo);}
 if(start+12>size)return 1;
 size_t head=0,hhea=0;
 const unsigned count=u16(start+4);
 if(count>256||start+12+16*count>size)return 1;
 for(unsigned i=0;i<count;++i){
  const size_t record=start+12+16*i;const unsigned tag=u32(record),off=u32(record+8);
  if(tag==0x68656164)head=off;else if(tag==0x68686561)hhea=off;
 }
 if(!head||!hhea||head+20>size||hhea+8>size)return 1;
 const float upm=float(u16(head+18));
 const int ascent=int16_t(u16(hhea+4)),descent=int16_t(u16(hhea+6));
 const float ratio=upm>0?float(ascent-descent)/upm:1;
 return ratio>=.5f&&ratio<=2.f?ratio:1;
}
inline float fontPixels(ImFont* face,float cssPixels){return cssPixels*emScale(face);}
inline ImVec2 broadcastWindowSize(const UICommand_C& c,ImFont* body){
 const float em=fontPixels(body,14.f)*ImClamp(c.f[1],.5f,3.f);
 ImVec2 size(ImMax(1.f,ImMin(40*em,ImMax(1.f,c.f[2])-2*em)),
             ImMax(1.f,ImMin(38*em,ImMax(1.f,c.f[3])-4*em)));
 // Never taller or wider than the band (the title-bar double-click restores THIS size).
 if(workBand.GetWidth()>=64&&workBand.GetHeight()>=64)size=ImMin(size,workBand.GetSize());
 return size;
}
inline void font(ImFont* face,float px){ImGui::PushFont(face,fontPixels(face,px));}
inline void clipped(ImDrawList* dl,ImFont* face,float px,ImVec2 at,float right,ImU32 ink,const std::string& text){
 if(right<=at.x)return;
 ImVec4 clip(at.x,at.y,right,at.y+px*1.5f);
 dl->AddText(face,fontPixels(face,px),at,ink,text.c_str(),nullptr,0,&clip);
}
inline ImVec4 broadcastNeutral(ImVec4 c){
 const float gray=.2126f*c.x+.7152f*c.y+.0722f*c.z;
 return ImVec4(gray*.94f+c.x*.06f,gray*.94f+c.y*.06f,gray*.94f+c.z*.06f,1);
}
inline ImVec4 broadcastInk(ImVec4 surface){
 const ImVec4 dark(.06f,.065f,.075f,1),light(.94f,.945f,.95f,1);
 return UiPick::Contrast(dark,surface)>UiPick::Contrast(light,surface)?dark:light;
}
inline ImVec4 broadcastStateInk(int state){
 const auto surface=ImGui::GetStyleColorVec4(ImGuiCol_ChildBg);
 ImVec4 bright=state==1?ImVec4(.35f,.92f,.53f,1):state==2?ImVec4(1,.35f,.28f,1):ImVec4(1,.76f,.35f,1);
 ImVec4 dark=state==1?ImVec4(.0f,.36f,.12f,1):state==2?ImVec4(.70f,.08f,.04f,1):ImVec4(.43f,.26f,.0f,1);
 if(state!=1&&state!=2&&state!=3)return ImGui::GetStyleColorVec4(ImGuiCol_Text);
 if(UiPick::Contrast(bright,surface)>=4.5f)return bright;
 // On a deeper surface (CottageGirl's lists) the same colour, a little darker, before it is given up for near-black.
 for(int n=0;n<12;++n,dark.x*=.96f,dark.y*=.96f,dark.z*=.96f)if(UiPick::Contrast(dark,surface)>=4.5f)return dark;
 return broadcastInk(surface);
}
inline void broadcastColors(){
 const ImVec4 plate=broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_WindowBg));
 ImVec4 field=broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_FrameBg));
 const ImVec4 button=broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_Button));
 const ImVec4 hovered=broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_ButtonHovered));
 const ImVec4 pressed=broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_ButtonActive));
 const ImVec4 picked=UiPick::lookOn?broadcastNeutral(UiPick::Hex(UiPick::P().selected)):button;   // rows and boxes hold body ink
 const ImVec4 under=UiPick::lookOn?broadcastNeutral(UiPick::RowHover()):hovered,down=UiPick::lookOn?picked:pressed;
 const ImVec4 ink=broadcastInk(plate);
 if(UiPick::Contrast(ink,field)<4.5f)field=plate;
 ImGui::PushStyleColor(ImGuiCol_ChildBg,plate);
 ImGui::PushStyleColor(ImGuiCol_FrameBg,field);
 ImGui::PushStyleColor(ImGuiCol_PopupBg,plate);
 ImGui::PushStyleColor(ImGuiCol_Text,ink);
 ImGui::PushStyleColor(ImGuiCol_TextDisabled,ink);
 ImGui::PushStyleColor(ImGuiCol_Button,button);
 ImGui::PushStyleColor(ImGuiCol_ButtonHovered,hovered);
 ImGui::PushStyleColor(ImGuiCol_ButtonActive,pressed);
 ImGui::PushStyleColor(ImGuiCol_Header,picked);
 ImGui::PushStyleColor(ImGuiCol_HeaderHovered,under);
 ImGui::PushStyleColor(ImGuiCol_HeaderActive,down);
 ImGui::PushStyleColor(ImGuiCol_SliderGrab,broadcastInk(field));
 ImGui::PushStyleColor(ImGuiCol_SliderGrabActive,broadcastInk(field));
 ImGui::PushStyleColor(ImGuiCol_CheckMark,broadcastInk(field));
 ImGui::PushStyleColor(ImGuiCol_Border,broadcastNeutral(ImGui::GetStyleColorVec4(ImGuiCol_Border)));
 ImGui::PushStyleColor(ImGuiCol_FrameBgHovered,under);
 ImGui::PushStyleColor(ImGuiCol_FrameBgActive,down);
 ImGui::PushStyleColor(ImGuiCol_WindowBg,plate);
 // A scrollbar he can see: a faint track, and a grab >= 3:1 on it (6a measured 1.3:1).
 const auto toward=[&](float t){return ImVec4(plate.x+(ink.x-plate.x)*t,plate.y+(ink.y-plate.y)*t,plate.z+(ink.z-plate.z)*t,1);};
 const ImVec4 track=toward(.08f);
 float t=.3f;while(t<1.f&&UiPick::Contrast(toward(t),track)<3.f)t+=.05f;
 ImGui::PushStyleColor(ImGuiCol_ScrollbarBg,track);
 ImGui::PushStyleColor(ImGuiCol_ScrollbarGrab,toward(ImMin(t,1.f)));
 ImGui::PushStyleColor(ImGuiCol_ScrollbarGrabHovered,toward(ImMin(t+.1f,1.f)));
 ImGui::PushStyleColor(ImGuiCol_ScrollbarGrabActive,toward(ImMin(t+.2f,1.f)));
}
inline constexpr int broadcastColorCount=22;
// DJ meters are greys + the theme accent (owner rule). The fill is the accent; the track
// leans from the plate away from the fill so the level reads against it, and its edge
// holds >= 3:1 against the plate so an empty meter still shows. Read inside broadcastColors.
struct MeterInks{ImVec4 track,edge,fill;};
inline ImVec4 mixInk(ImVec4 a,ImVec4 b,float t){return ImVec4(a.x+(b.x-a.x)*t,a.y+(b.y-a.y)*t,a.z+(b.z-a.z)*t,1);}
inline MeterInks broadcastMeterInks(){
 const ImVec4 plate=ImGui::GetStyleColorVec4(ImGuiCol_ChildBg),ink=ImGui::GetStyleColorVec4(ImGuiCol_Text);
 if(broadcastPlant==BroadcastPlant::OldMeterInks){
  const ImVec4 field=ImGui::GetStyleColorVec4(ImGuiCol_FrameBg);
  return {field,field,ImGui::GetStyleColorVec4(ImGuiCol_SliderGrab)};
 }
 MeterInks m;m.fill=UiPick::Hex(UiPick::P().accent);
 m.track=mixInk(plate,UiPick::Luma(m.fill)<UiPick::Luma(plate)?ImVec4(1,1,1,1):ImVec4(0,0,0,1),.5f);
 m.edge=ink;
 for(float t=.25f;t<1.f;t+=.05f){const ImVec4 e=mixInk(plate,ink,t);if(UiPick::Contrast(e,plate)>=3.f){m.edge=e;break;}}
 return m;
}
// The LIVE badge never takes focus when it appears: no keyboard-focus ring on its DJ
// button and no keystrokes taken from chat. A click still focuses it.
inline ImGuiWindowFlags badgeWindowFlags(){
 return ImGuiWindowFlags_NoDocking|ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoCollapse
  |ImGuiWindowFlags_NoScrollWithMouse
  |(broadcastPlant==BroadcastPlant::BadgeTakesFocus?ImGuiWindowFlags_None:ImGuiWindowFlags_NoFocusOnAppearing);
}
// The floating On Air window stays whole inside the band: its close X and right edge never
// leave the client, it never covers the status row or the bottom bar. Applied to the CURRENT
// window right after its Begin, on its first expanded frame this session (a position saved in
// imgui.ini is fixed too) and on the frame a move or resize of it ends. Never while it is
// being moved (a corner-wedge drop must land where the owner let go), never docked or
// collapsed. Returns true when it moved or resized the window.
inline bool clampToBand(const ImRect& band){
 if(band.GetWidth()<64||band.GetHeight()<64||broadcastPlant==BroadcastPlant::NoClamp)return false;
 ImGuiContext& g=*ImGui::GetCurrentContext();
 ImGuiWindow* w=ImGui::GetCurrentWindow();
 ImGuiStorage* store=ImGui::GetStateStorage();
 const ImGuiID seenId=ImGui::GetID("##band_seen"),busyId=ImGui::GetID("##band_busy");
 const ImGuiWindow* root=w->RootWindowDockTree;
 const bool moving=g.MovingWindow&&g.MovingWindow->RootWindowDockTree==root;
 const bool busy=moving||(g.ActiveId!=0&&g.ActiveIdWindow&&g.ActiveIdWindow->RootWindowDockTree==root);
 const bool wasBusy=store->GetBool(busyId,false);
 store->SetBool(busyId,busy);
 if(w->DockIsActive||w->Collapsed)return false;
 if(broadcastPlant!=BroadcastPlant::ClampWhileMoving){ // the plant clamps every frame, mid-move too
  if(busy)return false;
  if(store->GetBool(seenId,false)&&!wasBusy)return false;
 }
 store->SetBool(seenId,true);
 const ImVec2 size(ImMin(w->Size.x,band.GetWidth()),ImMin(w->Size.y,band.GetHeight()));
 const ImVec2 pos(ImClamp(w->Pos.x,band.Min.x,band.Max.x-size.x),ImClamp(w->Pos.y,band.Min.y,band.Max.y-size.y));
 const bool resize=size.x!=w->Size.x||size.y!=w->Size.y,move=pos.x!=w->Pos.x||pos.y!=w->Pos.y;
 if(resize)ImGui::SetWindowSize(size,ImGuiCond_Always);
 if(move)ImGui::SetWindowPos(pos,ImGuiCond_Always);
 return resize||move;
}
// S3 FLOATERS (lane-ALPHA 2026-11-04). Every titled floating window stays whole inside the band
// (below the menu and status rows, above the bottom bar) whatever place or size the layout file
// saved, and is never smaller than its declared minimum. Called in UI_BEGIN_WINDOW right before
// Begin, after the panel's own SetWindowPos / SetWindowSize commands, so these SetNext* calls are
// the last ones and win (PIN_RENDER).
// - The rect tested is the one Begin is about to give the window: last frame's rect with this
//   frame's pending SetNextWindowPos / Size folded in, under Begin's own condition test
//   (imgui.cpp:7940 / :7956, SetWindow*AllowFlags & cond, plus ImGuiCond_Appearing on the frame the
//   window (re)appears, :7812 / :7827), or the centre ImGui still holds from the window's hidden first
//   frame (CENTRE HELD BY IMGUI, below). A panel that pins its rect every frame is therefore clamped
//   every frame instead of flipping in and out of the band.
// - A rect already inside the band (1 px slack) is left alone: moves and resizes inside it stay free.
// - Never while the owner moves it (g.MovingWindow in its dock tree: set at the end of the press
//   frame, cleared in NewFrame on release, so a drop past an edge comes back on the release frame)
//   or resizes it (g.ActiveId is one of its resize grips or borders, GetWindowResizeCornerID /
//   GetWindowResizeBorderID, imgui.cpp:7161 / :7171; cleared inside Begin on release, so the clamp
//   runs the frame after).
// - Never docked in an ImGui node (the node owns the rect), never a window with no rect yet
//   (brand-new this frame: it is checked from its second frame).
// - A collapsed window keeps its full size; only its title bar is kept inside.
// - minSize (0 = no minimum on that axis) is capped to the band so it can never push the window
//   out again, and goes in as SetNextWindowSizeConstraints(min, FLT_MAX); a docked window ignores
//   it (imgui.cpp:7861).
// - S3 GUI review 1 (2026-11-05): a RESIZE released past the band is TRIMMED (the dragged edge stops
//   at the band, the other edge stays), not moved: a bottom-grip drag used to move the top edge up.
//   Trim only when the trimmed rect still meets the minimum (and ImGui's own WindowMinSize); else the
//   move below, as before. Drags (moves) are unchanged: a move past an edge still comes back whole.
// The one piece of state: which window's grip was active when it last skipped the clamp, and on
// which frame. It is safe as state because (a) ImGui has ONE ActiveId, so at most one window is
// being resized in a frame and one pair is enough; (b) it is written and read only here, inside
// UI_BEGIN_WINDOW on the render thread (PIN_RENDER), never from another thread; (c) it expires: it
// counts only within 2 frames of the grip frame (the grip clears ActiveId inside Begin on release, so
// the next frame's call is the first one that sees the release) and is cleared when used. It changes
// HOW an out-of-band rect comes back inside (trim vs move), never WHETHER it does.
inline ImGuiID floaterResizeId=0;
inline int floaterResizeFrame=-1;
inline void floaterBeforeBegin(const char* name,const ImRect& band,bool haveMin,ImVec2 minSize){
 const bool bandOk=band.GetWidth()>=64&&band.GetHeight()>=64;
 if(haveMin){
  if(bandOk)minSize=ImMin(minSize,band.GetSize());
  ImGui::SetNextWindowSizeConstraints(minSize,ImVec2(FLT_MAX,FLT_MAX));
 }
 if(!bandOk)return;
 ImGuiContext& g=*ImGui::GetCurrentContext();
 ImGuiWindow* w=ImGui::FindWindowByName(name);
 if(!w||w->DockIsActive)return;
 if(g.MovingWindow&&g.MovingWindow->RootWindowDockTree==w->RootWindowDockTree)return;
 if(g.ActiveId!=0){
  bool grip=false;
  for(int n=0;n<4&&!grip;++n)grip=g.ActiveId==ImGui::GetWindowResizeCornerID(w,n);
  for(int d=0;d<4&&!grip;++d)grip=g.ActiveId==ImGui::GetWindowResizeBorderID(w,(ImGuiDir)d);
  if(grip){floaterResizeId=w->ID;floaterResizeFrame=ImGui::GetFrameCount();return;}
 }
 const bool justResized=floaterResizeId==w->ID&&floaterResizeFrame>=ImGui::GetFrameCount()-2;
 if(justResized)floaterResizeId=0;
 const ImGuiNextWindowData& next=g.NextWindowData;
 const ImGuiCond appearing=w->LastFrameActive<ImGui::GetFrameCount()-1?ImGuiCond_Appearing:0;
 ImVec2 size=w->SizeFull;
 if((next.HasFlags&ImGuiNextWindowDataFlags_HasSize)&&((w->SetWindowSizeAllowFlags|appearing)&next.SizeCond)){
  if(next.SizeVal.x>0)size.x=next.SizeVal.x;
  if(next.SizeVal.y>0)size.y=next.SizeVal.y;
 }
 if(haveMin)size=ImMax(size,minSize);
 ImVec2 pos=w->Pos;
 // CENTRE HELD BY IMGUI (lane-DEVTOOLS 2026-12-04). A window placed by a pivot (CenterWindowOnAppearance:
 // SetNextWindowPos(centre, Appearing, 0.5)) whose first frame auto-sizes is hidden on that frame, so
 // ImGui keeps the centre in SetWindowPosVal / Pivot (imgui.cpp:7945) and applies it in THIS frame's
 // Begin (:8203, once HiddenFramesCannotSkipItems reaches 0). That is the rect Begin is about to give
 // the window, so test it instead of the default first rect (viewport + 60,60). Testing the default put
 // the notification modal (SetWindowSize 350 0) at the band's top-left whenever the band top sat below
 // y 60, and the clamp's SetNextWindowPos(Always) wiped the held centre for good. One frame only: Begin
 // clears the held value when it lands, so later moves and resizes are untouched.
 if(w->SetWindowPosVal.x!=FLT_MAX&&w->HiddenFramesCannotSkipItems<=1)
  pos=ImVec2(w->SetWindowPosVal.x-size.x*w->SetWindowPosPivot.x,w->SetWindowPosVal.y-size.y*w->SetWindowPosPivot.y);
 if((next.HasFlags&ImGuiNextWindowDataFlags_HasPos)&&((w->SetWindowPosAllowFlags|appearing)&next.PosCond))
  pos=ImVec2(next.PosVal.x-size.x*next.PosPivotVal.x,next.PosVal.y-size.y*next.PosPivotVal.y);
 const ImVec2 extent=w->Collapsed?ImVec2(size.x,w->TitleBarHeight):size;
 ImRect slack=band;slack.Expand(1.f);
 if(slack.Contains(ImRect(pos.x,pos.y,pos.x+extent.x,pos.y+extent.y)))return;
 if(justResized&&!w->Collapsed){
  ImRect r(pos.x,pos.y,pos.x+size.x,pos.y+size.y);
  r.ClipWithFull(band);
  const ImVec2 rs=r.GetSize(),lo=ImMax(haveMin?minSize:ImVec2(0,0),g.Style.WindowMinSize);
  if(rs.x>=lo.x&&rs.y>=lo.y){
   ImGui::SetNextWindowPos(r.Min,ImGuiCond_Always);
   if(rs.x!=size.x||rs.y!=size.y)ImGui::SetNextWindowSize(rs,ImGuiCond_Always);
   return;
  }
 }
 const ImVec2 fit=w->Collapsed?size:ImMin(size,band.GetSize());
 const ImVec2 box=w->Collapsed?extent:fit;
 pos.x=ImClamp(pos.x,band.Min.x,ImMax(band.Min.x,band.Max.x-box.x));
 pos.y=ImClamp(pos.y,band.Min.y,ImMax(band.Min.y,band.Max.y-box.y));
 ImGui::SetNextWindowPos(pos,ImGuiCond_Always);
 if(fit.x!=size.x||fit.y!=size.y)ImGui::SetNextWindowSize(fit,ImGuiCond_Always);
}
// The collapsed floating On Air window's title bar this frame: empty when On Air is expanded,
// docked, hidden or not drawn. renderer_submit_ui resets it every frame; noteOnAirTitle sets it
// right after the On Air Begin, before the badge (emitted after the DJ panel) is placed.
inline ImRect onAirCollapsedTitle{};
inline void noteOnAirTitle(){
 ImGuiWindow* w=ImGui::GetCurrentWindow();
 onAirCollapsedTitle=w->Collapsed&&!w->DockIsActive?w->TitleBarRect():ImRect();
}
// The LIVE badge never covers the collapsed On Air title bar (its arrow, title and close X):
// where its top-right place would overlap the bar it hangs just below it, or just above it
// when below would leave the client. Anything else keeps the place it was given.
inline ImVec2 badgeClearOfOnAir(ImVec2 pos,const ImVec2& size,const ImVec2& viewport){
 const ImRect bar=onAirCollapsedTitle;
 if(broadcastPlant==BroadcastPlant::BadgeOverTitle||bar.GetWidth()<=0||bar.GetHeight()<=0)return pos;
 if(!bar.Overlaps(ImRect(pos.x,pos.y,pos.x+size.x,pos.y+size.y)))return pos;
 const float gap=ImMax(2.f,ImFloor(bar.GetHeight()*.1f));
 pos.y=bar.Max.y+gap;
 if(pos.y+size.y>viewport.y)pos.y=ImMax(0.f,bar.Min.y-gap-size.y);
 return pos;
}

struct Context {
 float s=1, bodyW=0, bodyH=0, listW=0, footerY=0;
 bool active=false,status=false,stacked=false,firstTab=true,firstStatus=true;
 bool modernStatus=false; StatusStrip strip;
 // [SUITE] the renderer joins a Suite op's head + UI_TEXT_CONT slices into suiteBeg..suiteEnd before dispatch
 // (null = draw the command's own slot).
 UiSuite::Kit suite; const char* suiteBeg=nullptr; const char* suiteEnd=nullptr;
 UiShape::Row shapeRow; // [SHAPE] where the last row was drawn (selftest)
 StatusLayout statusLayout; unsigned statusIndex=0; bool lastStatusVisible=true;
 // The row as floating pieces (set by the renderer from UiLook::HasPieces; the selftests keep the plain bar).
 bool pieces=false; UiLook::TopPlace place{}; StatusPieces plates;
 // The pre-10-25 status layout + region draw (selftest NEGCTL / before-after desk report only).
 bool legacyStatus=false;
 void planStatus(const UICommand_C* commands,uint32_t count){
  strip.legacy=legacyStatus;
  std::array<StatusMeasure,StatusCapacity> measures{};unsigned n=0,split=0;float width=0;strip.pieces=pieces;
  for(uint32_t i=0;i<count;++i){
   const auto& c=commands[i];if(c.type==UI_SET_WINDOW_SIZE)width=c.f[0];
   if(c.type==UI_END_WINDOW)break;
   if(c.type!=UI_COMPONENT)continue;
   const Op op=Op(int(c.f[0]));if(op!=KitStatusText&&op!=KitStatusButton&&op!=KitStatusSeparator)continue;
   if(op==KitStatusSeparator&&c.f[1]>0)continue;
   if(n==StatusCapacity)break;
   StatusMeasure m;const int role=int(c.f[1]);std::string text=c.text;
   if(op==KitStatusText){
    m.width=strip.textWidth(c.text,role);m.priority=30;
    if(role==1)m.priority=1;
    if(role==2){m.priority=90;m.minimum=60*s;}
    if(role==6)m.priority=3;
    if(role==7)m.priority=2;
    if(role==4)m.priority=8;
    if(role==5)m.priority=9;
    if(text.find("SLT")!=std::string::npos)m.priority=7;
    if(role==3){
     m.metric=true;
     const auto unit=text.substr(text.find('\t')+1);
     m.priority=unit=="nearby"?4:unit=="obj"?5:unit=="sim"?6:40;
     if(unit=="m"){m.priority=50;m.group=1;}
    }
    if(text=="DD"){m.priority=50;m.group=1;m.metric=true;}
   }else if(op==KitStatusButton){
    m.width=strip.buttonWidth(c.text,c.f[1]>.5f,int(c.f[2]),int(c.f[3]));
    m.priority=c.id==7058?100:c.id==7059?80:c.id==7023?70:c.id==7012?60:20;
    if(c.id==7013||c.id==7014){m.group=1;m.priority=50;m.metric=true;}
    // G1 (12-13): the "Add landmark here" bookmark icon sits beside the region name and stays
    // with it on a narrow bar: it drops after music/IM, before alerts and the region itself.
    if(c.id==7015)m.priority=75;
    m.menu=c.id==7058;
    if(c.id!=7015&&!split)split=n;
   }else{m.width=0;} // single-row spacing replaces decorative separators
   if(pieces){   // the brand is on the login already; place, coordinates, money and time outlast the counts
    if(m.group&&!split)split=n;
    if(op==KitStatusText&&role==1)m.width=0;
    if(op==KitStatusText&&role==6)m.priority=7;
    if(op==KitStatusText&&role==3&&text.find("obj")!=std::string::npos)m.priority=3;
    if(op==KitStatusButton&&c.id==7016)m.priority=3;
   }
   measures[n++]=m;
  }
  if(pieces){place=UiLook::StatusPlace(width,s);if(!split)split=n;}
  statusLayout=layoutStatus(pieces?place.w-28*s:width,s,measures.data(),n,legacyStatus);statusIndex=0;
  if(pieces)plates=splitStatus(statusLayout,measures.data(),split,place.w,s,width*.5f-place.x);
 }
 // Between Begin and the first item of the row: its plates, and the way to the world between them.
 void drawPieces(){
  ImGuiWindow* w=ImGui::GetCurrentWindow();const float mid=w->Pos.y+15*s,h=place.plateH*.5f;
  for(int i=0;i<2;++i)UiLook::Piece(w->DrawList,ImVec2(w->Pos.x+plates.lo[i],mid-h),ImVec2(w->Pos.x+plates.hi[i],mid+h));
  const float a=plates.hi[0],b=plates.hi[1]>plates.lo[1]?plates.lo[1]:place.w;
  // One hole per window: the wider of the two gaps.
  if(plates.lo[0]>b-a)ImGui::SetWindowHitTestHole(w,w->Pos,ImVec2(plates.lo[0],w->Size.y));
  else if(b>a)ImGui::SetWindowHitTestHole(w,ImVec2(w->Pos.x+a,w->Pos.y),ImVec2(b-a,w->Size.y));
 }
 bool placeStatus(){
  if(statusIndex>=statusLayout.count){lastStatusVisible=false;return false;}
  const auto p=statusLayout.items[statusIndex++];lastStatusVisible=p.visible;
  if(!p.visible)return false;
  const ImVec2 pos=ImGui::GetWindowPos();
  strip.forced=true;strip.forcedBox=ImRect(ImVec2(pos.x+p.x,pos.y+2*s),ImVec2(pos.x+p.x+p.width,pos.y+28*s));
  return true;
 }
 ImVec2 bodyPos{},rowMin{},rowMax{};
 std::string name,user,meta;
 uint32_t rowId=0;
 bool rowSelected=false,rowOnline=false,rowKnown=false,detail=false,choiceOpen=false;
 bool broadcastBody=false,broadcastStateSeen=false;
 // DJ body: ONE scroll region (##broadcast_setup). It opens at the body start (None),
 // after the top row (Row) or after the full status block (Full); Legacy = the old
 // scrolling body + 8-em nested region, kept only for the selftest NEGCTL.
 enum PinMode{PinUndecided,PinNone,PinRow,PinFull,PinLegacy};
 PinMode pinMode=PinUndecided;
 ImGuiStorage* pinStore=nullptr;ImGuiID pinWidthId=0,pinEmId=0,pinRowId=0,pinRestId=0;
 float bodyStartY=0,restStartY=0;
 bool broadcastFault=false,broadcastBadge=false,badgeRowSeen=false;
 ImGuiWindow* broadcastRegion=nullptr;
 void openRegion(){
  ImGui::BeginChild("##broadcast_setup",ImVec2(0,ImMax(1.f,ImGui::GetContentRegionAvail().y)),0,
   broadcastPlant==BroadcastPlant::RegionNoWheel?ImGuiWindowFlags_NoScrollWithMouse:ImGuiWindowFlags_None);
  broadcastRegion=ImGui::GetCurrentWindow();
 }
 int styleVars=0;
 void begin(float scale,ImFont* body){
  active=true;s=ImClamp(scale,.5f,3.f);
  auto push=[&](ImGuiStyleVar v,float n){ImGui::PushStyleVar(v,n);++styleVars;};
  auto vec=[&](ImGuiStyleVar v,ImVec2 n){ImGui::PushStyleVar(v,n);++styleVars;};
  vec(ImGuiStyleVar_WindowPadding,ImVec2(20*s,2*s));
  vec(ImGuiStyleVar_FramePadding,ImVec2(12*s,10*s));
  vec(ImGuiStyleVar_ItemSpacing,ImVec2(10*s,8*s));
  vec(ImGuiStyleVar_ItemInnerSpacing,ImVec2(8*s,4*s));
  push(ImGuiStyleVar_WindowRounding,(UiPick::theme==0?14:10)*s);
  push(ImGuiStyleVar_ChildRounding,(UiPick::theme==0?12:8)*s);
  push(ImGuiStyleVar_FrameRounding,(UiPick::theme==0?20:UiPick::theme==2?7:8)*s);
  push(ImGuiStyleVar_ScrollbarSize,6*s);
  push(ImGuiStyleVar_ScrollbarRounding,3*s);
  if(UiPick::lookOn)push(ImGuiStyleVar_ScrollbarPadding,1*s);   // the bar itself was two pixels wide
  push(ImGuiStyleVar_ChildBorderSize,0);
  font(body,14);
 }
 void end(){ImGui::PopFont();ImGui::PopStyleVar(styleVars);styleVars=0;active=false;status=false;}
 void flatChild(const char* label,ImVec2 size,ImGuiWindowFlags flags=0,ImGuiChildFlags childFlags=0){
  ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(0,0));
  ImGui::BeginChild(label,size,ImGuiChildFlags_AlwaysUseWindowPadding|childFlags,flags|ImGuiWindowFlags_NoBackground);
  ImGui::PopStyleVar();
 }
 void pane(const char* label,ImVec2 size,float padding,ImGuiChildFlags childFlags=0){
  ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(padding*s,padding*s));
  // d7 surfaces/materials remain authoritative; no generic white replacement.
  ImGui::PushStyleVar(ImGuiStyleVar_ChildBorderSize,1*s);
  ImGui::BeginChild(label,size,ImGuiChildFlags_AlwaysUseWindowPadding|ImGuiChildFlags_Borders|childFlags);
  ImGui::PopStyleVar(2);
 }
 uint32_t splitId=0;float detailW=0;
 void bodyBegin(uint32_t split=0,float detailWant=0){
  footerY=ImGui::GetWindowHeight()-54*s;
  const float h=ImMax(1.f,footerY-ImGui::GetCursorPosY());
  stacked=ImGui::GetContentRegionAvail().x<760*s;
  // Narrow/high-scale mode is one scrollable page, not an undersized outer
  // child trapping a minimum-height list above an invisible details pane.
  flatChild("##kit_body",ImVec2(0,stacked?0:h),0,
    stacked?(ImGuiChildFlags_AutoResizeY|ImGuiChildFlags_AlwaysAutoResize):0);
  bodyW=ImGui::GetContentRegionAvail().x;bodyH=h;bodyPos=ImGui::GetCursorPos();
  listW=stacked?bodyW:bodyW-350*s;detailW=336*s;
  // G4 (owner 12-13): KitBodyBegin id = a list|detail splitter id (0 = none, the fixed layout above),
  // f[1] = the DETAIL width in scale-1 px. The list takes the rest, so the bar always stays inside
  // the body; the 14 px gutter is unchanged (4 + 6 px bar + 4). Stacked mode has no bar.
  splitId=stacked?0:split;
  if(splitId){
   detailW=ImClamp((detailWant>0?detailWant:336)*s,200*s,ImMax(200*s,bodyW-14*s-200*s));
   listW=bodyW-14*s-detailW;
  }
 }
 void listBegin(){
  pane("##kit_results",ImVec2(listW,stacked?180*s:bodyH),0);
 }
 // The splitter reports EVT_SPLITTER_DRAGGED with f[0] = MouseDelta.x / scale (scale-1 px), so the
 // Haskell side keeps one unit at every UI scale. PIN_RENDER (ImGui on hs-render).
 void detailBegin(UIEvent_C* out,uint32_t& n,uint32_t cap){
  if(!stacked&&splitId){
   ImGui::SameLine(0,4*s);
   ImGui::PushID(int(splitId));ImGui::InvisibleButton("##kit_split",ImVec2(6*s,bodyH));ImGui::PopID();
   const bool hot=ImGui::IsItemHovered()||ImGui::IsItemActive();
   const ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();const float mid=(lo.x+hi.x)*.5f;
   ImGui::GetWindowDrawList()->AddLine(ImVec2(mid,lo.y+8*s),ImVec2(mid,hi.y-8*s),
     color(hot?ImGuiCol_SeparatorHovered:ImGuiCol_Separator),(hot?2.f:1.f)*s);
   if(hot)ImGui::SetMouseCursor(ImGuiMouseCursor_ResizeEW);
   if(ImGui::IsItemActive()&&n<cap){
    const float dx=ImGui::GetIO().MouseDelta.x;
    if(dx!=0){out[n]={};out[n].type=EVT_SPLITTER_DRAGGED;out[n].id=splitId;out[n].f[0]=dx/s;n++;}
   }
   ImGui::SameLine(0,4*s);
  }else if(!stacked)ImGui::SameLine(0,14*s);
  pane("##kit_details",ImVec2(stacked?0:detailW,stacked?0:bodyH),22,
    stacked?(ImGuiChildFlags_AutoResizeY|ImGuiChildFlags_AlwaysAutoResize):0);
 }
 void identity(ImFont* body,ImFont* bold,const char* initials,
               UIEvent_C* out,uint32_t& n,uint32_t cap){
  const float rowH=(detail?72:UiPick::theme==2?46:50)*s;
  const ImVec2 at=ImGui::GetCursorScreenPos();
  const float w=ImGui::GetContentRegionAvail().x;
  const float disc=(detail?64:32)*s;
  auto* dl=ImGui::GetWindowDrawList();
  bool hit=false;
  if(!detail){
   ImGui::PushID(int(rowId));
   ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(0,0));
   ImGui::PushStyleColor(ImGuiCol_Header,ImVec4(0,0,0,0));
   ImGui::PushStyleColor(ImGuiCol_HeaderHovered,ImVec4(0,0,0,0));
   ImGui::PushStyleColor(ImGuiCol_HeaderActive,ImVec4(0,0,0,0));
   hit=ImGui::Selectable("##person",rowSelected,ImGuiSelectableFlags_None,ImVec2(w,rowH));
   const bool hovered=ImGui::IsItemHovered();
   ImGui::PopStyleColor(3);ImGui::PopStyleVar();ImGui::PopID();
   if(rowSelected||hovered){
    const float inset=UiPick::theme==0?8*s:0;
    const ImVec2 lo(at.x+inset,at.y),hi(at.x+w-inset,at.y+rowH);
    const ImU32 fill=color(rowSelected?ImGuiCol_Header:ImGuiCol_HeaderHovered);
    dl->AddRectFilled(lo,hi,fill,UiPick::theme==0?8*s:0);
    if(UiPick::theme==1)UiPick::Paint(dl,lo,hi,fill,0,false,false);
   }
   if(rowSelected && UiPick::theme!=0)
    dl->AddRectFilled(ImVec2(at.x,at.y+9*s),ImVec2(at.x+3*s,at.y+rowH-9*s),color(ImGuiCol_TextLink),2*s);
  }else ImGui::Dummy(ImVec2(w,rowH));
  const ImVec2 center(at.x+(detail?32:32)*s,at.y+rowH*.5f);
  // The new looks give a button the colour of the card it stands on; the disc takes the page's.
  const auto plate=UiPick::lookOn?UiPick::Hex(UiPick::L().pageTop):ImGui::GetStyleColorVec4(ImGuiCol_Button);
  dl->AddCircleFilled(center,disc*.5f,ImGui::ColorConvertFloat4ToU32(plate));
  const float initialPx=fontPixels(bold,(detail?21:11.5f)*s);
  const ImVec2 ts=bold->CalcTextSizeA(initialPx,FLT_MAX,0,initials);
  dl->AddText(bold,initialPx,ImVec2(center.x-ts.x*.5f,center.y-ts.y*.5f),ImGui::ColorConvertFloat4ToU32(UiPick::Ink(plate)),initials);
  const float nameX=at.x+(detail?80:60)*s;
  const float statusW=detail?0:ImMin(150*s,w*.25f);
  const float right=at.x+w-statusW-(detail?0:24)*s;
  clipped(dl,(detail||rowSelected)?bold:body,(detail?19:14)*s,ImVec2(nameX,at.y+(detail?13:10)*s),right,color(ImGuiCol_Text),name);
  clipped(dl,body,(detail?13:12)*s,ImVec2(nameX,at.y+(detail?39:28)*s),right,ImGui::ColorConvertFloat4ToU32(secondaryInk()),user);
  if(detail && rowKnown){
   dl->AddCircleFilled(ImVec2(center.x+25*s,center.y+25*s),8*s,color(ImGuiCol_WindowBg));
   presenceDot(dl,ImVec2(center.x+25*s,center.y+25*s),6.5f*s,rowOnline);
  }else if(!detail && rowKnown && statusW>=72*s){
   const float x=at.x+w-16*s-statusW;
   presenceDot(dl,ImVec2(x+4*s,center.y),4*s,rowOnline);
   clipped(dl,body,13*s,ImVec2(x+16*s,center.y-7*s),at.x+w-8*s,ImGui::ColorConvertFloat4ToU32(secondaryInk()),rowOnline?"Online":"Offline");
  }
  if(!detail&&GImGui->NavId==ImGui::GetItemID())
   ImGui::RenderNavCursor(ImRect(at,ImVec2(at.x+w,at.y+rowH)),ImGui::GetItemID());
  if(ImGui::IsItemHovered())ImGui::SetTooltip("%s\n%s",name.c_str(),user.c_str());
  if(hit&&n<cap){out[n]={};out[n].type=EVT_BUTTON_CLICKED;out[n++].id=rowId;}
 }
 bool button(const UICommand_C& c,ImFont* bold){
  const int role=int(c.f[1]);float w=c.f[2],h=c.f[3];
  float avail=ImGui::GetContentRegionAvail().x;
  const float want=w>0?w*s:ImGui::CalcTextSize(c.text).x+24*s;
  if(w>=0 && want>avail && ImGui::GetCursorPosX()>ImGui::GetCurrentWindow()->WindowPadding.x+1){
   ImGui::NewLine();avail=ImGui::GetContentRegionAvail().x;
  }
  w=w<0?(w==-.5f?(avail-8*s)*.5f:avail):w>0?fitWidth(w*s,avail):0;
  if(h<=0)h=36;
  const bool plain=role>=2;
  ImVec4 plate=ImGui::GetStyleColorVec4(ImGuiCol_Button);
  ImVec4 ink=ImGui::GetStyleColorVec4(ImGuiCol_Text);
  if(role==0){
   plate=UiPick::theme==2&&!UiPick::lookOn?ImGui::GetStyleColorVec4(ImGuiCol_Button):UiPick::Hex(UiPick::P().button);
   ink=UiPick::theme==2&&!UiPick::lookOn?ink:UiPick::Ink(plate);
  }else if(role==1)ink=UiPick::theme==2&&!UiPick::lookOn?ink:UiPick::Ink(plate);
  else if(role==2)ink=ImGui::GetStyleColorVec4(ImGuiCol_TextLink);
  else ink=UiPick::TextColor(ImVec4(1,.2f,.2f,1));
  if(plain){plate.w=0;ink=UiLook::InkHere(ink);}   // words without a plate stand on the window itself
  ImGui::PushStyleColor(ImGuiCol_Button,plate);
  ImGui::PushStyleColor(ImGuiCol_Text,ink);
  ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(plain?2*s:(w>0&&w<40*s?4*s:12*s),6*s));
  if(role==0)font(bold,14);
  const bool bare=plain&&UiPick::lookOn;   // words without a plate: no box around them, a light fill under the mouse
  if(bare)pushBare();
  ImGui::PushID(int(c.id));const bool hit=ImGui::Button(c.text,ImVec2(w,h*s));ImGui::PopID();
  if(bare)popBare();
  if(role==0)ImGui::PopFont();
  ImGui::PopStyleVar();ImGui::PopStyleColor(2);return hit;
 }
 void statusItem(float w){
  if(firstStatus){firstStatus=false;return;}
  if(ImGui::GetItemRectMax().x+10*s+w<=
       ImGui::GetWindowPos().x+ImGui::GetWindowWidth()-ImGui::GetCurrentWindow()->WindowPadding.x)
   ImGui::SameLine(0,10*s);
 }
 // Measure the existing native command values/fonts, not an estimated CSS width.
 float statusSpanWidth(const UICommand_C* tail,uint32_t count,float gap,bool stopAtEnd){
  float width=0;bool first=true;
  for(uint32_t i=0;tail&&i<count;++i){
   const auto& c=tail[i];if(c.type==UI_END_WINDOW)break;
   if(c.type!=UI_COMPONENT)continue;
   const Op op=Op(int(c.f[0]));float wanted=0;
   if(op==KitStatusSeparator&&c.f[1]>0){
    const int directive=int(c.f[1]);
    if(directive==2){if(stopAtEnd)break;gap=3;}
    else if(directive==1)gap=c.f[2];
    continue;
   }
   if(op==KitStatusText)wanted=strip.textWidth(c.text,int(c.f[1]));
   else if(op==KitStatusButton)wanted=strip.buttonWidth(c.text,c.f[1]>.5f,int(c.f[2]),int(c.f[3]));
   else if(op==KitStatusSeparator)wanted=21*s;
   else continue;
   width+=(first?0:gap*s)+wanted;first=false;
  }
  return width;
 }
 void dispatch(const UICommand_C& c,ImFont* body,ImFont* bold,char* input,
               char* last,UIEvent_C* out,uint32_t& n,uint32_t cap,
               const UICommand_C* tail=nullptr,uint32_t tailCount=0){
  const Op op=Op(int(c.f[0]));
  auto event=[&](uint32_t type=EVT_BUTTON_CLICKED){if(n<cap){out[n]={};out[n].type=type;out[n++].id=c.id;}};
  switch(op){
   case KitSuiteBegin:case KitSuiteEnd:case KitSuitePlate:case KitSuiteInk:case KitSuiteInkPop:case KitSuiteButton:
   case KitSuiteTile:case KitSuiteCardIcon:case KitSuiteSwitch:case KitSuiteMark:case KitSuiteThemePicker:
   case KitSuitePersona:case KitSuiteCaption:case KitSuiteToast:case KitSuiteMore:{
    if(op==KitSuiteBegin){suite.bodyEm=emScale(body);suite.boldEm=emScale(bold);}
    const char* tb=suiteBeg?suiteBeg:c.text;
    const char* te=suiteBeg?suiteEnd:UiSuite::SlotEnd(c.text,sizeof(c.text));
    suite.dispatch(int(op)-int(KitSuiteBegin),c,tb,te,body,bold,out,n,cap);
    break;}
   case KitShapeSlider:{
    if(int(c.f[3])&UiShape::Hold){ // a button that tells when it is held and when no longer
     UICommand_C look=c;look.f[1]=1;look.f[3]=32;button(look,bold);
     const bool held=ImGui::IsItemActive();
     if(held!=(c.f[1]>.5f)&&n<cap){event(EVT_SLIDER_CHANGED);out[n-1].f[0]=held?1.f:0.f;}
     break;
    }
    const char* tb=suiteBeg?suiteBeg:c.text;
    const char* te=suiteBeg?suiteEnd:UiSuite::SlotEnd(c.text,sizeof(c.text));
    shapeRow=UiShape::row(c,tb,te,s,{body,bold,emScale(body),emScale(bold)},out,n,cap);
    break;}
   case KitBroadcastBegin:{
    begin(c.f[1],body);
    broadcastColors();
    // DJ scrollbar: a 6*s grab (6a: 2 px), popped with the rest by end().
    ImGui::PushStyleVar(ImGuiStyleVar_ScrollbarSize,8*s);ImGui::PushStyleVar(ImGuiStyleVar_ScrollbarPadding,1*s);styleVars+=2;
    // ONE scroll region: the body itself never scrolls (a scrolling body under a scrolling
    // setup split the wheel and carried the phase label away at 2x). The status block is
    // pinned when it fits beside an 8-em region, else only its top row (KitBroadcastPin).
    const bool legacy=broadcastPlant==BroadcastPlant::NestedScroll;
    ImGui::BeginChild("##dj_body",ImVec2(0,0),ImGuiChildFlags_AlwaysUseWindowPadding,
      legacy?ImGuiWindowFlags_None:ImGuiWindowFlags_NoScrollbar|ImGuiWindowFlags_NoScrollWithMouse);
    broadcastBody=true;broadcastStateSeen=false;broadcastFault=false;broadcastRegion=nullptr;
    pinStore=ImGui::GetStateStorage();
    pinWidthId=ImGui::GetID("##pin_width");pinEmId=ImGui::GetID("##pin_em");
    pinRowId=ImGui::GetID("##pin_row");pinRestId=ImGui::GetID("##pin_rest");
    // Heights are remembered per body width and font size; a change measures afresh.
    const float width=ImGui::GetContentRegionAvail().x,em=ImGui::GetFontSize();
    if(std::fabs(pinStore->GetFloat(pinWidthId,-1)-width)>.5f||std::fabs(pinStore->GetFloat(pinEmId,-1)-em)>.01f){
     pinStore->SetFloat(pinWidthId,width);pinStore->SetFloat(pinEmId,em);
     pinStore->SetFloat(pinRowId,0);pinStore->SetFloat(pinRestId,0);
    }
    pinMode=legacy?PinLegacy:PinUndecided;
    // Too short to pin even the top row above a few lines: the whole body is the region.
    const float row=pinStore->GetFloat(pinRowId,0);
    if(!legacy&&row>0&&ImGui::GetContentRegionAvail().y<row+4*em){pinMode=PinNone;openRegion();}
    bodyStartY=restStartY=ImGui::GetCursorPosY();
    break;}
   case KitBroadcastEnd:
    broadcastBody=false;
    ImGui::EndChild();ImGui::PopStyleColor(broadcastColorCount);end();break;
   case KitBroadcastBadgeBegin:
    begin(c.f[1],body);broadcastColors();broadcastBadge=true;badgeRowSeen=false;break;
   case KitBroadcastBadgeEnd:
    broadcastBadge=false;ImGui::PopStyleColor(broadcastColorCount);end();break;
   case KitBroadcastState:{
    const int state=int(c.f[1]);
    const ImVec4 ink=broadcastStateInk(state);
    if(c.f[2]>.5f&&!broadcastBadge){
     // Inline warning (clip): right of the previous item, on the next line when it does not
     // fit there, never split across lines.
     ImGui::SameLine();
     if(ImGui::GetContentRegionAvail().x<ImGui::CalcTextSize(c.text).x)ImGui::NewLine();
     ImGui::AlignTextToFramePadding();ImGui::TextColored(ink,"%s",c.text);break;
    }
    if(broadcastBadge&&broadcastPlant!=BroadcastPlant::BadgeWrapAtWindow){
     // The badge sizes itself to last frame's content, so nothing in it may wrap at its
     // own edge (a narrow start stayed narrow and cut the reason). The state row never
     // wraps and is centred on its buttons; a reason wraps within a fixed limit (the row's
     // width, at least 16 em, within the screen) at a BALANCED width: as many lines as the
     // limit needs, about equally long, so no word is left alone on the last line.
     if(!badgeRowSeen){badgeRowSeen=true;ImGui::AlignTextToFramePadding();ImGui::TextColored(ink,"%s",c.text);break;}
     ImGuiWindow* w=ImGui::GetCurrentWindow();
     const float start=ImGui::GetCursorPosX(),row=w->DC.CursorMaxPos.x-w->Pos.x+w->Scroll.x-start;
     const float screen=ImGui::GetMainViewport()->WorkSize.x-2*ImGui::GetStyle().WindowPadding.x;
     const float limit=ImMax(1.f,ImMin(ImMax(row,16*ImGui::GetFontSize()),screen));
     const float textW=ImGui::CalcTextSize(c.text).x,lines=std::ceil(textW/limit);
     const float wrap=lines>1?ImMin(limit,textW/lines+ImGui::GetFontSize()):limit;
     ImGui::PushTextWrapPos(start+wrap);
     ImGui::TextColored(ink,"%s",c.text);ImGui::PopTextWrapPos();break;
    }
    ImGui::PushTextWrapPos(0);ImGui::TextColored(ink,"%s",c.text);ImGui::PopTextWrapPos();
    // A later amber state in the body is a fault line (the pin reserve stands in for it).
    if(broadcastBody&&broadcastStateSeen&&state==3)broadcastFault=true;
    // The first state inside the body is the phase label; badge/clip/fault lines never count.
    if(broadcastBody&&!broadcastStateSeen){broadcastStateSeen=true;noteBroadcastState();}
    break;}
   case KitBroadcastPin:{
    // End of the top row (buttons, phase label, Time/Listeners).
    if(!broadcastBody||pinMode==PinLegacy)break;
    pinStore->SetFloat(pinRowId,ImGui::GetCursorPosY()-bodyStartY);
    if(pinMode==PinUndecided){
     // Decided on the tallest status block measured at this width (a reserve stands in
     // for the fault lines until one is seen), so states do not move the layout.
     // Unknown yet: pin the top row only.
     const float rest=pinStore->GetFloat(pinRestId,0);
     if(rest>0&&ImGui::GetContentRegionAvail().y>=rest+8*ImGui::GetFontSize())pinMode=PinFull;
     else{pinMode=PinRow;ImGui::Separator();openRegion();}
    }
    restStartY=ImGui::GetCursorPosY();
    break;}
   case KitNavQuiet:
    // A hotkey or mouse open shows no keyboard-focus ring (an arrow/Tab press brings it
    // back), and the Alt of the chord must not toggle the menu layer on release.
    if(broadcastPlant==BroadcastPlant::NoNavQuiet)break;
    ImGui::SetNavCursorVisible(false);GImGui->NavWindowingToggleLayer=false;break;
   case KitBroadcastSection:{
    // Haskell owns the open state (f[1]); a header click reports a toggle, as the
    // old "+/-" button did. A skipped window returns false: never a toggle.
    if(broadcastPlant!=BroadcastPlant::NoSectionSkipGuard&&ImGui::GetCurrentWindow()->SkipItems)break;
    const bool open=c.f[1]>.5f;
    ImGui::PushID(int(c.id));
    ImGui::SetNextItemOpen(open,ImGuiCond_Always);
    if(ImGui::CollapsingHeader(c.text)!=open)event();
    ImGui::PopID();break;}
   case KitBroadcastSetupBegin:{
    if(!broadcastBody||pinMode==PinLegacy){
     const float minimum=8.f*ImGui::GetFontSize();
     ImGui::BeginChild("##broadcast_setup",ImVec2(0,ImMax(minimum,ImGui::GetContentRegionAvail().y)));
     break;}
    if(pinMode==PinUndecided)pinMode=PinFull; // no KitBroadcastPin: the whole block stays pinned
    const float reserve=broadcastFault?0:3*ImGui::GetTextLineHeightWithSpacing();
    pinStore->SetFloat(pinRestId,ImMax(pinStore->GetFloat(pinRestId,0),ImGui::GetCursorPosY()-restStartY+reserve));
    if(pinMode==PinFull)openRegion();
    break;}
   case KitBroadcastSetupEnd:ImGui::EndChild();break;
   case KitBroadcastMeta:{
    const float width=ImGui::CalcTextSize(c.text).x;
    ImGui::SameLine();
    if(ImGui::GetContentRegionAvail().x<width)ImGui::NewLine();
    ImGui::PushTextWrapPos(0);ImGui::TextUnformatted(c.text);ImGui::PopTextWrapPos();break;}
   case KitBroadcastWindowSize:{
    const ImVec2 size=broadcastWindowSize(c,body);
    // Respect earlier dock/restore geometry. id=1 is a one-shot pull-out size.
    auto& next=ImGui::GetCurrentContext()->NextWindowData;
    if(!(next.HasFlags&ImGuiNextWindowDataFlags_HasSize))
      ImGui::SetNextWindowSize(size,c.id==1?ImGuiCond_Always:ImGuiCond_FirstUseEver);
    if(c.id==0 && !(next.HasFlags&ImGuiNextWindowDataFlags_HasPos)){
      // Centred in the band (below the status row), else in the client.
      const ImRect area=workBand.GetWidth()>=64&&workBand.GetHeight()>=64?workBand:ImRect(0,0,c.f[2],c.f[3]);
      ImGui::SetNextWindowPos(ImVec2(area.Min.x+ImMax(0.f,(area.GetWidth()-size.x)*.5f),
                                     area.Min.y+ImMax(0.f,(area.GetHeight()-size.y)*.5f)),ImGuiCond_FirstUseEver);
    }
    break;}
   case KitLevelMeter:{
    const float peak=ImClamp(c.f[1],0.f,1.f),rms=ImClamp(c.f[2],0.f,1.f);
    const auto db=[](float v){return v>0?ImMax(-60.f,20.f*log10f(v)):-60.f;};
    const float em=ImGui::GetFontSize(),gap=ImGui::GetStyle().ItemSpacing.x;
    char value[40];snprintf(value,sizeof(value),"RMS %.1f dB",db(rms));
    const float labelW=ImGui::CalcTextSize(c.text).x+.4f*em;
    const float readW=ImGui::CalcTextSize(value).x;
    const float minW=labelW+readW+4.f*em;
    // f[3]=1: left half of a stereo row, if both halves fit. The right
    // component is issued after SameLine; it wraps itself when necessary.
    float available=ImGui::GetContentRegionAvail().x;
    if(available<minW && ImGui::GetCursorPosX()>ImGui::GetCursorStartPos().x+1){
        ImGui::NewLine();available=ImGui::GetContentRegionAvail().x;
    }
    const float total=ImMax(1.f,c.f[3]>.5f && available>=2*minW+gap?(available-gap)*.5f:available);
    const ImVec2 pos=ImGui::GetCursorScreenPos();
    const float height=ImGui::GetTextLineHeight();
    auto* dl=ImGui::GetWindowDrawList();
    const ImU32 ink=ImGui::GetColorU32(ImGuiCol_Text);
    const MeterInks inks=broadcastMeterInks();
    const ImU32 track=ImGui::GetColorU32(inks.track),edge=ImGui::GetColorU32(inks.edge),fill=ImGui::GetColorU32(inks.fill);
    const float edgeW=ImMax(1.f,.06f*em);
    if(total<minW){
        // Even an extreme narrow dock remains readable: label/value above a
        // full-width bar. Outer scrolling retains access at large font scales.
        ImGui::PushTextWrapPos(ImGui::GetCursorPosX()+total);ImGui::Text("%s  %s",c.text,value);ImGui::PopTextWrapPos();
        const auto bar=ImGui::GetCursorScreenPos();
        const float barH=height*.6f,width=total;
        dl->AddRectFilled(bar,ImVec2(bar.x+width,bar.y+barH),track);
        dl->AddRectFilled(bar,ImVec2(bar.x+width*(db(rms)+60)/60,bar.y+barH),fill);
        dl->AddRect(bar,ImVec2(bar.x+width,bar.y+barH),edge,0,0,edgeW);
        const float px=bar.x+ImClamp(width*(db(peak)+60)/60,0.f,ImMax(0.f,width-1));
        dl->AddLine(ImVec2(px,bar.y),ImVec2(px,bar.y+barH),ink,ImMax(1.f,.08f*em));
        ImGui::Dummy(ImVec2(total,barH));break;
    }
    const float left=pos.x+labelW,width=ImMax(1.f,total-labelW-readW-.5f*em);
    dl->AddText(pos,ink,c.text);
    const float y=pos.y+height*.2f,bh=height*.6f;
    dl->AddRectFilled(ImVec2(left,y),ImVec2(left+width,y+bh),track,.1f*em);
    dl->AddRectFilled(ImVec2(left,y),ImVec2(left+width*(db(rms)+60)/60,y+bh),fill,.1f*em);
    dl->AddRect(ImVec2(left,y),ImVec2(left+width,y+bh),edge,.1f*em,0,edgeW);
    const float x=left+ImClamp(width*(db(peak)+60)/60,0.f,ImMax(0.f,width-1));
    dl->AddLine(ImVec2(x,y),ImVec2(x,y+bh),ink,ImMax(1.f,.08f*em));
    dl->AddText(ImVec2(left+width+.5f*em,pos.y),ink,value);
    ImGui::Dummy(ImVec2(total,height));break;}
   case KitStyleBegin:begin(c.f[1],body);break;
   case KitStyleEnd:end();break;
   case KitToolbarBegin:flatChild("##kit_toolbar",ImVec2(0,(ImGui::GetContentRegionAvail().x<480*s?88:40)*s),ImGuiWindowFlags_NoScrollbar);break;
   case KitToolbarEnd:ImGui::EndChild();ImGui::SetCursorPosY(ImGui::GetCursorPosY()+(UiPick::theme==0?6:2)*s);break;
   case KitSearchField:{
    const float available=ImGui::GetContentRegionAvail().x;
    const float w=fitWidth(available-(available<480*s?0:c.f[1]*s),available);
    const ImVec2 at=ImGui::GetCursorScreenPos();
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(36*s,ImMax(0.f,(40*s-ImGui::GetFontSize())*.5f)));
    ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize,1*s);
    ImGui::PushStyleColor(ImGuiCol_Border,inputEdge());
    ImGui::SetNextItemWidth(w);
    ImGui::PushID(int(c.id));
    if(ImGui::InputTextWithHint("##search",c.text[0]?c.text:"Search",input,256,ImGuiInputTextFlags_EnterReturnsTrue)){
     std::strncpy(last,input,255);last[255]=0;event(EVT_TEXT_CHANGED);
    }
    ImGui::PopID();ImGui::PopStyleColor();ImGui::PopStyleVar(2);
    auto* dl=ImGui::GetWindowDrawList();const ImU32 ink=ImGui::ColorConvertFloat4ToU32(secondaryInk());
    const ImVec2 center(at.x+18*s,at.y+18*s);
    dl->AddCircle(center,4.5f*s,ink,0,1.5f*s);
    dl->AddLine(ImVec2(center.x+3*s,center.y+3*s),ImVec2(center.x+7*s,center.y+7*s),ink,1.5f*s);
    break;
   }
   case KitTabsBegin:firstTab=true;
    // Auto-resize from native wrapped items, not a two-row guess. Re-measure even
    // when the child was clipped in the preceding frame after a scale/width change.
    flatChild("##kit_tabs",ImVec2(0,0),ImGuiWindowFlags_NoScrollbar|ImGuiWindowFlags_NoScrollWithMouse,
      ImGuiChildFlags_AutoResizeY|ImGuiChildFlags_AlwaysAutoResize);break;
   case KitTabsEnd:ImGui::EndChild();ImGui::SetCursorPosY(ImGui::GetCursorPosY()+6*s);break;
   case KitTab:{
    std::string label=c.text,count;
    const size_t split=label.rfind("  ");
    if(split!=std::string::npos){
     count=label.substr(split+2);
     bool digits=!count.empty();for(char ch:count)digits=digits&&ch>='0'&&ch<='9';
     if(digits)label.resize(split);else count.clear();
    }
    const bool selected=c.f[1]>.5f;
    ImFont* labelFont=selected?bold:body;
    const float namePx=fontPixels(labelFont,14*s),countPx=fontPixels(body,11.5f*s);
    const ImVec2 nameSize=labelFont->CalcTextSizeA(namePx,FLT_MAX,0,label.c_str());
    const ImVec2 countSize=body->CalcTextSizeA(countPx,FLT_MAX,0,count.c_str());
    const float countW=count.empty()?0:countSize.x+14*s;
    const float width=nameSize.x+28*s+(count.empty()?0:7*s+countW);
    const float height=(UiPick::theme==0?32:38)*s;
    if(!firstTab && ImGui::GetItemRectMax().x+width+4*s <
      ImGui::GetWindowPos().x+ImGui::GetWindowWidth())ImGui::SameLine(0,4*s);
    firstTab=false;
    const ImVec4 badgePlate=ImGui::GetStyleColorVec4(ImGuiCol_Button);
    ImGui::PushStyleColor(ImGuiCol_Button,selected&&UiPick::theme==0?ImGui::GetStyleColorVec4(ImGuiCol_Header):ImVec4(0,0,0,0));
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(14*s,4*s));
    if(UiPick::lookOn)pushBare();ImGui::PushID(int(c.id));bool hit=ImGui::Button("##tab",ImVec2(width,height));ImGui::PopID();if(UiPick::lookOn)popBare();
    const ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();auto* dl=ImGui::GetWindowDrawList();
    dl->AddText(labelFont,namePx,ImVec2(lo.x+14*s,lo.y+(height-namePx)*.5f),color(ImGuiCol_Text),label.c_str());
    if(!count.empty()){
     const float x=hi.x-14*s-countW,y=lo.y+(height-18*s)*.5f;
     const ImVec4 plate=badgePlate;
     dl->AddRectFilled(ImVec2(x,y),ImVec2(x+countW,y+18*s),ImGui::ColorConvertFloat4ToU32(plate),9*s);
     if(UiPick::theme==1)UiPick::Paint(dl,ImVec2(x,y),ImVec2(x+countW,y+18*s),
       ImGui::ColorConvertFloat4ToU32(plate),9*s,false,false);
     dl->AddText(body,countPx,ImVec2(x+(countW-countSize.x)*.5f,lo.y+(height-countPx)*.5f),
       ImGui::ColorConvertFloat4ToU32(UiPick::Ink(plate)),count.c_str());
    }
    if(selected && UiPick::theme!=0)dl->AddRectFilled(ImVec2(lo.x,hi.y-2*s),hi,color(ImGuiCol_TextLink));
    ImGui::PopStyleVar();ImGui::PopStyleColor();if(hit)event();break;
   }
   case KitHeaderMeta:{
    const float reserve=ImGui::CalcTextSize(c.text).x+170*s;
    const float right=ImGui::GetWindowWidth()-ImGui::GetCurrentWindow()->WindowPadding.x;
    const float after=ImGui::GetItemRectMax().x-ImGui::GetWindowPos().x+20*s;
    if(after+reserve<=right)ImGui::SameLine(right-reserve);
    ImGui::AlignTextToFramePadding();
    ImGui::PushStyleColor(ImGuiCol_Text,secondaryInk());ImGui::TextUnformatted(c.text);ImGui::PopStyleColor();break;
   }
   case KitBodyBegin:bodyBegin(c.id,c.f[1]);break;
   case KitBodyEnd:ImGui::EndChild();if(stacked)footerY=ImGui::GetCursorPosY();break;
   case KitListBegin:listBegin();break;
   case KitListEnd:ImGui::EndChild();break;
   case KitListHeading:{
    auto at=ImGui::GetCursorScreenPos();auto* dl=ImGui::GetWindowDrawList();float w=ImGui::GetContentRegionAvail().x;
    clipped(dl,body,12*s,ImVec2(at.x+60*s,at.y+10*s),at.x+w,ImGui::ColorConvertFloat4ToU32(secondaryInk()),c.text[0]?c.text:"Name");
    if(c.f[1]>=0&&w>280*s)clipped(dl,body,12*s,ImVec2(at.x+w-166*s,at.y+10*s),at.x+w,ImGui::ColorConvertFloat4ToU32(secondaryInk()),"Status");
    ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(0,0));
    ImGui::Dummy(ImVec2(w,38*s));ImGui::PopStyleVar();
    dl->AddLine(ImVec2(at.x,at.y+38*s),ImVec2(at.x+w,at.y+38*s),color(ImGuiCol_Separator));
    if(UiPick::theme==0)ImGui::SetCursorPosY(ImGui::GetCursorPosY()+6*s);
    break;
   }
   case KitDetailBegin:detailBegin(out,n,cap);break;
   case KitDetailEnd:ImGui::EndChild();break;
   case KitRow:case KitDetailIdentity:
    name=c.text;user.clear();rowId=c.id;rowSelected=c.f[1]>.5f;rowOnline=c.f[2]>.5f;rowKnown=c.f[2]>=0;detail=op==KitDetailIdentity;break;
   case KitIdentityUsername:user=c.text;break;
   case KitIdentityInitials:identity(body,bold,c.text,out,n,cap);break;
   case KitMetaLabel:meta=c.text;break;
   case KitMetaValue:{
    font(body,13);
    const float x=ImGui::GetCursorPosX();
    ImGui::PushStyleColor(ImGuiCol_Text,secondaryInk());ImGui::TextUnformatted(meta.c_str());ImGui::PopStyleColor();
    ImGui::SameLine(x+92*s);ImGui::TextWrapped("%s",c.text);ImGui::PopFont();break;
   }
   case KitButton:if(button(c,bold))event();break;
   case KitDisabledButton:ImGui::BeginDisabled();button(c,bold);ImGui::EndDisabled();break;
   case KitChoiceBegin:{
    float w=(c.f[1]>0?c.f[1]:160)*s;
    if(ImGui::GetContentRegionAvail().x<w && ImGui::GetCursorPosX()>ImGui::GetCurrentWindow()->WindowPadding.x+1)
      ImGui::NewLine();
    ImGui::SetNextItemWidth(fitWidth(w,ImGui::GetContentRegionAvail().x));
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(10*s,ImMax(0.f,(34*s-ImGui::GetFontSize())*.5f)));
    ImGui::PushID(int(c.id));choiceOpen=ImGui::BeginCombo("##choice",c.text);ImGui::PopStyleVar();break;
   }
   case KitChoiceItem:
    if(choiceOpen&&ImGui::Selectable(c.text,c.f[2]>.5f)&&n<cap){
     out[n]={};out[n].type=EVT_COMBO_SELECTED;out[n].id=c.id;out[n++].f[0]=c.f[1];
    }break;
   case KitChoiceEnd:if(choiceOpen)ImGui::EndCombo();ImGui::PopID();choiceOpen=false;break;
   case KitText:
    if(c.f[1]>.5f){font(body,13);ImGui::PushStyleColor(ImGuiCol_Text,secondaryInk());}
    // f2 = the height of the button beside it: the line is that high, with or without the button, and the words sit in its middle.
    if(c.f[2]>.5f){ImGuiWindow*line=ImGui::GetCurrentWindow();const float high=c.f[2]*s;line->DC.CurrLineSize.y=ImMax(line->DC.CurrLineSize.y,high);
     line->DC.CurrLineTextBaseOffset=ImMax(line->DC.CurrLineTextBaseOffset,(high-ImGui::GetTextLineHeight())*.5f);}
    ImGui::TextWrapped("%s",c.text);
    if(c.f[1]>.5f){ImGui::PopStyleColor();ImGui::PopFont();}break;
   case KitActionsBegin:
    ImGui::SetCursorPosY(stacked?ImGui::GetCursorPosY()+16*s:ImMax(ImGui::GetCursorPosY()+16*s,ImGui::GetWindowHeight()-138*s));break;
   case KitFooterBegin:
    ImGui::SetCursorPosY(footerY);
    flatChild("##kit_footer",ImVec2(0,46*s),ImGuiWindowFlags_HorizontalScrollbar);
    ImGui::SetCursorPosY(13*s);font(body,13);
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(8*s,6*s));break;
   case KitFooterEnd:ImGui::PopStyleVar();ImGui::PopFont();ImGui::EndChild();break;
   case KitFooterLabel:{
    ImGui::AlignTextToFramePadding();
    const ImVec2 at=ImGui::GetCursorScreenPos();auto* dl=ImGui::GetWindowDrawList();
    const float w=ImMax(24*s,ImGui::GetContentRegionAvail().x-240*s);
    ImGui::Dummy(ImVec2(w,28*s));
    dl->AddCircleFilled(ImVec2(at.x+3*s,at.y+14*s),3*s,color(ImGuiCol_TextLink));
    clipped(dl,body,13*s,ImVec2(at.x+16*s,at.y+7*s),at.x+w,color(ImGuiCol_Text),c.text);
    if(ImGui::IsItemHovered())ImGui::SetTooltip("%s",c.text);
    break;
   }
   case KitPagerBegin:{
    // The two 28-unit buttons after the words, from the right edge of what the window can show: that edge moves with a
    // scroll bar, the window's width does not. Placed from the width, ">" went to a second line once a bar was there, and
    // that second line kept the bar.
    const float w=ImGui::CalcTextSize(c.text).x+ImMax(80*s,56*s+2*ImGui::GetStyle().ItemSpacing.x)+2;
    const ImGuiWindow* at=ImGui::GetCurrentWindow();
    ImGui::SameLine(ImMax(0.f,at->ContentRegionRect.Max.x-at->Pos.x+at->Scroll.x-w));
    ImGui::AlignTextToFramePadding();ImGui::TextUnformatted(c.text);break;
   }
   // f[2]=1 opts into the comp strip; zero preserves frozen P1 wire behavior.
   case KitStatusBegin:begin(c.f[1],body);
    modernStatus=c.f[2]>.5f;
    if(modernStatus){
     ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding,ImVec2(14*s,2*s));
     ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,ImVec2(12*s,0));
     ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,ImVec2(4*s,4*s));styleVars+=3;
     ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding,0.f);++styleVars;
     strip.begin(s,body,bold);strip.singleRow=true;planStatus(tail,tailCount);
    }
    ImGui::SetNextWindowSizeConstraints(ImVec2(0,(modernStatus?30:40)*s),ImVec2(FLT_MAX,(modernStatus?30*s:FLT_MAX)));
    ImGui::PushStyleVar(ImGuiStyleVar_WindowMinSize,ImVec2(1,(modernStatus?30:40)*s));++styleVars;
    ImGui::PopFont();font(body,12.5f);status=true;firstStatus=true;break;
   case KitStatusEnd:
    end();break;
   case KitStatusText:
    if(modernStatus){if(placeStatus())strip.text(c.text,int(c.f[1]));break;}
    statusItem(ImGui::CalcTextSize(c.text).x);
    ImGui::AlignTextToFramePadding();ImGui::TextUnformatted(c.text);break;
   case KitStatusButton:
    if(modernStatus){
     if(placeStatus()){
      if(strip.button(c.id,c.text,c.f[1]>.5f,int(c.f[2]),int(c.f[3])))event();
      if(c.id==7012&&strip.rightClicked)event(EVT_BUTTON_RIGHT_CLICKED);
     }break;
    }
    statusItem(ImGui::CalcTextSize(c.text).x+24*s);
    if(button(c,bold))event();break;
   case KitStatusSeparator:
    if(modernStatus){
     if(strip.singleRow){if(c.f[1]==0)placeStatus();break;}
     // Existing separator payload:0 hairline,1 keep-group begin(gap),2 end,3 flex spacer.
     switch(int(c.f[1])){
      case 1:strip.keepBegin(statusSpanWidth(tail,tailCount,c.f[2],true),c.f[2]);break;
      case 2:strip.keepEnd();break;
      case 3:strip.alignRemaining(statusSpanWidth(tail,tailCount,3,false));break;
      default:strip.separator();break;
     }
     break;
    }
    statusItem(1*s);ImGui::TextDisabled("|");break;
   default:{ // An op with no case above draws nothing (12-14: KitSuiteMore). Say so once per op id; no assert.
    static bool seen[256]={}; const int k=int(op), slot=(k>=0&&k<255)?k:255;
    if(!seen[slot]){seen[slot]=true;std::printf("[UIKIT] unrouted kit op %d\n",k);std::fflush(stdout);}
    break;}
  }
 }
};
} // namespace UiKit
