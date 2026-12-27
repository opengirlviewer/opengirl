#pragma once
// Status-only, fixed-height native slots. PIN_RENDER; no data/action decisions.
#include "ui_pick_theme.h"
#include "ui_status_layout.h"
#include <string>
#include <initializer_list>
#include <cstdint>
namespace UiKit {
inline float fontPixels(ImFont*,float);
struct StatusStrip {
 float scale=1;
 bool singleRow=false, forced=false; ImRect forcedBox;
 bool pieces=false;                       // the row is white pieces (UiLook::HasPieces): on = the raised button
 bool rightClicked=false;
 bool first=true,keeping=false,groupFirst=false,flexApplied=false;
 float groupGap=3,alignedX=-1;
 ImFont* body=nullptr;
 ImFont* bold=nullptr;
 static constexpr float buttonHeight=26, verticalPadding=2;
 float height()const{return buttonHeight*scale;}
 ImVec2 size(ImFont* face,float css,const std::string& text)const{
  return face->CalcTextSizeA(fontPixels(face,css*scale),FLT_MAX,0,text.c_str());
 }
 ImU32 ink(bool primary=false)const{
  if(!primary&&fresh())return ImGui::GetColorU32(UiLook::StripInk(ImGui::GetStyleColorVec4(ImGuiCol_TextDisabled),UiLook::StripGround(pieces)));
  return ImGui::GetColorU32(primary?ImGuiCol_Text:ImGuiCol_TextDisabled);
 }
 // Words and icons on a filled plate: read on that fill, not on the bar.
 ImU32 plateInk()const{return ImGui::ColorConvertFloat4ToU32(UiPick::Ink(ImGui::GetStyleColorVec4(ImGuiCol_Button)));}
 ImU32 accent()const{return ImGui::ColorConvertFloat4ToU32(UiPick::Hex(UiPick::P().accent));}
 ImVec4 activeDot()const{
  const auto a=UiPick::Hex(UiPick::P().accent);
  const auto fill=ImGui::GetStyleColorVec4(ImGuiCol_Button);
  // Cottage's accepted accent and control share a color. Keep its palette,
  // but use existing foreground ink when an accent dot would disappear.
  return UiPick::Contrast(a,fill)>=3.f?a:ImGui::GetStyleColorVec4(ImGuiCol_Text);
 }
 void begin(float s,ImFont* regular,ImFont* strong){scale=s;body=regular;bold=strong;first=true;keeping=false;groupFirst=false;alignedX=-1;flexApplied=false;}
 float rightEdge()const{return ImGui::GetWindowPos().x+ImGui::GetWindowWidth()-10*scale;}
 void keepBegin(float wanted,float gap){
  // Preflight the complete measured group; never resize individual controls.
  keeping=false;groupFirst=false;
  const float full=rightEdge()-(ImGui::GetWindowPos().x+14*scale);
  if(wanted>full)return; // no complete row can contain it: retain ordinary wrapping
  if(!first&&ImGui::GetItemRectMax().x+3*scale+wanted<=rightEdge())ImGui::SameLine(0,3*scale);
  keeping=true;groupFirst=true;groupGap=gap;
 }
 void keepEnd(){keeping=false;groupFirst=false;}
 void alignRemaining(float wanted){
  if(!first&&wanted>0&&ImGui::GetItemRectMax().x+3*scale+wanted<=rightEdge())
   {alignedX=rightEdge()-wanted;flexApplied=true;}
 }
 ImRect slot(float wanted){
  if(forced){forced=false;ImGui::SetCursorScreenPos(forcedBox.Min);first=false;return forcedBox;}
  const float right=rightEdge();
  if(groupFirst)groupFirst=false;
  else if(keeping)ImGui::SameLine(0,groupGap*scale);
  else if(!first&&ImGui::GetItemRectMax().x+3*scale+wanted<=right)ImGui::SameLine(0,3*scale);
  if(alignedX>=0){ImGui::SetCursorScreenPos(ImVec2(alignedX,ImGui::GetCursorScreenPos().y));alignedX=-1;}
  first=false;
  const ImVec2 at=ImGui::GetCursorScreenPos();
  const float width=ImMax(1.f,ImMin(wanted,right-at.x));
  return ImRect(at,ImVec2(at.x+width,at.y+height()));
 }
 float digitSlot(int digits)const{
  float widest=0;for(char c='0';c<='9';++c)widest=ImMax(widest,size(bold,12.5f,std::string(1,c)).x);
  return widest*digits+size(bold,12.5f,"+").x;
 }
 // legacy = the pre-10-25 region/clock behaviour (live-measured clock width, no ellipsis); only for
 // the selftest NEGCTL and the before/after desk report.
 bool legacy=false;
 // What the last role-2 (region) item drew; read back by the desk report and the selftest.
 std::string lastRegionShown;
 // NO JITTER (Envy 10-25): the region gets back whatever the bar leaves free, so every other item's
 // width must not move with live text. Metrics already use fixed digit slots; the clock ("04:39 SLT",
 // role 0) is measured as if every digit were the face's widest digit.
 float tabularWidth(ImFont* face,float css,const std::string& text)const{
  char widest='0';float best=-1;
  for(char c='0';c<='9';++c){const float w=size(face,css,std::string(1,c)).x;if(w>best){best=w;widest=c;}}
  std::string t=text;for(auto& c:t)if(c>='0'&&c<='9')c=widest;
  return size(face,css,t).x;
 }
 // Where the INK of a string ends: the advance of everything before the last codepoint plus the last
 // glyph's right edge. Advance width runs a few px past the ink, which made "Dore" count as too wide
 // for a box it visibly fits (shots8 10-25).
 float inkWidth(ImFont* face,float css,const std::string& text)const{
  if(text.empty())return 0;
  const char* s=text.c_str();const char* end=s+text.size();const char* last=s;
  for(const char* p=s;p<end;){unsigned int c=0;const int n=ImTextCharFromUtf8(&c,p,end);if(n<=0)break;last=p;p+=n;}
  const float px=fontPixels(face,css*scale);
  const float head=face->CalcTextSizeA(px,FLT_MAX,0,s,last).x;
  unsigned int cp=0;ImTextCharFromUtf8(&cp,last,end);
  auto* baked=face->GetFontBaked(px);const auto* glyph=baked?baked->FindGlyph(ImWchar(cp)):nullptr;
  if(!glyph)return face->CalcTextSizeA(px,FLT_MAX,0,s,end).x;
  return head+glyph->X1*(px/baked->Size);
 }
 // The region name as drawn in `room` px of text. A box at the name's natural width (no overflow) draws
 // it whole: there the room is the advance minus float rounding (box minus icon), so an exact advance
 // test cut "Dore" to "Do…" (shots8 10-25), and an ink-only test cut "Blue Moon Bay" for its last
 // glyph's 0.2 px overhang (desk 10-25). Only a box shortened for a real overflow gets the ink-fitted
 // ellipsis.
 std::string regionText(const std::string& value,float room)const{
  if(size(bold,13,value).x<=room+.01f*scale)return value;
  return fitWithEllipsis(value,room,[&](const std::string& t){return inkWidth(bold,13,t);});
 }
 int metricDigits(const std::string& unit)const{return unit=="obj"?7:unit=="nearby"?4:unit=="sim"?3:4;}
 float textWidth(const char* raw,int role)const{
  const std::string value=raw;std::string left=value,right;
  const auto tab=value.find('\t');
  if(tab!=std::string::npos){left=value.substr(0,tab);right=value.substr(tab+1);}
  if(role==1)return (8+7+6)*scale+size(bold,13,value).x;
  if(role==2)return 23*scale+size(bold,13,value).x;
  if(role==3)return (singleRow?digitSlot(metricDigits(right)):size(bold,12.5f,left).x)+3*scale+size(body,11.5f,right).x;
  if(role==4)return size(body,12.5f,left).x+3*scale+(singleRow?digitSlot(UiPick::lookOn?ImClamp(int(right.size()),5,11):11):size(bold,12.5f,right).x);   // a new look: the room goes to the region's name
  if(singleRow&&role==6)return digitSlot(16);
  if(singleRow&&role==7)return size(body,12.5f,"Session ").x+digitSlot(4)+size(body,12.5f,"h 99m").x;
  if(role==5)return size(bold,10.5f,value).x+12*scale;
  if(singleRow&&!legacy&&role==0&&value.find_first_of("0123456789")!=std::string::npos)return tabularWidth(body,12.5f,value);
  return size(body,12.5f,value).x;
 }
 float buttonWidth(const char* label,bool on,int iconKind,int unread)const{
  const std::string text=label,badge=unread>999?"999+":std::to_string(unread);
  const float badgeW=unread>0?ImMax(16*scale,size(bold,10.5f,badge).x+8*scale):0;
  const float width=(iconKind==7||iconKind==8)?height():20*scale+size(body,12.5f,text).x+
   ((on||(singleRow&&!iconKind))?11*scale:0)+(iconKind?15*scale+(text.empty()?0:6*scale):0)+((unread>0||(singleRow&&(iconKind==4||iconKind==6)))?6*scale+(singleRow?size(bold,10.5f,"999+").x+8*scale:badgeW):0);
  return ImMax(height(),width);
 }
 // Baby status plates expose the already-drawn paper, with the old opaque
 // plate token retained at the boundary. Cottage/Goth keep their exact old path.
 // The plates of a new look: flat, and what is on is the raised button. Also in a bar across the screen that has its own colour.
 bool fresh()const{return pieces||(UiPick::lookOn&&UiPick::L().bar);}
 void plate(ImVec2 lo,ImVec2 hi,ImU32 fill,float radius,bool wood=false)const{
  auto* d=ImGui::GetWindowDrawList();
  if(fresh()){d->AddRectFilled(lo,hi,fill,radius);return;}
  if(UiPick::theme==0){
   ImVec4 tint=ImGui::ColorConvertU32ToFloat4(fill);tint.w*=.70f;
   d->AddRectFilled(lo,hi,ImGui::ColorConvertFloat4ToU32(tint),radius);
   const float edge=2*scale;
   // Keep clip inputs pixel-aligned and local to the original shape. Fractional
   // scissor extents dropped the Text plate's1x left boundary column.
   const ImVec2 coverLo(std::floor(lo.x)-1,std::floor(lo.y)-1);
   const ImVec2 coverHi(std::ceil(hi.x)+1,std::ceil(hi.y)+1);
   auto border=[&](ImVec2 a,ImVec2 b){
    a=ImVec2(std::floor(a.x),std::floor(a.y));
    b=ImVec2(std::ceil(b.x),std::ceil(b.y));
    d->PushClipRect(a,b,true);d->AddRectFilled(lo,hi,fill,radius);d->PopClipRect();
   };
   border(coverLo,ImVec2(coverHi.x,lo.y+edge));
   border(ImVec2(coverLo.x,hi.y-edge),coverHi);
   border(ImVec2(coverLo.x,lo.y+edge),ImVec2(lo.x+edge,hi.y-edge));
   border(ImVec2(hi.x-edge,lo.y+edge),ImVec2(coverHi.x,hi.y-edge));
  }else{
   d->AddRectFilled(lo,hi,fill,radius);
   if(wood&&UiPick::theme==1)UiPick::Paint(d,lo,hi,fill,radius,false,false,false,true);
  }
 }
 void textAt(const ImRect& box,float x,ImFont* face,float css,ImU32 color,const std::string& text)const{
  const float px=fontPixels(face,css*scale);
  const ImVec2 extent=face->CalcTextSizeA(px,FLT_MAX,0,text.c_str());
  const ImVec4 clip(box.Min.x,box.Min.y,box.Max.x,box.Max.y);
  ImGui::GetWindowDrawList()->AddText(face,px,ImVec2(x,box.Min.y+(box.GetHeight()-extent.y)*.5f),
    color,text.c_str(),nullptr,0,&clip);
 }
 void icon(int kind,ImVec2 at,ImU32 color)const{
  auto* d=ImGui::GetWindowDrawList();const float k=15*scale/24,stroke=1.75f*scale;
  auto p=[&](float x,float y){return ImVec2(at.x+x*k,at.y+y*k);};
  auto line=[&](float a,float b,float c,float e){d->AddLine(p(a,b),p(c,e),color,stroke);};
  auto path=[&](std::initializer_list<ImVec2> points,bool closed){for(auto v:points)d->PathLineTo(p(v.x,v.y));d->PathStroke(color,closed?ImDrawFlags_Closed:0,stroke);};
  switch(kind){
   case 1:path({{4.5f,11},{12,4.5f},{19.5f,11},{19.5f,19.5f},{14.5f,19.5f},{14.5f,14},{9.5f,14},{9.5f,19.5f},{4.5f,19.5f}},true);break;
   case 2:case 3:
    path({{4,9.5f},{7.5f,9.5f},{12,5.5f},{12,18.5f},{7.5f,14.5f},{4,14.5f}},true);
    if(kind==3){line(16,9.5f,21,14.5f);line(21,9.5f,16,14.5f);}
    else {path({{16,8},{19,12},{16,16}},false);path({{19,5},{23,12},{19,19}},false);}
    break;
   case 4:path({{5,5.5f},{20,5.5f},{20,16.5f},{10,16.5f},{5.5f,20},{5.5f,16.5f},{4,16.5f},{4,5.5f}},true);break;
   case 5:line(4,6,20,6);line(4,12,20,12);line(4,18,20,18);break;
   case 6:path({{5,18},{7,15},{7,9},{9,5},{15,5},{17,9},{17,15},{19,18}},true);line(10,21,14,21);break;
   case 7:line(6,12,18,12);break;
   case 8:line(6,12,18,12);line(12,6,12,18);break;
   case 9:
    d->PathLineTo(p(12,21));d->PathBezierCubicCurveTo(p(3,12),p(4,4),p(12,4));
    d->PathBezierCubicCurveTo(p(20,4),p(21,12),p(12,21));d->PathStroke(color,ImDrawFlags_Closed,stroke);
    d->AddCircle(p(12,10),2.2f*k,color,0,stroke);break;
   // 10 = bookmark ribbon (G1 2026-12-13: "Add landmark here", the icon-only button beside the region name).
   case 10:path({{6.5f,3.5f},{17.5f,3.5f},{17.5f,20.5f},{12,16},{6.5f,20.5f}},true);break;
  }
 }
 // Text roles: 0 plain, 1 brand, 2 region, 3 number<TAB>unit, 4 L$<TAB>number, 5 maturity.
 void text(const char* raw,int role){
  const std::string value=raw;auto* d=ImGui::GetWindowDrawList();
  std::string left=value,right;
  const auto tab=value.find('\t');
  if(tab!=std::string::npos){left=value.substr(0,tab);right=value.substr(tab+1);}
  const float width=textWidth(raw,role);
  const ImRect b=slot(width);ImGui::Dummy(b.GetSize());float x=b.Min.x;
  if(role==1){
   d->AddCircleFilled(ImVec2(x+4*scale,b.GetCenter().y),4*scale,accent());
   textAt(b,x+15*scale,bold,13,ink(true),value);
  }else if(role==2){
   if(pieces&&UiPick::L().motif==UiPick::MotifHeart)UiLook::Heart(d,ImVec2(x+8*scale,b.GetCenter().y),14*scale,UiLook::Col(UiPick::L().motifCol));
   else icon(9,ImVec2(x,b.GetCenter().y-7.5f*scale),ink());
   // A region box narrower than the name (a real overflow) ends in an ellipsis, never a cut glyph.
   lastRegionShown=legacy?value:regionText(value,b.Max.x-(x+23*scale));
   textAt(b,x+23*scale,bold,13,ink(true),lastRegionShown);
  }else if(role==3){
   const float numberWidth=singleRow?digitSlot(metricDigits(right)):size(bold,12.5f,left).x;
   ImRect number=b;number.Max.x=ImMin(number.Max.x,x+numberWidth);
   const std::string shown=singleRow&&left.size()>size_t(metricDigits(right))?std::string(metricDigits(right),'9')+"+":left;
   // Keep reserved slots fixed, placing their slack BEFORE the value.
   // The value and its unit stay visually adjacent at every digit count.
   const int numberVertices=d->VtxBuffer.Size;
   textAt(number,singleRow?ImMax(number.Min.x,number.Max.x-size(bold,12.5f,shown).x):x,bold,12.5f,ink(true),shown);
   float unitX=x+numberWidth+3*scale;
   if(singleRow&&!right.empty()&&d->VtxBuffer.Size>numberVertices){
    // PIN_RENDER: advance widths include side bearings. Anchor the visible
    // pair from the number's actual clipped glyph edge, retaining fixed slots.
    float numberRight=-FLT_MAX;
    for(int v=numberVertices;v<d->VtxBuffer.Size;++v)numberRight=ImMax(numberRight,d->VtxBuffer[v].pos.x);
    const float px=fontPixels(body,11.5f*scale);
    auto* baked=body->GetFontBaked(px);unsigned int unitCodepoint=0;
    if(ImTextCharFromUtf8(&unitCodepoint,right.c_str(),right.c_str()+right.size())>0){
     const auto* glyph=baked->FindGlyph(ImWchar(unitCodepoint));
     if(glyph&&glyph->Visible)unitX=numberRight+3*scale-glyph->X0*(px/baked->Size);
    }
   }
   textAt(b,unitX,body,11.5f,ink(),right);
  }else if(role==4){
   textAt(b,x,body,12.5f,ink(),left);
   const std::string shown=singleRow&&right.size()>11?std::string(10,'9')+"+":right;
   textAt(b,x+size(body,12.5f,left).x+3*scale,bold,12.5f,ink(true),shown);
  }else if(role==5){
   const ImVec2 lo(x,b.GetCenter().y-8*scale),hi(b.Max.x,b.GetCenter().y+8*scale);
   plate(lo,hi,fresh()?UiLook::Col(UiPick::L().rowPick):ImGui::GetColorU32(ImGuiCol_Button),5*scale);
   textAt(b,x+6*scale,bold,10.5f,UiPick::lookOn?plateInk():ink(),value);
  }else textAt(b,x,body,12.5f,ink(),value);
  if(ImGui::IsItemHovered()&&(role==3||role==4||role==6||role==7))ImGui::SetTooltip("%s",raw);
 }
 bool button(uint32_t id,const char* label,bool on,int iconKind,int unread){
  const std::string text=label,badge=unread>999?"999+":std::to_string(unread);
  const bool stepper=iconKind==7||iconKind==8;
  const float badgeW=unread>0?ImMax(16*scale,size(bold,10.5f,badge).x+8*scale):0;
  const float width=buttonWidth(label,on,iconKind,unread);
  ImRect b=slot(width);
  ImGui::PushID(int(id));const bool clicked=ImGui::InvisibleButton("##status-control",b.GetSize(),ImGuiButtonFlags_EnableNav);
  rightClicked=ImGui::IsItemClicked(ImGuiMouseButton_Right);ImGui::PopID();
  auto* d=ImGui::GetWindowDrawList();
  const bool raised=fresh()&&on&&UiPick::L().onTop;
  if(raised){
   const bool down=ImGui::IsItemActive();const auto fill=UiLook::Col(UiPick::P().selected);const float h=b.GetHeight()-2*scale;
   const ImRect face(ImVec2(b.Min.x,b.Min.y+scale),ImVec2(b.Max.x,b.Max.y-scale));
   UiLook::Raised(d,face.Min,face.Max,fill,6*scale,UiLook::LipHeight(h),ImGui::IsItemHovered(),down);
   b.TranslateY(UiLook::LabelShift(h,down));
  }else if(fresh()&&stepper){
   d->AddRectFilled(b.Min,b.Max,ImGui::GetColorU32(ImGui::IsItemHovered()?ImGuiCol_ButtonHovered:ImGuiCol_Button),6*scale);
   d->AddRect(b.Min,b.Max,UiLook::Col(UiPick::L().line),6*scale,0,ImMax(1.f,scale));
  }else if(on||stepper){
   const auto fill=ImGui::GetColorU32(ImGuiCol_Button);
   plate(b.Min,b.Max,fill,(stepper?6:7)*scale,true);
  }else if(fresh()&&ImGui::IsItemHovered())   // its words are nearly as dark as the ones under the mouse: a plate tells them apart
   d->AddRectFilled(ImVec2(b.Min.x,b.Min.y+scale),ImVec2(b.Max.x,b.Max.y-scale),ImGui::ColorConvertFloat4ToU32(UiPick::RowHover()),6*scale);
  const ImU32 color=raised?ImGui::ColorConvertFloat4ToU32(UiLook::StripInk(UiPick::Ink(UiPick::Hex(UiPick::P().selected)),UiPick::Hex(UiPick::P().selected))):UiPick::lookOn&&(on||stepper)?plateInk():ink(on||ImGui::IsItemHovered());
  float x=b.Min.x+10*scale;
  if(stepper)x=b.GetCenter().x-7.5f*scale;
  if(raised){if(!iconKind)x=b.GetCenter().x-size(body,12.5f,text).x*.5f;}
  else if(on){d->AddCircleFilled(ImVec2(x+2.5f*scale,b.GetCenter().y),2.5f*scale,ImGui::ColorConvertFloat4ToU32(activeDot()));x+=11*scale;}
  if(iconKind){icon(iconKind,ImVec2(x,b.GetCenter().y-7.5f*scale),color);x+=(15+(text.empty()?0:6))*scale;}
  if(!text.empty()){textAt(b,x,body,12.5f,color,text);x+=size(body,12.5f,text).x;}
  if(unread>0){
   x+=6*scale;const ImVec2 lo(x,b.GetCenter().y-8*scale),hi(ImMin(b.Max.x,x+badgeW),b.GetCenter().y+8*scale);
   const auto fill=UiPick::Hex(UiPick::P().accent);plate(lo,hi,ImGui::ColorConvertFloat4ToU32(fill),8*scale);
   textAt(ImRect(lo,hi),x+(badgeW-size(bold,10.5f,badge).x)*.5f,bold,10.5f,
    ImGui::ColorConvertFloat4ToU32(UiPick::Ink(fill)),badge);
  }
  if(GImGui->NavId==ImGui::GetItemID())ImGui::RenderNavCursor(b,ImGui::GetItemID());
  return clicked;
 }
 void separator(){
  const ImRect b=slot(21*scale);ImGui::Dummy(b.GetSize());
  const float x=b.Min.x+10*scale;
  ImGui::GetWindowDrawList()->AddRectFilled(ImVec2(x,b.GetCenter().y-9*scale),
    ImVec2(x+scale,b.GetCenter().y+9*scale),ImGui::GetColorU32(ImGuiCol_Separator));
 }
};
} // namespace UiKit
