#pragma once
// SB1 pure layout: FREE (bounded POD in/out). Rendering remains PIN_RENDER.
// Supported width >= 64 * UI scale. Below it only a clipped menu is possible.
// Shorten region first, by the overflow only (never below its minimum); then drop complete
// priority groups, lowest first; then give the region back whatever the drops freed, up to its
// natural width (lane-ALPHA 10-25: a 1 px overflow used to clamp the region straight to its
// minimum and keep it there after the drops, so "Dore" was cut beside ~70 px of free space).
// Brand, session, coordinates, nearby, objects, sim, clock, balance, maturity,
// location actions, HUD/Text, FPS, DD, music, IM, landmark-here icon, alerts, region. Menu never drops.
#include <array>
#include <algorithm>
#include <cmath>
#include <string>
namespace UiKit {
constexpr unsigned StatusCapacity=64;
struct StatusMeasure {float width=0, minimum=0; int priority=0, group=0; bool menu=false,metric=false;};
struct StatusPlace {float x=0,width=0;bool visible=false;};
struct StatusLayout {std::array<StatusPlace,StatusCapacity> items{};unsigned count=0;float height=0;bool supported=false;};
// legacyClamp = the pre-10-25 rule (any overflow clamps to the minimum, nothing given back); kept
// only for the selftest NEGCTL and the before/after desk report.
inline StatusLayout layoutStatus(float width,float scale,const StatusMeasure* input,unsigned count,bool legacyClamp=false){
 StatusLayout out;scale=std::isfinite(scale)?std::clamp(scale,.5f,3.f):1;
 width=std::isfinite(width)?std::max(0.f,width):0;
 out.count=std::min(count,StatusCapacity);out.height=30*scale;out.supported=width>=64*scale;
 const float left=std::min(14*scale,width*.1f),right=std::max(left,width-10*scale);
 auto gap=[&](unsigned a,unsigned b){
  const bool sameGroup=input[a].group&&input[a].group==input[b].group;
  return ((!sameGroup&&(input[a].metric||input[b].metric))?10.f:3.f)*scale;
 };
 int menu=-1;
 for(unsigned i=0;i<out.count;++i){
  const float w=std::isfinite(input[i].width)?std::max(0.f,input[i].width):0;
  out.items[i]={0,w,w>0};if(input[i].menu)menu=int(i);
 }
 auto used=[&](){float total=0;int previous=-1;for(unsigned i=0;i<out.count;++i)if(out.items[i].visible){if(previous>=0)total+=gap(unsigned(previous),i);total+=out.items[i].width;previous=int(i);}return total;};
 auto shrinkable=[&](unsigned i){return out.items[i].visible&&!input[i].menu&&input[i].minimum>0;};
 if(legacyClamp){
  if(used()>right-left)
   for(unsigned i=0;i<out.count;++i)if(!input[i].menu&&input[i].minimum>0)
    out.items[i].width=std::min(out.items[i].width,input[i].minimum);
 }else{
  float over=used()-(right-left);
  for(unsigned i=0;i<out.count&&over>0;++i)if(shrinkable(i)){
   const float cut=std::min(over,std::max(0.f,out.items[i].width-input[i].minimum));
   out.items[i].width-=cut;over-=cut;
  }
 }
 while(used()>right-left){
  int candidate=-1;
  for(unsigned i=0;i<out.count;++i)if(out.items[i].visible&&!input[i].menu&&
   (candidate<0||input[i].priority<input[candidate].priority))candidate=int(i);
  if(candidate<0)break;
  const int group=input[candidate].group;
  for(unsigned i=0;i<out.count;++i)if(!input[i].menu&&(int(i)==candidate||(group&&input[i].group==group)))out.items[i].visible=false;
 }
 if(!legacyClamp){
  float slack=(right-left)-used();
  for(unsigned i=0;i<out.count&&slack>0;++i)if(shrinkable(i)){
   const float natural=std::isfinite(input[i].width)?std::max(0.f,input[i].width):0;
   const float grow=std::min(slack,std::max(0.f,natural-out.items[i].width));
   out.items[i].width+=grow;slack-=grow;
  }
 }
 float x=left;int previous=-1;
 for(unsigned i=0;i<out.count;++i)if(out.items[i].visible&&int(i)!=menu){if(previous>=0)x+=gap(unsigned(previous),i);out.items[i].x=x;x+=out.items[i].width;previous=int(i);}
 if(menu>=0){
  auto& m=out.items[menu];m.width=std::min(m.width,right-left);m.x=right-m.width;m.visible=m.width>0;
 }
 return out;
}
// The row as two pieces: items before `split` (place, money, time, speed) and the switches after them. Input: a layout
// made for width - 28 * scale. The switches end at the right edge, the first piece is centred on `centre` as far as
// there is room. lo..hi = the plate of each piece; hi <= lo = that piece is empty. FREE: pure.
struct StatusPieces {float lo[2]={0,0},hi[2]={0,0};};
inline StatusPieces splitStatus(StatusLayout& out,const StatusMeasure* input,unsigned split,float width,float scale,float centre){
 StatusPieces p;const float right=width-10*scale;float menuX=right;
 for(unsigned i=0;i<out.count;++i)if(input[i].menu&&out.items[i].visible){out.items[i].x=right-out.items[i].width;menuX=out.items[i].x-3*scale;}
 float first=right,last=0,a=1e9f,b=0;
 for(unsigned i=0;i<out.count;++i)if(out.items[i].visible&&!input[i].menu){
  const float x=out.items[i].x,e=x+out.items[i].width;
  if(i<split){a=std::min(a,x);b=std::max(b,e);}else last=std::max(last,e);
 }
 for(unsigned i=0;i<out.count;++i)if(out.items[i].visible){
  if(i>=split&&!input[i].menu)out.items[i].x+=menuX-last;
  if(i>=split||input[i].menu)first=std::min(first,out.items[i].x);
 }
 if(first<right){p.lo[1]=std::max(0.f,first-8*scale);p.hi[1]=width;}
 if(b>a){
  const float w=b-a+26*scale,room=(first<right?p.lo[1]-8*scale:width)-w;
  p.lo[0]=std::max(0.f,std::min(centre-w*.5f,room));p.hi[0]=p.lo[0]+w;
  for(unsigned i=0;i<split&&i<out.count;++i)if(!input[i].menu)out.items[i].x+=p.lo[0]+12*scale-a;
 }
 return p;
}
// A name wider than its box (the region shortened for a real overflow) is drawn as the longest
// whole-codepoint UTF-8 prefix + an ellipsis that fits, never cut mid-glyph; the full name stays in
// the item's tooltip. `measure` is the caller's INK width (the strip measures where the last glyph's
// ink ends, not its advance), so a name whose ink fits is returned unchanged. With no room for any
// prefix: the ellipsis alone. FREE: pure.
template<class Measure> inline std::string fitWithEllipsis(const std::string& text,float room,Measure measure){
 if(measure(text)<=room)return text;
 const std::string dots="\xE2\x80\xA6";
 size_t best=0;
 for(size_t i=1;i<text.size();++i){
  if((static_cast<unsigned char>(text[i])&0xC0)==0x80)continue; // inside a UTF-8 codepoint
  if(measure(text.substr(0,i)+dots)<=room)best=i;else break;
 }
 std::string head=text.substr(0,best);
 while(!head.empty()&&head.back()==' ')head.pop_back();
 return head+dots;
}
}
