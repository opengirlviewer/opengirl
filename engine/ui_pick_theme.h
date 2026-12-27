#pragma once
// UI-PICK1007: selected palettes and cached materials; no window/session behavior.
#include "vendor/imgui/imgui.h"
#include "vendor/imgui/imgui_internal.h"
#include "ui_pick_wood.h"
#include "ui_cottage_field.h"
#include "ui_frost_policy.h"
#include <cmath>
#include <vector>
#include <cstdio>
#include <cstring>
namespace UiPick {
inline int theme=2;
// PIN_RENDER only. The immutable overlay snapshot carries this scalar to PIN_ENGINE.
inline float frostPercent=0;
// PIN_RENDER: edits apply to the next draw frame. Emission and replay use one value.
inline float frostFramePercent=0;
inline void BeginFrostFrame(){frostFramePercent=UiFrost::clampPercent(frostPercent);}
inline float FrostFramePercent(){return frostFramePercent;}
inline constexpr ImTextureID frostTextureId=ImTextureID(0xF601B601);
inline void FrostBackground(ImDrawList* dl,ImVec2 lo,ImVec2 hi,float rounding,ImDrawFlags flags,float gain=1,float most=1){
 if(!UiFrost::schedule(frostFramePercent,true))return;
 const auto& io=ImGui::GetIO();if(io.DisplaySize.x<=0||io.DisplaySize.y<=0)return;
 const ImVec2 origin=ImGui::GetMainViewport()->Pos;
 dl->AddImageRounded(ImTextureRef(frostTextureId),lo,hi,
  ImVec2((lo.x-origin.x)/io.DisplaySize.x,(lo.y-origin.y)/io.DisplaySize.y),
  ImVec2((hi.x-origin.x)/io.DisplaySize.x,(hi.y-origin.y)/io.DisplaySize.y),IM_COL32(255,255,255,IM_F32_TO_INT8_SAT(ImMin(frostFramePercent*.01f*gain,most))),rounding,flags);
 // Composite once AFTER the complete opaque theme surface. Tinting both the
 // flat fill and paper/wood at90% had reduced10% frost to1% (5% to0.25%).
 // Percent semantics stay literal:10 means a10% contribution from blurred scene.
}
inline bool ResolveFrostMarkers(ImDrawData* data,ImTextureID texture){
 if(!data)return true;
 // Refuse the overlay before any Vulkan call if a marker has no real descriptor.
 if(!texture)for(auto* list:data->CmdLists)for(const auto& draw:list->CmdBuffer)
  if(draw.GetTexID()==frostTextureId)return false;
 if(texture)for(auto* list:data->CmdLists)for(auto& draw:list->CmdBuffer)
  if(draw.GetTexID()==frostTextureId)draw.TexRef=ImTextureRef(texture);
 return true;
}
inline ImVec4 Hex(unsigned h){return ImVec4(float(h>>16&255)/255,float(h>>8&255)/255,float(h&255)/255,1);}
inline float Linear(float v){return v<=.04045f?v/12.92f:std::pow((v+.055f)/1.055f,2.4f);}
inline float Luma(ImVec4 c){return .2126f*Linear(c.x)+.7152f*Linear(c.y)+.0722f*Linear(c.z);}
inline float Contrast(ImVec4 a,ImVec4 b){float x=Luma(a),y=Luma(b);return(ImMax(x,y)+.05f)/(ImMin(x,y)+.05f);}
inline constexpr unsigned CottageInk=0x3B2416,CottageCream=0xFFF0D9;
inline bool LookInk(ImVec4 fill,ImVec4& ink);
inline ImVec4 Ink(ImVec4 fill){
 {ImVec4 look;if(LookInk(fill,look))return look;}
 if(theme==2){
  const ImVec4 text(.910f,.910f,.929f,1),dark(.07f,.06f,.08f,1),light(.96f,.96f,.97f,1);
  if(Contrast(text,fill)>=4.5f)return text;
  const ImVec4 ink=Contrast(dark,fill)>=Contrast(light,fill)?dark:light;
  if(Contrast(ink,fill)>=4.5f)return ink;
 }
 if(theme==1)return Contrast(Hex(CottageInk),fill)>=4.5f?Hex(CottageInk):Hex(CottageCream);
 return Luma(fill)>.179f?Hex(0):Hex(0xFFFFFF);
}
struct Palette{unsigned chrome,body,well,raised,input,border,text,secondary,accent,button,hover,selected,hint;};
inline constexpr Palette palettes[3]={
 {0xF0E4EC,0xF7EAF1,0xEADCE6,0xF2E3EC,0xFAF3F7,0xCCBAC5,0x212023,0x514B53,0x9CACCC,0xBCC9DF,0xACBAD5,0xCBD5E5,0xD690AF},
 // Owner 2695/2696 + 2701: painted red wood, cream reading panes, gold trim.
 {0x9A3D31,0xF1CA95,0xF7BF7B,0xF1CA95,0xF7BF7B,0xE48628,0x3B2416,0x4F3320,0xE48628,0xE48628,0xF9AE4D,0xE48628,0xF9AE4D},
 {0x0B0B0D,0x161618,0x202024,0x2B2B31,0x202024,0x2E2E34,0xE8E8ED,0x97979F,0xE6B34D,0x2B2B31,0x37373F,0x2B2B31,0xFACE6B}
};
#include "ui_theme_look.h"
inline const Palette& P(){return lookOn?looks[theme].p:palettes[theme];}
// Label ink for any fill: the theme's own text ink where it reads, else white or near-black, whichever reads better.
inline bool LookInk(ImVec4 fill,ImVec4& ink){
 if(!lookOn)return false;
 const ImU32 rgb=ImGui::ColorConvertFloat4ToU32(fill)|IM_COL32_A_MASK;
 auto is=[&](unsigned h){return rgb==ImGui::ColorConvertFloat4ToU32(Hex(h));};
 // A raised button has its own ink. A danger button that is flat like the others is told by its words.
 if(L().onTop&&(is(P().selected)||is(L().dangerPlate))){
  ink=Hex(is(P().selected)?L().onInk:L().danger);if(Contrast(ink,fill)>=4.5f)return true;
 }
 ink=Hex(P().text);if(Contrast(ink,fill)>=4.5f)return true;
 const ImVec4 light(1,1,1,1),dark=Hex(0x120F14);
 ink=Contrast(light,fill)>=Contrast(dark,fill)?light:dark;return true;
}
// A greyed button (Envy 12-22): one look everywhere, solid, never see-through, because its words are read while it
// is grey (the Pay button waits 0.7 s). Plate = the live fill with most of its colour taken out, moved toward the
// page; ink = the quiet ink, pushed until it reads at 4.7:1 or better; edge = a line between the two.
struct Greyed{ImVec4 plate,ink,edge;};
inline Greyed GreyedLook(ImVec4 live,ImVec4 page,ImVec4 quiet){
 const float y=.2126f*live.x+.7152f*live.y+.0722f*live.z;
 Greyed g{ImLerp(ImLerp(live,ImVec4(y,y,y,1),.70f),page,.65f),quiet,quiet};
 g.plate.w=g.ink.w=1;
 const float d=Contrast(g.plate,ImVec4(0,0,0,1))>Contrast(g.plate,ImVec4(1,1,1,1))?-1.f/255:1.f/255;
 for(int n=0;n<255&&Contrast(g.ink,g.plate)<4.7f;++n){
  g.ink.x=ImClamp(g.ink.x+d,0.f,1.f);g.ink.y=ImClamp(g.ink.y+d,0.f,1.f);g.ink.z=ImClamp(g.ink.z+d,0.f,1.f);
 }
 g.edge=ImLerp(g.plate,g.ink,.40f);return g;
}
inline Greyed GreyedButton(){return GreyedLook(Hex(P().button),Hex(lookOn&&L().line&&!L().bar?L().line:P().body),Hex(P().secondary));}
// The marks on a title bar (minimize, maximize, X). rest = their ink on the bar itself; under the mouse they stand on
// the hover plate, where Cottage's cream is as good as gone (1.7:1), so there the ink is picked for the plate.
inline ImVec4 MarkInk(ImVec4 rest,bool hovered,ImVec4 plate){
 return hovered&&Contrast(rest,plate)<4.5f?Ink(plate):rest;
}
// The thin trims of a login page that is not the look's own (UiLook::HasLogin).
inline ImVec4 LoginTrim(){return Hex(lookOn&&L().bar?P().accent:P().hint);}
inline ImVec4 TitleInk(){if(lookOn)return Hex(L().titleInk);return theme==1?Hex(CottageCream):ImGui::GetStyleColorVec4(ImGuiCol_Text);}
inline ImVec4 Surface(unsigned h){return Hex(h);}
inline ImVec4 CottageContrast(ImVec4 c,ImVec4 ink){
 // Grain must not wash cream title text into red, or darken a gold label bed.
 // Preserve hue and choose the smallest bounded lightness correction.
 for(int n=0;n<255 && Contrast(ink,c)<4.7f;++n){
  float d=Luma(ink)>Luma(c)?-1.f/255:1.f/255;
  c.x=ImClamp(c.x+d,0.f,1.f);c.y=ImClamp(c.y+d,0.f,1.f);c.z=ImClamp(c.z+d,0.f,1.f);
 }return c;
}
// Preserve semantic families. Green status becomes the theme's information ink;
// danger and warning remain distinct and meet contrast on the textured backdrop.
inline bool Green(ImVec4 v){
 const float hi=ImMax(v.x,ImMax(v.y,v.z)),lo=ImMin(v.x,ImMin(v.y,v.z)),d=hi-lo;
 if(hi<=0 || d/hi<=.15f)return false;
 float h=hi==v.x?60.f*std::fmod((v.y-v.z)/d,6.f):hi==v.y?60.f*((v.z-v.x)/d+2.f):60.f*((v.x-v.y)/d+4.f);
 if(h<0)h+=360.f;return h>=90.f&&h<=160.f;
}
inline bool Red(ImVec4 v){return v.x>v.y*1.6f && v.x>v.z*1.8f;}
inline bool Same(ImVec4 a,float r,float g,float b){return std::fabs(a.x-r)<.004f&&std::fabs(a.y-g)<.004f&&std::fabs(a.z-b)<.004f;}
// The gold every window uses for who is speaking and for headings. A new look draws both in its own colour, semibold.
inline bool NameInk(ImVec4 source){return lookOn&&Same(source,.9f,.7f,.3f);}
inline ImVec4 TextColor(ImVec4 source){
 if(lookOn){   // help greys (0.3 to 0.6) are quieter than the labels; danger, warning and links each have their ink
  if(NameInk(source))return Hex(P().hint);
  if(Red(source))return Hex(L().danger);
  if(source.x>.35f&&source.y>.25f&&source.z<ImMin(source.x,source.y)*.6f)return Hex(L().warn);
  const float ch=ImMax(source.x,ImMax(source.y,source.z))-ImMin(source.x,ImMin(source.y,source.z));
  return Hex(ch>.15f?L().info:Luma(source)<.40f?P().secondary:P().text);
 }
 if(theme==2)return Green(source)?ImVec4(.91f,.91f,.929f,1):Red(source)?Hex(0xF4A4B2):source;
 if(Red(source))return Hex(theme==0?0x862136:theme==1?0x7A2218:0xF4A4B2);
 if(source.x>.35f&&source.y>.25f&&source.z<ImMin(source.x,source.y)*.6f)
   return Hex(theme==0?0x684116:theme==1?0x68320D:0xDBC0A1);
 float chroma=ImMax(source.x,ImMax(source.y,source.z))-ImMin(source.x,ImMin(source.y,source.z));
 if(chroma>.15f)return Hex(theme==0?0x314766:theme==1?0x3B2416:0xC5ABDD);
 return Hex(P().text);
}
// Window text (UI_COLOR_TEXT). Goth passes source colours through, so the dim hint
// greys (0.5 / 0.4 / 0.3) drew at 3.8:1 or less on the rendered panel (Envy 12-18,
// Duet 139 eye-check; bar 4.5:1). In Goth a near-neutral grey is never dimmer than
// the palette's secondary ink: lift its lightness, keep its tint (every channel moves
// by the same amount, as CottageContrast does). Other themes: TextColor unchanged.
inline ImVec4 WindowTextColor(ImVec4 source){
 ImVec4 c=TextColor(source);
 if(theme!=2||lookOn)return c;
 const float chroma=ImMax(c.x,ImMax(c.y,c.z))-ImMin(c.x,ImMin(c.y,c.z));
 const float want=Luma(Hex(P().secondary));
 if(chroma>.15f||Luma(c)>=want)return c;
 const float d=float(P().secondary>>8&255)/255-(.2126f*c.x+.7152f*c.y+.0722f*c.z);
 c.x=ImClamp(c.x+d,0.f,1.f);c.y=ImClamp(c.y+d,0.f,1.f);c.z=ImClamp(c.z+d,0.f,1.f);
 for(int n=0;n<16&&Luma(c)<want;++n){c.x=ImMin(c.x+1.f/255,1.f);c.y=ImMin(c.y+1.f/255,1.f);c.z=ImMin(c.z+1.f/255,1.f);}
 return c;
}
// Coloured in the old look, but neither picked nor the main thing to do: a link in chat, Freeze, Unfreeze.
inline bool LinkButton(ImVec4 v){return Same(v,.1f,.3f,.5f);}
inline bool Quiet(ImVec4 v){return LinkButton(v)||Same(v,.7f,.5f,.2f)||Same(v,.5f,.5f,.2f);}
inline ImVec4 ChoicePlate(ImVec4 source,bool labelKnown=false,ImVec4 label=ImVec4()){
 if(lookOn){   // a colour = picked / on, a grey = an ordinary button (off), red = danger
  if(Red(source))return Hex(L().dangerPlate);
  if(Quiet(source))return Hex(P().button);
  const float ch=ImMax(source.x,ImMax(source.y,source.z))-ImMin(source.x,ImMin(source.y,source.z));
  const bool on=labelKnown&&(Green(label)||Red(label))?Green(label):ch>.19f;
  return Hex(on?P().selected:P().button);
 }
 if(Red(source))return Hex(theme==0?0xE7C3CC:theme==1?0x9A3D31:0x5C283A);
 const float hi=ImMax(source.x,ImMax(source.y,source.z)),lo=ImMin(source.x,ImMin(source.y,source.z));
 const float y=.2126f*source.x+.7152f*source.y+.0722f*source.z;
 bool selected=Green(source)||(theme==0?(hi-lo>.18f):theme==1?y<.7f:y>.13f);
 if(labelKnown&&(Green(label)||Red(label)))selected=Green(label);
 return Surface(selected?P().selected:(theme==2?P().body:P().raised));
}
// Owner 2712: reduce ONLY photographic grain variation by thirty percent.
inline constexpr float CottageGrainGain=.70f;
// Owner 2714/2715: vertical ONLY in actual transcript regions, never inputs.
inline int solidInputDepth=0;
inline bool IsChatHistory(const char* name){
 return std::strstr(name,"##chat_scroll") || std::strstr(name,"##im_conv_") ||
        std::strstr(name,"##im_msgs_") || std::strstr(name,"##ovl_msgs") ||
        std::strstr(name,"##ellie_scrollback");
}
// NEXT-KIT 2724: text-entry outlines only; fills, materials and other widgets stay unchanged.
inline float EntryEdgeWidth(float scale,bool focused){
 return ImMax(1.f,std::round((focused?3.f:2.f)*scale)-(lookOn?std::round(scale):0.f));   // a new look has a thin line
}
inline float EntryEdgeWorstContrast(ImVec4 edge,ImVec4 panel){
 const float swing=(theme==2?0.f:16.f)/255.f;
 ImVec4 lo=panel,hi=panel;
 lo.x=ImMax(0.f,lo.x-swing);lo.y=ImMax(0.f,lo.y-swing);lo.z=ImMax(0.f,lo.z-swing);
 hi.x=ImMin(1.f,hi.x+swing);hi.y=ImMin(1.f,hi.y+swing);hi.z=ImMin(1.f,hi.z+swing);
 return ImMin(Contrast(edge,lo),Contrast(edge,hi));
}
inline ImVec4 EntryEdgeColor(ImVec4 panel,bool hovered,bool focused){
 static constexpr unsigned normal[3]={0x736179,0x674027,0x97979F};
 static constexpr unsigned hover[3]={0x62536F,0x5B341F,0xE8E8ED};
 static constexpr unsigned focus[3]={0x425A84,0x542D19,0xFACE6B};
 ImVec4 edge=lookOn?Hex(focused?L().info:hovered?P().secondary:P().border):Hex(focused?focus[theme]:hovered?hover[theme]:normal[theme]);
 if(EntryEdgeWorstContrast(edge,panel)>=(lookOn?2.9f:3.5f))return edge;
 // Resolve against the current panel role, not just light/dark theme identity.
 ImVec4 dark=Hex(theme==1?CottageInk:theme==2?0x161618:0x16121B);
 ImVec4 light=Hex(theme==1?CottageCream:theme==2?0xE8E8ED:0xF3EBFA);
 edge=EntryEdgeWorstContrast(dark,panel)>=EntryEdgeWorstContrast(light,panel)?dark:light;
 if(EntryEdgeWorstContrast(edge,panel)>=3.f)return edge;
 return EntryEdgeWorstContrast(Hex(0),panel)>=EntryEdgeWorstContrast(Hex(0xFFFFFF),panel)?Hex(0):Hex(0xFFFFFF);
}
inline ImVec4 EntryAdjacentPanel(ImGuiWindow* window){
 for(auto* w=window;w;w=w->ParentWindow){
  if(w->Flags&ImGuiWindowFlags_NoBackground)continue;
  ImGuiCol idx=(w->Flags&(ImGuiWindowFlags_Popup|ImGuiWindowFlags_Tooltip))?ImGuiCol_PopupBg:
                (w->Flags&ImGuiWindowFlags_ChildWindow)?ImGuiCol_ChildBg:ImGuiCol_WindowBg;
  ImVec4 c=ImGui::GetStyleColorVec4(idx);if(c.w>.99f)return c;
 }
 return ImGui::GetStyleColorVec4(ImGuiCol_WindowBg);
}
inline void EntryOutline(ImDrawList* dl,ImGuiWindow* parent,const ImRect& frame,ImVec4 adjacent,bool hovered,bool focused){
 float width=EntryEdgeWidth(ImGui::GetStyle().FontScaleMain,focused);
 ImVec2 inset(width*.5f,width*.5f);
 ImVec4 edge=EntryEdgeColor(adjacent,hovered,focused);
 // Draw inside this input frame with the parent's clip; multiline has a child
 // draw list, whose normal content clip would otherwise erase its own outline.
 dl->PushClipRect(parent->ClipRect.Min,parent->ClipRect.Max,false);
 dl->AddRect(ImVec2(frame.Min.x+inset.x,frame.Min.y+inset.y),
             ImVec2(frame.Max.x-inset.x,frame.Max.y-inset.y),
             ImGui::ColorConvertFloat4ToU32(edge),
             ImMax(0.f,ImGui::GetStyle().FrameRounding-width*.5f),0,width);
 dl->PopClipRect();
}
inline std::vector<float> wood;
inline unsigned Hash(unsigned x){x^=x>>16;x*=0x7feb352du;x^=x>>15;x*=0x846ca68bu;x^=x>>16;return x;}
inline float Noise(int x,int y){return float(Hash(unsigned(x&511)+unsigned(y&511)*512)&65535)/32767.5f-1.f;}
inline float Field(int x,int y,bool vertical=false){
 if(theme!=1)return(Noise(x,y)*.75f+Noise(x/2,y/2)*.25f)*2.19089f;
 if(wood.empty()){
  unsigned a=0;int bits=0;wood.reserve(512*512);
  for(const char* p=WoodField;*p;++p){
   int v=*p>='A'&&*p<='Z'?*p-'A':*p>='a'&&*p<='z'?*p-'a'+26:*p>='0'&&*p<='9'?*p-'0'+52:*p=='+'?62:*p=='/'?63:-1;
   if(v<0)continue;a=(a<<6)|unsigned(v);bits+=6;
   if(bits>=8){bits-=8;wood.push_back(float((signed char)((a>>bits)&255))/42.f);}
  }
 }return wood[vertical?size_t(y)*512+x:size_t(x)*512+y];
}
inline std::vector<float> uniformCottageWood;
// Run during UI context initialization, before any frame or theme switch.
inline void PrepareCottagePanelField(){
 if(uniformCottageWood.empty()){
  // Field dispatches by theme; context initialization normally begins in Goth.
  // Decode the unchanged Cottage source on PIN_RENDER, restoring the caller's
  // theme even if allocation fails. No styles, frames or callbacks run here.
  {
   struct RestoreTheme {
    int saved=theme;
    RestoreTheme(){theme=1;}
    ~RestoreTheme(){theme=saved;}
   } originalFieldTheme;
   (void)Field(0,0,false);
  }
  uniformCottageWood=MakeUniformCottageField(wood);
 }
}
inline float CottagePanelField(int x,int y,bool vertical=false){
 PrepareCottagePanelField(); // already cached by CreateContext in the viewer
 return uniformCottageWood[vertical?size_t(y)*512+x:size_t(x)*512+y];
}
inline ImU32 Pixel(unsigned base,bool light,int x,int y,bool vertical=false,bool gothStatusPaper=false,bool originalCottageWood=false){
 if(theme==2&&!gothStatusPaper)return ImGui::ColorConvertFloat4ToU32(Hex(base));
 ImVec4 c=Surface(base);
 float delta=(theme==1&&!originalCottageWood?CottagePanelField(x,y,vertical):Field(x,y,vertical))*(theme==1?6.5f*CottageGrainGain:light?1.f:theme==0?6.5f:1.9f)/255.f;
 c.x=ImClamp(c.x+delta,0.f,1.f);c.y=ImClamp(c.y+delta,0.f,1.f);c.z=ImClamp(c.z+delta,0.f,1.f);
 return ImGui::ColorConvertFloat4ToU32(theme==1?CottageContrast(c,Ink(Hex(base))):c);
}
struct Material{int th;unsigned base;bool light,vertical,gothStatusPaper,originalCottageWood;ImTextureData* tex;};
inline std::vector<Material> materials;
inline ImGuiContext* materialContext=nullptr;
// Call after the renderer backend releases GPU handles, before DestroyContext.
}
#include "ui_theme_look_draw.h"
namespace UiPick {
inline void ForgetMaterials(){UiLook::Forget();for(auto& m:materials){ImGui::UnregisterUserTexture(m.tex);IM_DELETE(m.tex);}materials.clear();materialContext=nullptr;}
inline ImTextureData* Texture(unsigned base,bool light,bool vertical=false,bool gothStatusPaper=false,bool originalCottageWood=false){
 if(materialContext!=GImGui){materials.clear();materialContext=GImGui;}
 for(auto& m:materials)if(m.th==theme&&m.base==base&&m.light==light&&m.vertical==vertical&&m.gothStatusPaper==gothStatusPaper&&m.originalCottageWood==originalCottageWood)return m.tex;
 auto* t=IM_NEW(ImTextureData)();t->Create(ImTextureFormat_RGBA32,512,512);
 auto* px=(ImU32*)t->Pixels;
 for(int y=0;y<512;++y)for(int x=0;x<512;++x)px[y*512+x]=Pixel(base,light,x,y,vertical,gothStatusPaper,originalCottageWood);
 t->UseColors=true;t->UsedRect.x=t->UsedRect.y=0;t->UsedRect.w=t->UsedRect.h=512;
 ImGui::RegisterUserTexture(t);materials.push_back({theme,base,light,vertical,gothStatusPaper,originalCottageWood,t});
 std::printf("[UI-PICK-MATERIAL] cached theme=%d base=%06X strength=%s scan=%s grain=%s\n",theme,base,(light&&theme!=1)?"LIGHT":"MEDIUM",theme==1?"CC0-wood_table_001":"paper",theme==1?(vertical?"VERTICAL":"HORIZONTAL"):"isotropic");
 return t;
}
inline void Paint(ImDrawList* dl,ImVec2 lo,ImVec2 hi,ImU32 fill,float round,bool light=false,bool vertical=false,bool gothStatusPaper=false,bool originalCottageWood=false,float opacity=1){
 // Restore the approved Oct7/d7 paper recipe only at the Goth status call site.
 // Keep the original f6 palette and every other Goth surface unchanged.
 if(lookOn){UiLook::PaintBody(dl,lo,hi,fill,round);return;}
 if(theme==2&&!gothStatusPaper)return;
 if(!GImGui||solidInputDepth>0||((fill>>IM_COL32_A_SHIFT)&255)<250)return;
 unsigned r=(fill>>IM_COL32_R_SHIFT)&255,g=(fill>>IM_COL32_G_SHIFT)&255,b=(fill>>IM_COL32_B_SHIFT)&255;
 auto* tex=Texture((r<<16)|(g<<8)|b,light,vertical,gothStatusPaper,originalCottageWood);
 // Clamp-sampled tiles, one bake/upload per material, no frame-time generation.
 float in=std::ceil(round*.3f);lo.x+=in;lo.y+=in;hi.x-=in;hi.y-=in;
 for(float y=lo.y;y<hi.y;y+=512)for(float x=lo.x;x<hi.x;x+=512){
  ImVec2 end(ImMin(x+512,hi.x),ImMin(y+512,hi.y));
  dl->AddImage(tex->GetTexRef(),ImVec2(x,y),end,ImVec2(0,0),ImVec2((end.x-x)/512,(end.y-y)/512),IM_COL32(255,255,255,int(255*opacity)));
 }
}
inline void WornFrame(ImDrawList* dl,ImVec2 lo,ImVec2 hi){
 if(theme!=1||lookOn)return;
 const ImU32 red=ImGui::ColorConvertFloat4ToU32(Hex(P().chrome));
 Paint(dl,lo,ImVec2(lo.x+4,hi.y),red,0,false,false);
 Paint(dl,ImVec2(hi.x-4,lo.y),hi,red,0,false,false);
 Paint(dl,ImVec2(lo.x,hi.y-4),hi,red,0,false,false);
 // Small breaks in the painted rim reveal warm wood, never decoration over text.
 const ImU32 wear=ImGui::ColorConvertFloat4ToU32(ImVec4(.98f,.68f,.30f,.35f));
 for(int x=8;x<int(hi.x-lo.x)-8;x+=17)
  if(Field(x&511,37,false)>.25f)dl->AddLine(ImVec2(lo.x+x,hi.y-2),ImVec2(lo.x+x+4,hi.y-2),wear,1);
}
// Exact original f6ca40170db2 role colors; approved Oct7 status paper is a separate call-site opt-in.
inline void ApplyOriginalGoth() {
    const int themeId=2;

    ImGuiStyle& style = ImGui::GetStyle();
    ImVec4* c = style.Colors;

    // Per-theme anchors: 5 neutral tiers (chrome -> window -> surface -> raised
    // -> hover), menu-bar tint, 3 accent shades, text pair, border, focus tints,
    // plus `control` (neutral slider/scrollbar marks — the accent is NOT a
    // highlight color, yeuph 2026-07-03) and `selBg` (selected-row fill).
    // The three roles (yeuph): Goth Girl = the dark mode. Baby Girl = the light
    // mode, tongue-in-cheek girly (palette from assets/opengirl_logo.png).
    // Cottage Core = the warm in-between, cozy not muddy.
    ImVec4 n0,n1,n2,n3,hover, menuBg, accent,accentBright,accentPress, text,textDim,border, titleAct,tabSel, control,scroll,check,selBg;
    switch (themeId) {
    case 1: // Cottage Core — warm cream / honey / terracotta. Mid-tone parchment
            // panels, coffee text, terracotta reserved for drag edges & links.
        n0=ImVec4(0.775f,0.705f,0.585f,1); n1=ImVec4(0.855f,0.795f,0.685f,1);
        n2=ImVec4(0.805f,0.740f,0.620f,1); n3=ImVec4(0.740f,0.670f,0.545f,1);
        hover=ImVec4(0.680f,0.605f,0.480f,1);
        menuBg=ImVec4(0.725f,0.645f,0.515f,1);   // warm sand bar (dark coffee text stays readable)
        accent=ImVec4(0.735f,0.420f,0.270f,1); accentBright=ImVec4(0.830f,0.520f,0.360f,1); accentPress=ImVec4(0.600f,0.320f,0.190f,1);
        text=ImVec4(0.235f,0.170f,0.110f,1); textDim=ImVec4(0.465f,0.390f,0.305f,1); border=ImVec4(0.620f,0.545f,0.435f,1);
        titleAct=ImVec4(0.790f,0.720f,0.600f,1); tabSel=ImVec4(0.740f,0.670f,0.545f,1);
        control=ImVec4(0.555f,0.475f,0.375f,1); scroll=ImVec4(0.740f,0.670f,0.545f,1);
        check=ImVec4(0.235f,0.170f,0.110f,1); selBg=ImVec4(0.735f,0.420f,0.270f,0.20f);
        break;
    case 2: // Goth Girl — THE dark mode. True near-blacks, quiet grays for every
            // interactive state; GOLD appears ONLY where you grab things (panel
            // edges, resize, dock preview, drag-drop) and on links/plots.
            // (yeuph 2026-07-03: "yellow stands out too much as a highlight".)
        n0=ImVec4(0.043f,0.043f,0.051f,1); n1=ImVec4(0.086f,0.086f,0.094f,1);
        n2=ImVec4(0.125f,0.125f,0.141f,1); n3=ImVec4(0.169f,0.169f,0.192f,1);
        hover=ImVec4(0.216f,0.216f,0.247f,1);
        menuBg=ImVec4(0.043f,0.043f,0.051f,1);
        accent=ImVec4(0.900f,0.700f,0.300f,1); accentBright=ImVec4(0.980f,0.810f,0.420f,1); accentPress=ImVec4(0.760f,0.560f,0.200f,1);
        text=ImVec4(0.910f,0.910f,0.929f,1); textDim=ImVec4(0.592f,0.592f,0.624f,1); border=ImVec4(0.180f,0.180f,0.204f,1);
        titleAct=ImVec4(0.114f,0.114f,0.129f,1); tabSel=ImVec4(0.169f,0.169f,0.192f,1);
        control=ImVec4(0.420f,0.420f,0.470f,1); scroll=ImVec4(0.169f,0.169f,0.192f,1);   // scroll = the yeuph-locked v-quiet grab
        check=ImVec4(0.980f,0.810f,0.420f,1);    // GOLD checkmarks (yeuph: "I like the way that looked")
        selBg=ImVec4(0.169f,0.169f,0.192f,1.0f);  // selection = raised gray, NOT gold
        break;
    default: // 0: CaliGirl — THE light mode. The v4 Barbie-pink theme with ONE
            // substitution (yeuph 2026-07-03, attempt 3 clarified): only the
            // LIGHTEST near-white pink — the flat window-body background the
            // widgets sit on, and the top/bottom bars — becomes pastel blue.
            // Every other pink stays: blush inputs, pink buttons, pink-gray
            // insets/chrome. Pink panels on a light-blue canvas.
            // Palette: assets/opengirl_logo.png.
        // TWO pinks + TWO blues (yeuph v9): softened bubble gum for buttons/tabs,
        // medium pink interiors, lightest pink kept only on inputs/search bars;
        // canvas blue + a darker turquoise for slider/scrollbar grabs. Deep plum
        // text ("text is a problem" — first pass: more contrast on buttons).
        n1=ImVec4(0.775f,0.870f,0.920f,1);                                       // THE blue: window-body + bars
        n0=ImVec4(0.895f,0.815f,0.865f,1);                                       // interiors/insets = medium pink
        n2=ImVec4(0.935f,0.895f,0.915f,1); n3=ImVec4(0.940f,0.690f,0.815f,1);   // lightest-pink inputs + bubble gum (down a shade)
        hover=ImVec4(0.915f,0.600f,0.750f,1);                                    // bubble gum, one step deeper
        menuBg=ImVec4(0.775f,0.870f,0.920f,1);   // menu bar matches the bars
        accent=ImVec4(0.930f,0.365f,0.660f,1); accentBright=ImVec4(0.965f,0.545f,0.765f,1); accentPress=ImVec4(0.795f,0.245f,0.530f,1);
        text=ImVec4(0.160f,0.095f,0.135f,1); textDim=ImVec4(0.500f,0.400f,0.460f,1); border=ImVec4(0.870f,0.780f,0.830f,1);  // deep plum text (v10 — the gold-text experiment failed contrast, yeuph-confirmed)
        titleAct=ImVec4(0.895f,0.815f,0.865f,1); tabSel=ImVec4(0.940f,0.690f,0.815f,1);
        control=ImVec4(0.630f,0.775f,0.855f,1); scroll=ImVec4(0.630f,0.775f,0.855f,1);   // the SECOND blue: grabs
        check=ImVec4(0.915f,0.600f,0.750f,1);    // bubble gum checkmarks (yeuph)
        selBg=ImVec4(0.930f,0.365f,0.660f,0.18f);
        break;
    }
    auto WA = [](ImVec4 v, float a){ v.w = a; return v; };  // same color, override alpha

    c[ImGuiCol_WindowBg]            = n1;
    c[ImGuiCol_ChildBg]             = n0;                    // inset regions (chat log) read one tier deeper
    c[ImGuiCol_PopupBg]             = n2;                    // OPAQUE — translucent popups bleed the 3D world
    c[ImGuiCol_MenuBarBg]           = menuBg;
    c[ImGuiCol_Border]              = border;
    c[ImGuiCol_BorderShadow]        = ImVec4(0,0,0,0);
    c[ImGuiCol_TitleBg]             = n0;
    c[ImGuiCol_TitleBgActive]       = titleAct;
    c[ImGuiCol_TitleBgCollapsed]    = n0;
    c[ImGuiCol_FrameBg]             = n2;
    c[ImGuiCol_FrameBgHovered]      = n3;
    c[ImGuiCol_FrameBgActive]       = selBg;
    c[ImGuiCol_Button]              = n3;
    c[ImGuiCol_ButtonHovered]       = hover;                 // hover = tier step, NOT accent
    c[ImGuiCol_ButtonActive]        = n2;                    // press sinks a tier
    c[ImGuiCol_Header]              = selBg;                 // selected rows (per-theme: gray in Goth Girl)
    c[ImGuiCol_HeaderHovered]       = hover;
    c[ImGuiCol_HeaderActive]        = hover;
    c[ImGuiCol_Tab]                 = n1;
    c[ImGuiCol_TabHovered]          = n3;
    c[ImGuiCol_TabSelected]         = tabSel;
    c[ImGuiCol_TabDimmed]           = n0;
    c[ImGuiCol_TabDimmedSelected]   = n2;
    c[ImGuiCol_TabSelectedOverline]      = ImVec4(0,0,0,0);  // no crescent (yeuph)
    c[ImGuiCol_TabDimmedSelectedOverline]= ImVec4(0,0,0,0);
    c[ImGuiCol_ScrollbarBg]         = ImVec4(0,0,0,0);       // trackless — the panel shows through
    c[ImGuiCol_ScrollbarGrab]       = scroll;
    c[ImGuiCol_ScrollbarGrabHovered]= hover;
    c[ImGuiCol_ScrollbarGrabActive] = WA(text, 0.45f);       // quiet — the accent is not a highlight
    c[ImGuiCol_SliderGrab]          = control;
    c[ImGuiCol_SliderGrabActive]    = WA(text, 0.85f);
    c[ImGuiCol_CheckMark]           = check;                 // per-theme: bubble gum in CaliGirl, white in Goth Girl
    c[ImGuiCol_Separator]           = border;
    c[ImGuiCol_SeparatorHovered]    = WA(accent, 0.60f);
    c[ImGuiCol_SeparatorActive]     = accent;
    c[ImGuiCol_Text]                = text;
    c[ImGuiCol_TextDisabled]        = textDim;
    c[ImGuiCol_InputTextCursor]     = text;
    c[ImGuiCol_TextLink]            = accentBright;
    c[ImGuiCol_ResizeGrip]          = ImVec4(0,0,0,0);       // no corner-triangle clutter; edge resize still works
    c[ImGuiCol_ResizeGripHovered]   = WA(accent, 0.45f);
    c[ImGuiCol_ResizeGripActive]    = WA(accent, 0.80f);
    c[ImGuiCol_PlotLines]           = accent;
    c[ImGuiCol_PlotLinesHovered]    = accentBright;
    c[ImGuiCol_PlotHistogram]       = accent;
    c[ImGuiCol_PlotHistogramHovered]= accentBright;
    c[ImGuiCol_TableHeaderBg]       = n2;
    c[ImGuiCol_TableBorderStrong]   = border;
    c[ImGuiCol_TableBorderLight]    = WA(border, 0.55f);
    c[ImGuiCol_TableRowBg]          = ImVec4(0,0,0,0);
    c[ImGuiCol_TableRowBgAlt]       = WA(text, 0.03f);
    c[ImGuiCol_TreeLines]           = WA(border, 0.70f);
    c[ImGuiCol_DragDropTarget]      = accentBright;          // drag affordance — accent earns its place here
    c[ImGuiCol_NavCursor]           = WA(text, 0.40f);
    c[ImGuiCol_NavWindowingHighlight]= WA(text, 0.60f);
    c[ImGuiCol_NavWindowingDimBg]   = ImVec4(0,0,0,0.50f);
    c[ImGuiCol_ModalWindowDimBg]    = ImVec4(0,0,0,0.55f);
    c[ImGuiCol_DockingPreview]      = WA(accent, 0.50f);
    c[ImGuiCol_DockingEmptyBg]      = n0;
    c[ImGuiCol_TextSelectedBg]      = WA(accent, 0.32f);
}

// A row, link or tab under the mouse: between the box and the picked fill, so it differs from both.
inline ImVec4 RowHover(){if(lookOn&&L().rowHover)return Hex(L().rowHover);ImVec4 c=ImLerp(Hex(P().raised),Hex(P().selected),.6f);c.w=1;return c;}
// A menu name under the mouse or open, on the menu bar: the picked fill where the menu ink reads on it, else a darker bar.
inline ImVec4 MenuHover(){
 if(Contrast(Hex(L().menuInk),Hex(P().selected))>=4.5f)return Hex(P().selected);
 ImVec4 c=ImLerp(Hex(P().chrome),Hex(0),.3f);c.w=1;return c;
}
inline void Apply(int id){
 theme=ImClamp(id,0,2);lookOn=lookWanted&&lookHas[theme];partsOn=lookWanted;
 // The old CaliGirl and CottageGirl leave some roles at Goth's colours, those the viewer starts with. Put them back first,
 // or the theme that was on before, with its new look, would stay in them.
 if(!lookOn)ApplyOriginalGoth();
 if(theme==2&&!lookOn)return;
 auto* c=ImGui::GetStyle().Colors;const auto& p=P();
 const unsigned line=lookOn&&L().line?L().line:p.border,rowPick=lookOn&&L().rowPick?L().rowPick:p.selected;
 c[ImGuiCol_WindowBg]=Surface(p.body);c[ImGuiCol_ChildBg]=Surface(lookOn?p.well:theme==1?p.body:p.chrome);c[ImGuiCol_PopupBg]=Surface(p.raised);
 c[ImGuiCol_TitleBg]=c[ImGuiCol_TitleBgActive]=c[ImGuiCol_TitleBgCollapsed]=Surface(p.chrome);
 c[ImGuiCol_MenuBarBg]=Surface(p.chrome);c[ImGuiCol_Border]=Hex(line);c[ImGuiCol_BorderShadow]=ImVec4(0,0,0,0);
 c[ImGuiCol_Text]=Hex(p.text);c[ImGuiCol_TextDisabled]=Hex(p.secondary);c[ImGuiCol_InputTextCursor]=Hex(p.text);
 c[ImGuiCol_FrameBg]=Surface(p.input);c[ImGuiCol_FrameBgHovered]=Surface(p.raised);c[ImGuiCol_FrameBgActive]=Surface(p.selected);
 c[ImGuiCol_Button]=Hex(p.button);c[ImGuiCol_ButtonHovered]=Hex(p.hover);c[ImGuiCol_ButtonActive]=Hex(p.hover);
 c[ImGuiCol_Header]=Surface(rowPick);c[ImGuiCol_HeaderHovered]=lookOn?RowHover():Surface(p.raised);c[ImGuiCol_HeaderActive]=Surface(rowPick);
 c[ImGuiCol_Tab]=Surface(p.raised);c[ImGuiCol_TabHovered]=lookOn&&L().onTop?RowHover():Surface(p.selected);c[ImGuiCol_TabSelected]=Surface(p.selected);
 c[ImGuiCol_TabDimmed]=Surface(p.body);c[ImGuiCol_TabDimmedSelected]=Surface(p.raised);
 c[ImGuiCol_TabSelectedOverline]=c[ImGuiCol_TabDimmedSelectedOverline]=Hex(p.hint);
 c[ImGuiCol_CheckMark]=Hex(p.text);c[ImGuiCol_SliderGrab]=Hex(p.accent);c[ImGuiCol_SliderGrabActive]=Hex(p.hint);
 c[ImGuiCol_ScrollbarBg]=ImVec4(0,0,0,0);c[ImGuiCol_ScrollbarGrab]=Hex(lookOn&&L().scroll?L().scroll:p.border);
 c[ImGuiCol_ScrollbarGrabHovered]=Hex(lookOn&&L().scroll?p.hint:p.accent);c[ImGuiCol_ScrollbarGrabActive]=Hex(p.hint);
 c[ImGuiCol_Separator]=Hex(line);c[ImGuiCol_SeparatorHovered]=c[ImGuiCol_SeparatorActive]=Hex(p.hint);
 c[ImGuiCol_TableHeaderBg]=Surface(p.well);c[ImGuiCol_TableBorderStrong]=c[ImGuiCol_TableBorderLight]=Hex(line);
 c[ImGuiCol_TableRowBg]=c[ImGuiCol_TableRowBgAlt]=ImVec4(0,0,0,0);
 c[ImGuiCol_TextLink]=Hex(lookOn?L().info:p.text);c[ImGuiCol_TextSelectedBg]=Surface(p.selected);
 c[ImGuiCol_ResizeGrip]=ImVec4(0,0,0,0);c[ImGuiCol_ResizeGripHovered]=c[ImGuiCol_ResizeGripActive]=Hex(p.hint);
 c[ImGuiCol_NavCursor]=Hex(p.hint);c[ImGuiCol_DockingPreview]=Hex(p.accent);
 if(lookOn){   // roles the old Cali / Cottage left at whatever the theme before them had
  // No line on the picked tab: with round tabs it bends into a crescent, and the fill already tells it apart.
  c[ImGuiCol_TabSelectedOverline]=c[ImGuiCol_TabDimmedSelectedOverline]=ImVec4(0,0,0,0);
  auto thin=[](unsigned h,float a){ImVec4 v=Hex(h);v.w=a;return v;};
  c[ImGuiCol_CheckMark]=Hex(theme==2?p.hint:p.text);c[ImGuiCol_DockingEmptyBg]=Hex(p.chrome);c[ImGuiCol_DragDropTarget]=Hex(p.hint);
  c[ImGuiCol_TreeLines]=thin(line,.70f);c[ImGuiCol_TableBorderLight]=thin(line,.55f);c[ImGuiCol_DockingPreview]=thin(p.accent,.50f);
  c[ImGuiCol_PlotLines]=Hex(p.accent);
  // A progress bar has body text on its filled part.
  c[ImGuiCol_PlotHistogram]=Hex(L().bar?p.selected:p.accent);c[ImGuiCol_PlotLinesHovered]=c[ImGuiCol_PlotHistogramHovered]=Hex(p.hint);
  c[ImGuiCol_ModalWindowDimBg]=c[ImGuiCol_NavWindowingDimBg]=ImVec4(0,0,0,.50f);c[ImGuiCol_NavWindowingHighlight]=thin(p.text,.60f);
 }
}
}
