// A greyed button is read while it is grey (the Pay button waits 0.7 s): measured on the triangles ImGui really emits,
// not on the theme table. CPU only. Fails on a see-through greyed button (CottageGirl 2.7:1, CaliGirl 4.3:1).
#include "../ui_pick_theme.h"
#include "../ui_suite_kit.h"
#include <cstdio>
#include <cstdlib>
static int bad=0;
static void check(bool ok,int th,const char* what,float got=0){if(!ok){++bad;std::fprintf(stderr,"FAIL theme=%d %s (%.2f)\n",th,what,got);}}
static ImVec4 over(ImVec4 top,ImVec4 under){ImVec4 r=ImLerp(under,top,top.w);r.w=1;return r;}
struct Drawn{ImRect box;bool plate=false,pressed=false;ImVec4 fill,ink;};
template<class F> static Drawn draw(F f){
 ImDrawList* dl=ImGui::GetWindowDrawList();const int v0=dl->VtxBuffer.Size;const ImVec2 white=ImGui::GetFontTexUvWhitePixel();
 Drawn d;d.pressed=f();d.box=ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());
 const int v1=dl->VtxBuffer.Size;if(v1<=v0)return d;
 const ImDrawVert& a=dl->VtxBuffer[v0];
 d.plate=a.uv.x==white.x&&a.uv.y==white.y;d.fill=ImGui::ColorConvertU32ToFloat4(a.col);
 d.ink=ImGui::ColorConvertU32ToFloat4(dl->VtxBuffer[v1-1].col);   // the label is drawn last
 return d;
}
// OpenSuite: every greyed button kind and the greyed tile, whose second line says WHY it is greyed.
static void suite(int th){
 UiSuite::Kit kit;ImFont* font=ImGui::GetFont();int clicks=0;auto click=[&](uint32_t){++clicks;};
 struct Case{const char* name;bool tile;int flags;float w,h;const char* text;};
 for(const Case& k:{Case{"small button",false,0,0,0,"Install"},Case{"big button",false,1,420,120,"Open\x1fThe viewer\x1fNot installed yet"},
                    Case{"ask button",false,2,0,0,"New here?"},Case{"quiet button",false,3,0,0,"Refresh"},Case{"link",false,4,0,0,"More"},
                    Case{"tile",true,0,420,60,"?\x1fSoon\x1fMusic\x1fInstall it first"}}){
  UICommand_C c{};c.id=77;c.f[1]=k.w;c.f[2]=k.h;c.f[3]=float(k.flags+16);
  ImDrawList* dl=ImGui::GetWindowDrawList();const int v0=dl->VtxBuffer.Size;const char* e=k.text+std::strlen(k.text);
  if(k.tile)kit.tile(c,k.text,e,font,font,click);else kit.button(c,k.text,e,font,font,click);
  const int v1=dl->VtxBuffer.Size;int seeThrough=0;
  check(v1>v0,th,k.name);if(v1<=v0)continue;
  for(int v=v0;v<v1;++v){const unsigned a=dl->VtxBuffer[v].col>>IM_COL32_A_SHIFT&255;seeThrough+=a>0&&a<255;}
  const bool link=(k.flags&15)==4;   // no plate: it stands on the card
  const ImVec4 under=link?UiPick::Hex(UiSuite::T().card):ImGui::ColorConvertU32ToFloat4(dl->VtxBuffer[v0].col);
  const float read=UiPick::Contrast(ImGui::ColorConvertU32ToFloat4(dl->VtxBuffer[v1-1].col|IM_COL32_A_MASK),under);
  if(!k.tile&&!link){
   const ImVec4 live=UiPick::Hex(UiSuite::T().btn);const float dx=under.x-live.x,dy=under.y-live.y,dz=under.z-live.z;
   const float apart=std::sqrt(dx*dx+dy*dy+dz*dz);check(apart>=.05f,th,"greyed Suite plate looks different from a live one",apart);
  }
  if(k.tile){                        // the small word on the tile ("Soon") is read too
   const ImU32 word=UiSuite::Col(UiSuite::T().pilltx),pill=UiSuite::Col(UiSuite::T().pillbg);bool sawWord=false,sawPill=false;
   for(int v=v0;v<v1;++v){sawWord|=dl->VtxBuffer[v].col==word;sawPill|=dl->VtxBuffer[v].col==pill;}
   check(sawWord&&sawPill,th,"the tile's small word is drawn solid in its own colours");
   const float w=UiPick::Contrast(UiPick::Hex(UiSuite::T().pilltx),UiPick::Hex(UiSuite::T().pillbg));check(w>=4.5f,th,"the tile's small word",w);
  }
  std::printf("theme=%d Suite greyed %s: last line %.2f:1, see-through corners %d\n",th,k.name,read,seeThrough);
  check(seeThrough==0,th,k.name,float(seeThrough));check(read>=4.5f,th,k.name,read);
 }
 check(clicks==0,th,"greyed Suite buttons take no click");
}
int main(){
 const char* pay="Yes, pay L$50";
 for(int th=0;th<3;++th){
  ImGui::CreateContext();auto& io=ImGui::GetIO();io.DisplaySize=ImVec2(800,600);io.DeltaTime=1.f/60;io.IniFilename=nullptr;
  io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.Fonts->AddFontDefault();
  UiPick::Apply(th);ImGui::GetStyle().DisabledAlpha=.55f;
  const ImVec4 page=UiPick::Hex(UiPick::P().body);
  Drawn live,grey,text,fade;bool liveClicked=false,greyClicked=false;
  // Press on the live button (frames 3, 4), then on the greyed one (6, 7).
  for(int frame=0;frame<9;++frame){
   const ImRect at=frame<5?live.box:grey.box;
   if(frame>=2)io.AddMousePosEvent(at.GetCenter().x,at.GetCenter().y);
   if(frame==3||frame==6)io.AddMouseButtonEvent(0,true);
   if(frame==4||frame==7)io.AddMouseButtonEvent(0,false);
   ImGui::NewFrame();ImGui::SetNextWindowPos(ImVec2(0,0));ImGui::SetNextWindowSize(ImVec2(500,400));
   ImGui::Begin("w",nullptr,ImGuiWindowFlags_NoTitleBar);
   auto button=[&](const char* id,bool off){
    ImGui::PushID(id);if(off)ImGui::BeginDisabled();
    ImGui::PushStyleColor(ImGuiCol_Text,th==2?ImGui::GetStyleColorVec4(ImGuiCol_Text):UiPick::Ink(UiPick::Hex(UiPick::P().button)));
    const Drawn d=draw([&]{return ImGui::Button(pay);});
    ImGui::PopStyleColor();if(off)ImGui::EndDisabled();ImGui::PopID();return d;
   };
   live=button("live",false);grey=button("grey",true);
   liveClicked|=live.pressed;greyClicked|=grey.pressed;
   check(ImGui::GetStyle().Alpha==1.f,th,"the fade is put back after the button",ImGui::GetStyle().Alpha);
   ImGui::PushStyleColor(ImGuiCol_Button,ImVec4(0,0,0,0));ImGui::BeginDisabled();
   text=draw([&]{return ImGui::Button("Cancel");});ImGui::EndDisabled();ImGui::PopStyleColor();
   ImGui::PushStyleVar(ImGuiStyleVar_Alpha,.5f);fade=button("fade",true);ImGui::PopStyleVar();
   ImGui::End();
   ImGui::SetNextWindowPos(ImVec2(0,0));ImGui::SetNextWindowSize(ImVec2(790,590));
   if(frame==8){ImGui::Begin("suite",nullptr,ImGuiWindowFlags_NoTitleBar);suite(th);ImGui::End();}
   ImGui::Render();
  }
  const ImVec4 plate=over(grey.fill,page),ink=over(grey.ink,plate),livePlate=UiPick::Hex(UiPick::P().button);
  const float read=UiPick::Contrast(ink,plate),dx=plate.x-livePlate.x,dy=plate.y-livePlate.y,dz=plate.z-livePlate.z;
  const float apart=std::sqrt(dx*dx+dy*dy+dz*dz);
  std::printf("theme=%d greyed label %.2f:1, plate %08X against live %08X (distance %.3f)\n",th,read,
              ImGui::ColorConvertFloat4ToU32(plate),ImGui::ColorConvertFloat4ToU32(livePlate),apart);
  check(read>=4.5f,th,"greyed label contrast",read);
  check(grey.plate&&grey.fill.w==1.f&&grey.ink.w==1.f,th,"greyed plate and label are solid",grey.fill.w);
  check(apart>=.08f,th,"greyed plate looks different from a live one",apart);
  check(grey.box.GetWidth()==live.box.GetWidth()&&grey.box.GetHeight()==live.box.GetHeight()&&grey.box.Min.x==live.box.Min.x,
        th,"greyed button keeps the live one's size and place");
  check(liveClicked,th,"the live button takes the click");check(!greyClicked,th,"the greyed button takes no click");
  const float textRead=UiPick::Contrast(over(text.ink,page),page);
  check(!text.plate&&textRead>=4.5f,th,"greyed text button: no plate, readable",textRead);
  check(std::fabs(fade.fill.w-.5f)<.01f&&std::fabs(fade.ink.w-.5f)<.01f,th,"a fading window still fades its greyed button",fade.fill.w);
  UiPick::ForgetMaterials();ImGui::DestroyContext();
 }
 if(bad){std::fprintf(stderr,"%d checks failed\n",bad);return 1;}
 puts("PASS ui-greyed-button: viewer and Suite, solid, readable, same place, no click");return 0;
}
