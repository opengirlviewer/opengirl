// CPU-only: renders the production Haskell wire fixture with the production
// Context, fonts and ImGui hit rectangles; never initializes Vulkan or a window.
#include "../renderer_c_api.h"
#include "../ui_components.h"
#include <fstream>
#include <vector>
#include <random>
#include <cstdio>
#include <cstdlib>
#include <cstring>
struct Item{uint32_t id;ImRect box;ImGuiID nativeId;};
static void check(bool ok,const char* why){if(!ok){std::fprintf(stderr,"FAIL %s\n",why);std::exit(2);}}
static bool geometry(const std::vector<Item>& items,float width,float scale){
 bool menu=false;for(size_t i=0;i<items.size();++i){
  const auto& b=items[i].box;
  if(b.Min.x<-.02f||b.Max.x>width+.02f||std::abs(b.Min.y-(std::floor(35*scale)+2*scale))>1.01f||std::abs(b.GetHeight()-26*scale)>.02f)return false;
  if(items[i].id==7058)menu=b.GetWidth()>=26*scale&&std::abs(b.Max.x-(width-10*scale))<.02f;
  for(size_t j=0;j<i;++j)if(b.Overlaps(items[j].box))return false;
 }return menu;
}
int main(int argc,char** argv){
 check(argc>=2,"fixture.bin [--negative-overflow|--negative-focus|--negative-layout]");
 std::ifstream f(argv[1],std::ios::binary|std::ios::ate);check(bool(f),"Haskell production wire readable");
 auto bytes=f.tellg();check(bytes>0&&bytes%sizeof(UICommand_C)==0,"wire size");
 std::vector<UICommand_C> base(size_t(bytes)/sizeof(UICommand_C));f.seekg(0);f.read((char*)base.data(),bytes);
 const std::string negative=argc>2?argv[2]:"";
 ImGui::CreateContext();auto& io=ImGui::GetIO();io.IniFilename=io.LogFilename=nullptr;io.DeltaTime=1.f/60;
 io.BackendFlags|=ImGuiBackendFlags_RendererHasTextures;io.ConfigFlags|=ImGuiConfigFlags_NavEnableKeyboard;
 ImFont* body=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/segoeui.ttf",20);
 ImFont* bold=io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/seguisb.ttf",20);check(body&&bold,"actual native fonts");
 std::mt19937 rng(3461);std::vector<Item> items;std::vector<UIEvent_C> events;unsigned renderOrdinal=0;bool retainedFailureObserved=false;
 // Region capture (lane-ALPHA 10-25): the region item's box + what it draws, the clock text to force,
 // and the pre-10-25 layout/draw switch (NEGCTL + before/after report).
 // themeNow >= 0: this theme instead of a random one. moneyDigits > 0: a balance of that many digits, whatever `digits` is
 // (a new look gives the balance the room its own length needs, so its slot may only change with the balance).
 int themeNow=-1;unsigned moneyDigits=0;
 std::string clockOverride;bool legacyRender=false;ImRect regionBox;bool regionSeen=false;std::string regionName;
 unsigned regionDraws=0,regionNatural=0,regionShortenable=0,negInkOnly=0,negAdvanceExact=0;
 std::vector<std::string> report;
 auto render=[&](float width,float scale,unsigned digits,bool maxCase){
  ++renderOrdinal;auto commands=base;items.clear();events.clear();io.DisplaySize=ImVec2(width,2160);regionSeen=false;report.clear();
  ImGui::GetStyle()=ImGuiStyle();UiPick::Apply(themeNow<0?int(rng()%3):themeNow);ImGui::GetStyle().ScaleAllSizes(1.5f*scale);ImGui::GetStyle().FontScaleMain=scale;
  for(auto& c:commands){
   if(c.type==UI_SET_WINDOW_SIZE){c.f[0]=width;c.f[1]=30*scale;}
   if(c.type==UI_SET_WINDOW_POS){c.f[0]=0;c.f[1]=35*scale;}
   if(c.type==UI_COMPONENT&&int(c.f[0])==UiKit::KitStatusBegin)c.f[1]=scale;
   if(c.type==UI_COMPONENT&&int(c.f[0])==UiKit::KitStatusText&&(int(c.f[1])==3||int(c.f[1])==4)){
    std::string text=c.text;auto tab=text.find('\t');check(tab!=std::string::npos,"numeric fixture has units");
    std::string number(int(c.f[1])==4&&moneyDigits?moneyDigits:maxCase?19:digits,'9');text=int(c.f[1])==3?number+text.substr(tab):text.substr(0,tab+1)+number;
    std::snprintf(c.text,sizeof(c.text),"%s",text.c_str());
   }
   if(c.type==UI_COMPONENT&&int(c.f[0])==UiKit::KitStatusButton&&(c.id==7059||c.id==7023))c.f[3]=maxCase?999999:float(rng()%10000);
   if(!clockOverride.empty()&&c.type==UI_COMPONENT&&int(c.f[0])==UiKit::KitStatusText&&int(c.f[1])==0&&std::strstr(c.text," SLT"))
    std::snprintf(c.text,sizeof(c.text),"%s",clockOverride.c_str());
  }
  ImGui::NewFrame();std::vector<ImRect> metricBoxes;UiKit::Context kit;kit.legacyStatus=legacyRender;UIEvent_C output[64]{};uint32_t n=0;char input[256]{},last[256]{};
  for(auto& c:commands)switch(c.type){
   case UI_SET_WINDOW_POS:ImGui::SetNextWindowPos(ImVec2(c.f[0],c.f[1]),ImGuiCond_Always);break;
   case UI_SET_WINDOW_SIZE:ImGui::SetNextWindowSize(ImVec2(c.f[0],c.f[1]),ImGuiCond_Always);break;
   case UI_BEGIN_WINDOW:ImGui::Begin(c.text,nullptr,ImGuiWindowFlags_AlwaysAutoResize|ImGuiWindowFlags_NoSavedSettings|ImGuiWindowFlags_NoTitleBar|ImGuiWindowFlags_NoResize|ImGuiWindowFlags_NoMove|ImGuiWindowFlags_NoScrollbar);break;
   case UI_END_WINDOW:check(std::abs(ImGui::GetWindowHeight()-30*scale)<=1.01f,"bar is exactly one row");ImGui::End();break;
   case UI_COMPONENT:{
    auto op=UiKit::Op(int(c.f[0]));
    const int firstVertex=ImGui::GetWindowDrawList()->VtxBuffer.Size;
    kit.dispatch(c,body,bold,input,last,output,n,64,&c+1,uint32_t(commands.data()+commands.size()-(&c+1)));
    if(op==UiKit::KitStatusText||op==UiKit::KitStatusButton){
     char line[256];
     std::snprintf(line,sizeof(line),"  %s role/id=%d visible=%d x=%.1f w=%.1f text=%s",op==UiKit::KitStatusText?"text  ":"button",
       op==UiKit::KitStatusText?int(c.f[1]):int(c.id),int(kit.lastStatusVisible),kit.lastStatusVisible?ImGui::GetItemRectMin().x:0.f,
       kit.lastStatusVisible?ImGui::GetItemRectSize().x:0.f,c.text);
     report.push_back(line);
    }
    if(op==UiKit::KitStatusText&&int(c.f[1])==2&&kit.lastStatusVisible){
     regionBox=ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());regionSeen=true;regionName=c.text;
     const float room=regionBox.Max.x-(regionBox.Min.x+23*scale);
     const std::string shown=kit.strip.lastRegionShown; // what the strip drew, not a re-derivation
     ++regionDraws;
     // The region's natural width and its layout minimum (ui_components.h: role 2 minimum = 60 x scale).
     const float natural=kit.strip.textWidth(c.text,2);
     if(natural>60*kit.strip.scale+.01f)++regionShortenable;
     // L5 (desk 10-25): a region box at its natural width (no overflow) draws the whole name, at every
     // width, scale and theme (an exact advance test cut "Dore"; an ink-only test cut "Blue Moon Bay").
     if(!legacyRender&&regionBox.GetWidth()>=natural-.01f){
      ++regionNatural;
      check(shown==regionName,"L5 a region box at its natural width draws the whole name");
      // NEGCTL: the two rules L5 replaces, counted on the same boxes (reported; >0 on a fixture whose
      // name trips them shows L5 discriminates).
      if(UiKit::fitWithEllipsis(regionName,room,[&](const std::string& t){return kit.strip.inkWidth(bold,13,t);})!=regionName)++negInkOnly;
      if(kit.strip.size(bold,13,regionName).x>room)++negAdvanceExact;
     }
     char line[512];
     std::snprintf(line,sizeof(line),"  REGION name=\"%s\" box=%.1f natural=%.1f textRoom=%.1f advance=%.1f ink=%.1f drawn=\"%s\" %s",
       regionName.c_str(),regionBox.GetWidth(),kit.strip.textWidth(c.text,2),room,kit.strip.size(bold,13,regionName).x,kit.strip.inkWidth(bold,13,regionName),
       shown.c_str(),legacyRender?(kit.strip.size(bold,13,regionName).x>room+.01f?"(CLIPPED by the box)":"(whole)"):(shown==regionName?"(whole)":"(ellipsis)"));
     report.push_back(line);
    }
    if(op==UiKit::KitStatusText&&int(c.f[1])==3&&kit.lastStatusVisible){
     const ImRect box(ImGui::GetItemRectMin(),ImGui::GetItemRectMax());metricBoxes.push_back(box);
     if(!maxCase&&digits<=3){
      const auto& vertices=ImGui::GetWindowDrawList()->VtxBuffer;
      float numberRight=-FLT_MAX,unitLeft=FLT_MAX;
      for(int v=firstVertex;v<vertices.Size;++v){
       if(vertices[v].col==kit.strip.ink(true))numberRight=ImMax(numberRight,vertices[v].pos.x);
       if(vertices[v].col==kit.strip.ink(false))unitLeft=ImMin(unitLeft,vertices[v].pos.x);
      }
      check(numberRight>-FLT_MAX&&unitLeft<FLT_MAX,"actual number/unit glyphs emitted");
       const bool tight=unitLeft-numberRight>=-.1f&&unitLeft-numberRight<=3*scale+3;
       const bool retainedFailureCase=renderOrdinal==9&&UiPick::theme==2&&digits==2&&!maxCase&&std::strcmp(c.text,"99\tnearby")==0;
       if(retainedFailureCase)retainedFailureObserved=true;
       if(!tight||retainedFailureCase){
        FILE* trace=tight?stdout:stderr;
        const std::string raw=c.text;const auto tab=raw.find('\t');
        const std::string value=raw.substr(0,tab),unit=raw.substr(tab+1);
        const float reserve=kit.strip.digitSlot(kit.strip.metricDigits(unit));
        const float advance=kit.strip.size(bold,12.5f,value).x;
        unsigned primaryVertices=0,secondaryVertices=0;
        for(int v=firstVertex;v<vertices.Size;++v){
         primaryVertices+=vertices[v].col==kit.strip.ink(true);
         secondaryVertices+=vertices[v].col==kit.strip.ink(false);
        }
        std::fprintf(trace,"[%s] render=%u seed=3461 theme=%d width=%.9g scale=%.9g digits=%u maxCase=%d text=%s gap=%.9g lower=-0.1 upper=%.9g numberRight=%.9g unitLeft=%.9g boxMin=%.9g boxMax=%.9g reserve=%.9g advance=%.9g numberLogicalX=%.9g advanceBasedUnitX=%.9g bodyPx=%.9g boldPx=%.9g bodyEm=%.9g boldEm=%.9g primary=0x%08x secondary=0x%08x primaryVertices=%u secondaryVertices=%u\n",
          tight?"SB1-GLYPH-WITNESS":"SB1-GLYPH-FAIL",renderOrdinal,UiPick::theme,width,scale,digits,int(maxCase),c.text,unitLeft-numberRight,3*scale+3,numberRight,unitLeft,box.Min.x,box.Max.x,reserve,advance,box.Min.x+reserve-advance,box.Min.x+reserve+3*scale,
          UiKit::fontPixels(body,11.5f*scale),UiKit::fontPixels(bold,12.5f*scale),UiKit::emScale(body),UiKit::emScale(bold),kit.strip.ink(true),kit.strip.ink(false),primaryVertices,secondaryVertices);
        for(auto* face:{body,bold}){
         const auto* config=face->Sources[0];const auto* data=static_cast<const unsigned char*>(config->FontData);
         uint64_t hash=14695981039346656037ull;
         for(int j=0;j<config->FontDataSize;++j){hash^=data[j];hash*=1099511628211ull;}
         std::fprintf(trace,"[SB1-FONT] role=%s path=C:/Windows/Fonts/%s bytes=%d fontNo=%d fnv1a64=%016llx\n",
           face==body?"body":"bold",face==body?"segoeui.ttf":"seguisb.ttf",config->FontDataSize,config->FontNo,(unsigned long long)hash);
        }
       }
       check(tight,
         "actual glyph value-unit gap stays tight (fixed slot slack precedes value)");
     }
    }
    if((op==UiKit::KitStatusText||op==UiKit::KitStatusButton)&&kit.lastStatusVisible){
     Item item{op==UiKit::KitStatusButton?c.id:0,ImRect(ImGui::GetItemRectMin(),ImGui::GetItemRectMax()),ImGui::GetItemID()};
     if(c.id==7058){
      if(negative=="--negative-focus")GImGui->LastItemData.ItemFlags|=ImGuiItemFlags_NoNav;
      check(!(GImGui->LastItemData.ItemFlags&ImGuiItemFlags_NoNav),"menu remains in keyboard navigation");
      check(item.nativeId!=0,"pinned menu has real focusable control ID");
      ImGui::SetNavID(item.nativeId,ImGuiNavLayer_Main,0,ImRect(ImVec2(item.box.Min.x-ImGui::GetWindowPos().x,item.box.Min.y-ImGui::GetWindowPos().y),ImVec2(item.box.Max.x-ImGui::GetWindowPos().x,item.box.Max.y-ImGui::GetWindowPos().y)));
      check(GImGui->NavId==item.nativeId,"menu keyboard focus reaches actual native control");
     }items.push_back(item);
    }break;
   }
   case UI_TOOLTIP:break;
   default:check(false,"unexpected wire opcode");
  }
  for(size_t i=1;i<metricBoxes.size();++i)
   check(metricBoxes[i].Min.x-metricBoxes[i-1].Max.x>=10*scale-.02f,
     "actual metric hit rectangles have larger inter-group gap");
  events.assign(output,output+n);ImGui::Render();
  for(auto* t:ImGui::GetPlatformIO().Textures)if(t->Status==ImTextureStatus_WantCreate||t->Status==ImTextureStatus_WantUpdates){t->SetTexID(1);t->SetStatus(ImTextureStatus_OK);}
  if(negative=="--negative-overflow"&&!items.empty())items.back().box.Max.x=width+20;
  if(negative=="--negative-layout"&&!items.empty()){items.back().box.Min.y+=30*scale;items.back().box.Max.y+=30*scale;}
  check(geometry(items,width,scale),"one row, no overlap, contained rectangles, pinned visible menu");
 };
 // Desk report (lane-ALPHA 10-25): one measured frame of the production wire at <width> <scale>, the
 // new layout or the pre-10-25 one, listing every status item and what the region draws.
 if(negative=="--report"){
  check(argc>=6,"--report <width> <scale> <legacy 0|1>");
  const float w=std::strtof(argv[3],nullptr),sc=std::strtof(argv[4],nullptr);legacyRender=std::atoi(argv[5])!=0;
  render(w,sc,3,false);render(w,sc,3,false); // warm the atlas, then the measured frame
  std::printf("REPORT width=%.0f scale=%.2f layout=%s\n",w,sc,legacyRender?"before(legacy clamp, clipped name)":"after(overflow-only + give-back, ink ellipsis)");
  for(auto& l:report)std::puts(l.c_str());
  UiPick::ForgetMaterials();ImGui::DestroyContext();return 0;
 }
 // Warm font atlas, then 12,000 width x scale x digit draws. Deliberately hit
 // minimum and non-integral scale thresholds, not only common desktop sizes.
 render(1920,1,1,false);render(1920,1,1,false);
 for(unsigned i=0;i<12000;++i){
  float scale=(50+float(rng()%251))/100;float width=(i%19==0?64.f:64+float(rng()%8000))*scale;
  render(width,scale,1+rng()%10,i%11==0);
 }
 check(retainedFailureObserved,"recorded BoxName glyph failure case remains covered");
 // Width/height and live digit changes cannot change visible slot positions.
 // One theme at a time from here on: a player's theme doesn't change between two frames, and the looks set their words differently.
 for(themeNow=0;themeNow<3;++themeNow){
 moneyDigits=UiPick::lookWanted&&UiPick::lookHas[themeNow]?5:0;
 render(3840,1,1,false);auto small=items;render(3840,1,9,true);
 check(items.size()==small.size(),"digits never change admission");
 for(size_t i=0;i<items.size();++i)check(items[i].box.Min.x==small[i].box.Min.x&&items[i].box.Max.x==small[i].box.Max.x,"numeric/badge slots are stable");
 // Actual synthetic input: music right-click emits right event only; left-click
 // still emits the original mute action. Both are the real production control.
 io.AddMousePosEvent(-1,-1);
 auto music=[&](){for(auto& i:items)if(i.id==7012)return i.box.GetCenter();check(false,"music visible");return ImVec2();};
 io.AddMousePosEvent(music().x,music().y);render(3840,1,1,false);
 io.AddMouseButtonEvent(ImGuiMouseButton_Right,true);render(3840,1,1,false);
 check(events.size()==1&&events[0].id==7012&&events[0].type==EVT_BUTTON_RIGHT_CLICKED,"actual MUSIC right click");
 io.AddMouseButtonEvent(ImGuiMouseButton_Right,false);render(3840,1,1,false);
 io.AddMouseButtonEvent(ImGuiMouseButton_Left,true);render(3840,1,1,false);
 io.AddMouseButtonEvent(ImGuiMouseButton_Left,false);render(3840,1,1,false);
 check(events.size()==1&&events[0].id==7012&&events[0].type==EVT_BUTTON_CLICKED,"actual MUSIC left click retained");
 }
 check(!UiFrost::schedule(0,true)&&!UiFrost::schedule(10,false)&&UiFrost::schedule(5,true)&&UiFrost::clampPercent(NAN)==0,"frost scheduler policy");
 check(UiFrost::clampPercent(25)==20&&UiFrost::clampPercent(-3)==0&&UiFrost::clampPercent(7.4f)==7&&UiFrost::clampPercent(10.5f)==11
       &&UiFrost::kDefaultPercent==10,"frost 0..20 integer policy, default 10");
 // L4 NO JITTER (lane-ALPHA 10-25, Envy): the region takes back whatever the bar leaves free, so its
 // box must not move with live text: every clock minute x metric digit counts 1..10, at the live-leg
 // window (client 1136 px) and two fullscreen widths, at UI scale 1 and 1.25.
 unsigned l4=0;
 for(themeNow=0;themeNow<3;++themeNow)for(float w:{1136.f,1920.f,2560.f})for(float sc:{1.f,1.25f}){
  moneyDigits=UiPick::lookWanted&&UiPick::lookHas[themeNow]?5:0;
  clockOverride.clear();render(w,sc,1,false);check(regionSeen,"L4 region visible");const ImRect ref=regionBox;
  for(unsigned m=0;m<1440;++m){
   char t[16];std::snprintf(t,sizeof t,"%02u:%02u SLT",m/60,m%60);clockOverride=t;render(w,sc,1+m%10,false);
   check(regionSeen&&regionBox.Min.x==ref.Min.x&&regionBox.Max.x==ref.Max.x,"L4 region box moved with the clock or metric digits");++l4;
  }
 }
 clockOverride.clear();themeNow=-1;moneyDigits=0;
 // Whether this font's digits are tabular: if they are, a live-measured clock could not move the bar
 // either, so the clock reserve is belt-and-braces here (reported, not failed).
 float dmin=FLT_MAX,dmax=0;
 {UiKit::StatusStrip probe;probe.scale=1;probe.body=body;probe.bold=bold;
  for(char d='0';d<='9';++d){const float dw=probe.size(body,12.5f,std::string(1,d)).x;dmin=ImMin(dmin,dw);dmax=ImMax(dmax,dw);}}
 std::printf("L4 PASS: %u renders, region box fixed across 1440 clock minutes x digit counts at 1136/1920/2560 x scale 1/1.25; clock digit widths %.3f..%.3f px (%s)\n",
   l4,dmin,dmax,dmax-dmin<.001f?"tabular":"proportional: the reserve is load-bearing");
 // Coverage (Envy 10-25): natural-width boxes always; shortened boxes whenever the name is wider than the
 // region minimum in some render. A name narrower than the minimum (60 px x scale; "Dore") cannot be
 // shortened, so only it is exempt.
 check(regionNatural>0,"L5 exercised natural-width region boxes");
 check(regionShortenable==0||regionDraws>regionNatural,"L5 a name wider than the region minimum was never shortened");
 std::printf("L5 PASS: %u region draws, %u at natural width, all whole, %u shortened (%u draws wider than the minimum); NEGCTL on the natural-width boxes: ink-only rule cuts %u, exact-advance rule cuts %u\n",
   regionDraws,regionNatural,regionDraws-regionNatural,regionShortenable,negInkOnly,negAdvanceExact);
 UiPick::ForgetMaterials();ImGui::DestroyContext();
 std::puts("PASS 12000 actual native layouts; numeric/badge slot invariance; actual glyph value-unit and inter-metric gaps; pinned menu focus; MUSIC right/left click; frost policy; min width=64*scale");
}
