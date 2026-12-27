#include "../ui_pick_theme.h"
#include <cstdlib>
#include <cstdio>
#include <algorithm>
#include <chrono>
void require(bool ok,const char* what){if(!ok){std::fprintf(stderr,"FAIL %s\n",what);std::exit(1);}}
int main(){
 UiPick::lookWanted=false;   // the contracts of the look before 12-27 (OpenSuite); the new one: ui_theme_look_selftest.cpp
 const int themeBeforeInit=UiPick::theme;
 const auto initStart=std::chrono::steady_clock::now();
 ImGui::CreateContext();
 const double initMs=std::chrono::duration<double,std::milli>(std::chrono::steady_clock::now()-initStart).count();
 require(UiPick::theme==themeBeforeInit,"pre-initialization preserves caller theme");
 require(ImGui::GetFrameCount()==0&&UiPick::uniformCottageWood.size()==512*512,
         "Cottage field complete at context initialization before any frame");
 const auto* initializedField=UiPick::uniformCottageWood.data();
 std::printf("[COTTAGE-INIT] beforeFirstFrameMs=%.6f frameCount=%d field=%zu\n",
             initMs,ImGui::GetFrameCount(),UiPick::uniformCottageWood.size());
 for(int th=0;th<3;++th){
  UiPick::Apply(th);const auto& p=UiPick::P();
  if(th==1){
   const auto coldStart=std::chrono::steady_clock::now();
   (void)UiPick::CottagePanelField(0,0,false);
   const double coldMs=std::chrono::duration<double,std::milli>(std::chrono::steady_clock::now()-coldStart).count();
   require(UiPick::uniformCottageWood.data()==initializedField,"theme switch retains initialized field storage");
   require(coldMs<=30.0,"first Cottage access after initialization stays within 30ms");
   std::printf("[COTTAGE-FIRST-USE] firstUseMs=%.6f field=%zu timing=first-access-after-context-init\n",coldMs,UiPick::uniformCottageWood.size());
  }
  if(th==2){
   auto c=ImGui::GetStyle().Colors;
   auto exact=[](ImVec4 a,ImVec4 b){return a.x==b.x&&a.y==b.y&&a.z==b.z&&a.w==b.w;};
   require(exact(c[ImGuiCol_WindowBg],ImVec4(.086f,.086f,.094f,1)),"original f6 Goth window");
   require(exact(c[ImGuiCol_ChildBg],ImVec4(.043f,.043f,.051f,1)),"original f6 Goth child");
   require(exact(c[ImGuiCol_Button],ImVec4(.169f,.169f,.192f,1)),"original f6 Goth gray controls");
   require(exact(UiPick::Ink(c[ImGuiCol_Button]),c[ImGuiCol_Text]),"new Goth identities use original foreground ink");
   require(exact(c[ImGuiCol_TitleBgActive],ImVec4(.114f,.114f,.129f,1)),"original f6 Goth active chrome");
   require(exact(c[ImGuiCol_TextLink],ImVec4(.980f,.810f,.420f,1)),"original f6 Goth gold link");
   ImDrawList scratch(ImGui::GetDrawListSharedData());auto count=UiPick::materials.size();
   UiPick::Paint(&scratch,ImVec2(0,0),ImVec2(512,512),ImGui::ColorConvertFloat4ToU32(c[ImGuiCol_WindowBg]),0);
   require(scratch.VtxBuffer.Size==0&&UiPick::materials.size()==count,"original Goth draws no paper material");
  }
  for(unsigned base:{p.body,p.chrome,p.well,p.raised}){
   const bool light=base==p.input;
   double sum=0,sq=0;float minimum=100;
   for(int y=0;y<512;++y)for(int x=0;x<512;++x){
    ImVec4 c=ImGui::ColorConvertU32ToFloat4(UiPick::Pixel(base,light,x,y));
    float Y=255*(.2126f*c.x+.7152f*c.y+.0722f*c.z);
    sum+=Y;sq+=double(Y)*Y;
    minimum=std::min(minimum,UiPick::Contrast(c,th==1?UiPick::Ink(UiPick::Hex(base)):UiPick::Hex(p.text)));
    require(!(c.y>c.x*1.1f&&c.y>c.z*1.1f),"no green material");
   }
   double n=512*512,sd=std::sqrt(std::max(0.0,sq/n-(sum/n)*(sum/n)));
   std::printf("theme=%d base=%06X light=%d bodySD=%.4f minTextContrast=%.4f\n",th,base,light,sd,minimum);
   require(minimum>=4.5f,"text contrast on every texture pixel");
   if(th==1)require(sd>=3.0&&sd<=5.5&&UiPick::CottageGrainGain==.70f,"owner reduced photographic grain range");
   else if(!light)require(th==2?(sd<.001):sd>=5,"material visibility range");
   if(light&&th!=1)require(sd<1.6,"LIGHT reading fields");
  }
  for(unsigned base:{p.button,p.hover}){
   require(UiPick::Contrast(UiPick::Ink(UiPick::Hex(base)),UiPick::Hex(base))>=4.5,"button label contrast");
  }
  const ImVec4 on=UiPick::ChoicePlate(UiPick::Hex(0x292930),true,ImVec4(.1f,.7f,.2f,1));
  const ImVec4 off=UiPick::ChoicePlate(UiPick::Hex(0x16161A),true,ImVec4(.7f,.1f,.1f,1));
  require(ImGui::ColorConvertFloat4ToU32(on)!=ImGui::ColorConvertFloat4ToU32(off),"on/off plates remain distinct");
  require(UiPick::Contrast(UiPick::Ink(on),on)>=4.5f&&UiPick::Contrast(UiPick::Ink(off),off)>=4.5f,"choice label contrast");
  ImVec4 danger=UiPick::TextColor(ImVec4(1,.1f,.1f,1));
  require(danger.x>danger.y&&danger.x>danger.z,"danger remains red family");
  require(!UiPick::Green(UiPick::TextColor(ImVec4(.1f,.9f,.1f,1))),"green status maps to themed information ink");
  // Window hint greys (12-18): Goth lifts dim near-neutral greys to its secondary ink's lightness, tint kept;
  // brighter ones untouched; 0/1 keep TextColor exactly.
  for(const ImVec4 src:{ImVec4(.3f,.3f,.3f,1),ImVec4(.4f,.4f,.4f,1),ImVec4(.5f,.5f,.5f,1),ImVec4(.6f,.6f,.6f,1),
                        ImVec4(.3f,.3f,.4f,1),ImVec4(.4f,.4f,.55f,1),ImVec4(.62f,.5f,.6f,1)}){
   const ImVec4 w=UiPick::WindowTextColor(src),t=UiPick::TextColor(src);
   if(th!=2){require(ImGui::ColorConvertFloat4ToU32(w)==ImGui::ColorConvertFloat4ToU32(t),"window text = TextColor outside Goth");continue;}
   for(unsigned base:{p.body,p.well,p.raised,p.input})require(UiPick::Contrast(w,UiPick::Hex(base))>=4.5f,"Goth hint grey contrast on every reading surface");
   if(UiPick::Luma(t)>=UiPick::Luma(UiPick::Hex(p.secondary)))require(ImGui::ColorConvertFloat4ToU32(w)==ImGui::ColorConvertFloat4ToU32(t),"Goth bright grey untouched");
   const float dxy=w.x-w.y,dyz=w.y-w.z,sxy=src.x-src.y,syz=src.y-src.z;
   require(std::fabs(dxy-sxy)<.01f&&std::fabs(dyz-syz)<.01f,"Goth hint lift keeps the tint");
  }
  for(unsigned base:{p.body,p.well,p.raised,p.input})
    for(int y=0;y<512;y+=4)for(int x=0;x<512;x+=4)
      require(UiPick::Contrast(danger,ImGui::ColorConvertU32ToFloat4(UiPick::Pixel(base,base==p.input,x,y)))>=4.5f,"danger contrast on textured reading surface");
  if(th==1){
   auto original=UiPick::wood,normalized=UiPick::uniformCottageWood;
   require(original.size()==512*512&&normalized.size()==original.size(),"complete Cottage field");
   std::sort(original.begin(),original.end());std::sort(normalized.begin(),normalized.end());
   require(original==normalized,"exact original Cottage value histogram");
   for(int i=0;i<512;++i){
    require(UiPick::CottagePanelField(0,i)==UiPick::CottagePanelField(511,i),"Cottage X seam exact");
    require(UiPick::CottagePanelField(i,0)==UiPick::CottagePanelField(i,511),"Cottage Y seam exact");
   }
   for(unsigned base:{p.body,p.chrome,p.well,p.raised,p.button}){
    std::vector<ImU32> oldPixels,newPixels;oldPixels.reserve(512*512);newPixels.reserve(512*512);
    for(int y=0;y<512;++y)for(int x=0;x<512;++x){
     const auto originalPixel=UiPick::Pixel(base,false,x,y,false,false,true);
     ImVec4 reference=UiPick::Surface(base);
     const float delta=UiPick::Field(x,y,false)*(6.5f*UiPick::CottageGrainGain)/255.f;
     reference.x=ImClamp(reference.x+delta,0.f,1.f);reference.y=ImClamp(reference.y+delta,0.f,1.f);reference.z=ImClamp(reference.z+delta,0.f,1.f);
     reference=UiPick::CottageContrast(reference,UiPick::Ink(UiPick::Hex(base)));
     require(originalPixel==ImGui::ColorConvertFloat4ToU32(reference),"original Cottage status pixel route");
     oldPixels.push_back(originalPixel);newPixels.push_back(UiPick::Pixel(base,false,x,y));
    }
    std::sort(oldPixels.begin(),oldPixels.end());std::sort(newPixels.begin(),newPixels.end());
    require(oldPixels==newPixels,"Cottage colour histogram including clamp/quantization");
   }
   for(bool linear:{false,true})for(int axis=0;axis<2;++axis){
    double smallest=1e30,largest=0;
    for(int band=0;band<8;++band){
     double sum=0,square=0,n=0;
     for(int y=0;y<512;++y)for(int x=0;x<512;++x){
      if((axis==0?x:y)/64!=band)continue;
      const ImVec4 c=ImGui::ColorConvertU32ToFloat4(UiPick::Pixel(p.body,false,x,y));
      const double Y=linear?UiPick::Luma(c):255*(.2126*c.x+.7152*c.y+.0722*c.z);
      sum+=Y;square+=Y*Y;++n;
     }
     const double sd=std::sqrt((std::max)(0.,square/n-(sum/n)*(sum/n)));
     smallest=(std::min)(smallest,sd);largest=(std::max)(largest,sd);
    }
    require(smallest>0&&largest/smallest<=1.10,"Cottage eight-band luma uniformity");
   }
   require(UiPick::Texture(p.body,false,false,false,true)!=UiPick::Texture(p.body,false),
           "original Cottage status and normalized panel cache keys distinct");
  }
  if(th==1){
   require(UiPick::Contrast(UiPick::Hex(UiPick::CottageCream),UiPick::Hex(p.chrome))>=4.5f,"cream title ink on painted red");
   for(int y=7;y<512;y+=37)for(int x=11;x<512;x+=41)
    require(UiPick::Field(x,y,true)==UiPick::Field(y,x,false),"role-specific scan transpose preserves photographic field");
  }
  require(UiPick::Contrast(UiPick::Hex(p.text),UiPick::Hex(p.input))>=4.5f,"solid input ink contrast");
  require(UiPick::IsChatHistory("Chat/##chat_scroll")&&UiPick::IsChatHistory("Messages/##im_conv_123"),"actual transcript roles");
  require(!UiPick::IsChatHistory("People/##people_results")&&!UiPick::IsChatHistory("input##1001"),"lists and inputs are not transcripts");
  require(UiPick::Contrast(UiPick::Hex(p.input),UiPick::Hex(p.body))<1.5f,"unframed input negative contrast control");
  const float thin=UiPick::lookOn?1.f:0.f;   // a new look: one pixel thinner
  require(UiPick::EntryEdgeWidth(1,false)==2-thin&&UiPick::EntryEdgeWidth(2,false)==4-2*thin&&
          UiPick::EntryEdgeWidth(1,true)==3-thin&&UiPick::EntryEdgeWidth(2,true)==6-2*thin,"entry edge scales with UI font scale");
  for(unsigned bg:{p.body,p.chrome,p.raised,p.selected}){
   for(int state=0;state<3;++state){
    ImVec4 edge=UiPick::EntryEdgeColor(UiPick::Hex(bg),state==1,state==2);
    require(UiPick::EntryEdgeWorstContrast(edge,UiPick::Hex(bg))>=3.f,"entry edge contrast over highlight/grain range");
    for(int y=0;y<512;y+=4)for(int x=0;x<512;x+=4){
     ImVec4 actual=ImGui::ColorConvertU32ToFloat4(UiPick::Pixel(bg,false,x,y));
     require(UiPick::Contrast(edge,actual)>=3.f,"entry edge contrast against actual baked panel texels");
    }
   }
  }
  auto* first=UiPick::Texture(p.body,false);
  auto count=UiPick::materials.size();
  require(first==UiPick::Texture(p.body,false)&&count==UiPick::materials.size(),"texture cached across frames");
 }
 UiPick::ForgetMaterials();ImGui::DestroyContext();
 ImGui::CreateContext();
 require(ImGui::GetFrameCount()==0&&UiPick::uniformCottageWood.data()==initializedField,
         "context recreation reuses completed field without regeneration");
 ImGui::DestroyContext();
 puts("PASS ui-pick material/contrast/cache contracts");
}
