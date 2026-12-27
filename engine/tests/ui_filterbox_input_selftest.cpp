// INVSEARCH search / filter boxes (lane-DEVFIX 2026-12-06): FREE, CPU-only, no ImGui.
// The boxes now keep their text (InputTextPersist), so a box that shares a buffer shows another box's text.
//   I  ISOLATION (Envy cond 2): L = the 10 filter boxes, the 3 server-search boxes and every send box.
//      For each id in L: fresh buffers, write a distinct string to that id, check every other id in L is
//      still empty. ANY shared pair inside L = FAIL (send boxes too: Envy's GO 12-06, kSendBoxIds).
//   V  LIVE: liveInput() is exactly On Air 35540-35547 + the 10 filter boxes (every id 0..69999).
//   O  OTHERS: every id without its own storage keeps legacy[id % 16]; filter / send boxes hold 256 bytes.
// NEGCTL: master's get() (frozen below) must FAIL I, with 1001=3001 (Local Chat's draft / Area Search),
// 1001=9305 (Local Chat / group chat #6) and 35000=60904 (Ellie / the login password) among its rows.
#include "../ui_input_buffers.h"
#include <algorithm>
#include <cstdio>
#include <cstring>
#include <iterator>
#include <set>
#include <utility>
#include <vector>

// master @25515947d, engine/ui_input_buffers.h:15-31: storage and get() as they were.
struct MasterBuffers {
 char legacy[16][256]{};
 char people[256]{};
 char outfit_name[256]{};
 char broadcast[8][256]{};
 char about[UiInputs::kAboutBytes]{};
 char im[100][256]{};
 char mapSearch[256]{};
 char* get(uint32_t widget){if(widget==UiInputs::kAboutWidget)return about;if(widget>=35540&&widget<=35547)return broadcast[widget-35540];if(widget>=1100&&widget<1200)return im[widget-1100];if(widget==18010)return mapSearch;return widget==31011?people:widget==32002?outfit_name:legacy[widget%16];}
};

static const uint32_t kFilter[] = {3001,3003,3004,3005,3006,3007,3008,3009,8600,22000};
static const uint32_t kQuery[]  = {15050,16750,18010};
// Send / submit boxes: local chat, chat, group-chat search 9101 (Envy's list), group notice subject + body,
// pay amount, script text box, Ellie, shape name, login account / password / MFA code; IM 1100-1199; group chat 9300-9309.
static const uint32_t kSend[]   = {1001,1002,9101,9462,9463,17050,34100,35000,59944,60902,60904,60906};

static bool isSearch(uint32_t id){
 for(uint32_t f:kFilter)if(f==id)return true;
 for(uint32_t q:kQuery)if(q==id)return true;
 return false;
}
static std::vector<uint32_t> listed(){
 std::vector<uint32_t> L(std::begin(kFilter),std::end(kFilter));
 L.insert(L.end(),std::begin(kQuery),std::end(kQuery));
 L.insert(L.end(),std::begin(kSend),std::end(kSend));
 for(uint32_t i=1100;i<1200;++i)L.push_back(i);
 for(uint32_t i=9300;i<9310;++i)L.push_back(i);
 return L;
}
using Pair=std::pair<uint32_t,uint32_t>;
template<class B> static void isolation(std::set<Pair>& searchShared,std::set<Pair>& sendShared){
 const std::vector<uint32_t> L=listed();
 for(uint32_t a:L){
  B* b=new B();
  char probe[32];std::snprintf(probe,sizeof(probe),"probe-%u",a);
  std::strcpy(b->get(a),probe);
  for(uint32_t o:L){
   if(o==a||b->get(o)[0]==0)continue;
   const Pair p(std::min(a,o),std::max(a,o));
   (isSearch(a)||isSearch(o)?searchShared:sendShared).insert(p);
  }
  delete b;
 }
}
static bool ownStorage(uint32_t id){
 return id==UiInputs::kAboutWidget||(id>=35540&&id<=35547)||(id>=1100&&id<1200)||id==18010||id==31011||id==32002
        ||UiInputs::filterBoxIndex(id)>=0||UiInputs::sendBoxIndex(id)>=0;
}

int main(){
 int f=0;
 std::set<Pair> searchShared,sendShared;
 isolation<UiInputs::Buffers>(searchShared,sendShared);
 for(const Pair& p:searchShared){std::fprintf(stderr,"  FAIL I shared %u=%u\n",p.first,p.second);++f;}
 for(const Pair& p:sendShared){std::fprintf(stderr,"  FAIL I send boxes shared %u=%u\n",p.first,p.second);++f;}
 // V
 int liveCount=0,liveBad=0;
 for(uint32_t id=0;id<70000;++id){
  bool want=(id>=35540&&id<=35547);
  for(uint32_t x:kFilter)want=want||x==id;
  const bool got=UiInputs::liveInput(id);
  liveCount+=got;
  if(got!=want){if(liveBad<8)std::fprintf(stderr,"  FAIL V liveInput(%u)=%d\n",id,int(got));++liveBad;}
 }
 for(uint32_t q:kQuery)if(UiInputs::liveInput(q)){std::fprintf(stderr,"  FAIL V server search %u is live\n",q);++liveBad;}
 f+=liveBad;
 // O
 {
  UiInputs::Buffers* b=new UiInputs::Buffers();
  int bad=0;
  for(uint32_t id=0;id<70000;++id){
   if(ownStorage(id))continue;
   if(b->get(id)!=b->legacy[id%16]){if(bad<8)std::fprintf(stderr,"  FAIL O %u left legacy[%u]\n",id,id%16);++bad;}
  }
  for(uint32_t id:UiInputs::kFilterBoxIds)
   if(UiInputs::Buffers::capacity(id)!=256||b->get(id)<b->filterBox[0]||b->get(id)>b->filterBox[UiInputs::kFilterBoxes-1]){
    std::fprintf(stderr,"  FAIL O filter box %u storage / capacity\n",id);++bad;}
  for(uint32_t id:UiInputs::kSendBoxIds)
   if(UiInputs::Buffers::capacity(id)!=256||b->get(id)<b->sendBox[0]||b->get(id)>b->sendBox[UiInputs::kSendBoxes-1]){
    std::fprintf(stderr,"  FAIL O send box %u storage / capacity\n",id);++bad;}
  delete b;
  f+=bad;
 }
 // NEGCTL
 std::set<Pair> masterSearch,masterSend;
 isolation<MasterBuffers>(masterSearch,masterSend);
 std::set<Pair> masterAll(masterSearch);masterAll.insert(masterSend.begin(),masterSend.end());
 for(const Pair& p:masterAll)std::printf("NEGCTL_MASTER_SHARED %u=%u\n",p.first,p.second);
 for(const Pair& need:{Pair(1001,3001),Pair(1001,9305),Pair(35000,60904)})
  if(!masterAll.count(need)){std::fprintf(stderr,"  FAIL NEGCTL master lacks %u=%u\n",need.first,need.second);++f;}
 if(f){std::fprintf(stderr,"FILTERBOX_INPUT_FAIL failures=%d\n",f);return 1;}
 std::printf("FILTERBOX_INPUT_PASS listed=%zu shared=0 live=%d; NEGCTL master shared=%zu "
             "(1001=3001, 1001=9305, 35000=60904 present)\n",
             listed().size(),liveCount,masterAll.size());
 return 0;
}
