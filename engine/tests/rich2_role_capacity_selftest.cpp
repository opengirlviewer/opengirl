#ifdef NDEBUG
#undef NDEBUG
#endif
#include "../texture_role_plan.h"
#include <map>
#include <cassert>
#include <iostream>
#include <string>
#include <limits>
using TextureRolePlan::canTrackState;
struct Row {unsigned char demanded=1,resident=0;};
static bool oldCapacity(size_t states,size_t){return states<4096;}
int main(int argc,char** argv){
 const bool old=argc==2&&std::string(argv[1])=="--old-capacity";
 if(argc!=1&&!old){std::cerr<<"usage: [--old-capacity]\n";return 2;}
 if(old){
  // Frozen991f predicate, not execution of the old Vulkan DLL.
  // IMAGE4398 supplies the independent native capacity witness.
  if(!oldCapacity(4096,3201)){
   std::cerr<<"FAIL old4096 capacity loses resident role tracking: states4096 resident3201\n";return 2;
  }
  return 0;
 }
 assert(canTrackState(4096,3201,4096));
 assert(canTrackState(5935,5935,4096));
 assert(!canTrackState(4096,0,4096));
 assert(!canTrackState(4096+5935,5935,4096));
 assert(canTrackState(4096+5935-1,5935,4096));
 assert(!canTrackState(std::numeric_limits<size_t>::max(),std::numeric_limits<size_t>::max(),4096));
 assert(canTrackState(std::numeric_limits<size_t>::max()-1,std::numeric_limits<size_t>::max(),4096));
 std::map<unsigned,Row> states;size_t residents=0,peak=0;
 // Synthetic ordinary UUID stream matching the observed population.
 for(unsigned id=1;id<=5935;id++){
  assert(canTrackState(states.size(),residents,4096));states[id]=Row{};
  states[id].resident=1;++residents;peak=std::max(peak,residents);
  assert(states.size()<=4096+peak);
 }
 assert(states.size()==5935);
 // Late numeric demand must not fabricate a numeric-resident bit.
 auto& late=states[5000];late.demanded|=2;assert(late.resident==1);
 assert((late.demanded&~late.resident)==2);late.resident=3;
 for(unsigned id=1;id<=5935;id++){
  auto it=states.find(id);--residents;
  if(TextureRolePlan::keepIntentAfterRetire(it->second.demanded))it->second.resident=0;
  else states.erase(it);
 }
 assert(residents==0&&states.size()==1&&states.at(5000).demanded==3&&states.at(5000).resident==0);
 for(unsigned id=6000;id<106000;id++){
  assert(canTrackState(states.size(),residents,4096));states[id]=Row{};
  ++residents;states[id].resident=1;
  --residents;assert(!TextureRolePlan::keepIntentAfterRetire(states[id].demanded));states.erase(id);
 }
 assert(states.size()==1);
 // Genuine nonresident demand saturation retains conservative fallback.
 for(unsigned id=200000;states.size()<4096;id++)states[id]=Row{3,0};
 assert(!canTrackState(states.size(),0,4096));
 assert(TextureRolePlan::keepIntentAfterRetire(2)&&TextureRolePlan::keepIntentAfterRetire(3));
 assert(!TextureRolePlan::keepIntentAfterRetire(0)&&!TextureRolePlan::keepIntentAfterRetire(1));
 // RICH2 MAT1: numeric-only maps are ONE image; a bake is never numeric-only.
 using TextureRolePlan::roleBatchCode;using TextureRolePlan::residentRolesFor;
 assert(roleBatchCode(1,false)==0&&roleBatchCode(3,false)==1&&roleBatchCode(2,false)==2);
 assert(roleBatchCode(2,true)==1&&roleBatchCode(1,true)==0);
 assert(residentRolesFor(0)==1&&residentRolesFor(1)==3&&residentRolesFor(2)==2);
 for(unsigned char m=1;m<=3;m++){auto r=residentRolesFor(roleBatchCode(m,false));assert((m&~r)==0);}
 std::cout<<"ROLE_CAPACITY PASS mat1_numeric_only actual4398_boundary resident5935 late_numeric retirement100000 genuine_reserve_limit overflow\n";
}
