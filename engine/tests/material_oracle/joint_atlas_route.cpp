#define JR_BUILD
#include "joint_atlas_route.h"
#include "joint_recorder_internal.h"
#include <atomic>
#include <cstring>
#include <limits>
namespace {
std::atomic_flag queryBusy=ATOMIC_FLAG_INIT;
struct Guard {
 jr::Prefix prefix{};
 ~Guard(){jr::prefixRelease(prefix);queryBusy.clear(std::memory_order_release);}
};
struct Place { uint64_t producer=0,index=0; const JRRecord* r=nullptr; };
struct Query {
 jr::Prefix& prefix; uint64_t visits=0,reason=0; Place entry{},returned{},completed{},owner{},geometry{};
 JRAtlasRouteV1 row{}; uint64_t hits=0;
 bool fail(uint64_t why){if(!reason)reason=why;return false;}
 const JRRecord* at(uint64_t p,uint64_t i){
  if(reason || ++visits>JR_ATLAS_SCAN_BUDGET){fail(1);return nullptr;}
  auto r=jr::prefixAt(prefix,p,i);if(!r)fail(2);return r;
 }
 template<class F> bool scan(F f){
  for(uint64_t p=0;p<JR_PRODUCERS && !reason;p++)
   for(uint64_t i=0;i<prefix.counts[p] && !reason;i++){auto r=at(p,i);if(r)f(Place{p,i,r});}
  return !reason;
 }
 template<class F> Place latest(F f){
  Place found{};scan([&](Place a){if(f(*a.r) && (!found.r || a.r->eventOrdinal>found.r->eventOrdinal))found=a;});return found;
 }
 bool has(const JRRecord& r,uint64_t v){return (r.valid&v)==v;}
 bool cmd(const JRRecord& r,uint64_t c,uint64_t g){return r.command==c && r.commandGeneration==g && has(r,JR_V_COMMAND);}
 bool before(const JRRecord& r){return r.eventOrdinal<entry.r->eventOrdinal;}
 bool add(uint64_t a,uint64_t b,uint64_t& out){if(b>UINT64_MAX-a)return fail(3);out=a+b;return true;}
 bool mul(uint64_t a,uint64_t b,uint64_t& out){if(b && a>UINT64_MAX/b)return fail(3);out=a*b;return true;}
 bool setup(uint64_t root){
  row.version=JR_ATLAS_VERSION;row.bytes=sizeof(row);row.root=root;row.requestedFace=4;
  uint64_t ord[JR_PRODUCERS]{},threads[JR_PRODUCERS]{};
  scan([&](Place p){
   auto& r=*p.r;
   if(r.kind==JR_GAP || r.producer!=p.producer || !r.threadId || r.eventOrdinal<=ord[p.producer] ||
      (threads[p.producer] && threads[p.producer]!=r.threadId))fail(4);
   ord[p.producer]=r.eventOrdinal;threads[p.producer]=r.threadId;
  });
  // Conservative newest recorded retirement. No fallback if it is a non-main,
  // failed, incomplete or unsupported route. CPU JOB records are never candidates.
  completed=latest([](const JRRecord& r){return r.kind==JR_SLOT_WAIT && r.data[2]!=0;});
  if(!completed.r || reason)return fail(5);
  auto& w=*completed.r;
  if(!has(w,JR_V_SLOT) || w.slot>=2 || w.data[1]!=0 || w.data[4]!=0 || !w.data[0])return fail(6);
  returned=latest([&](const JRRecord& r){return r.kind==JR_SUBMIT && r.submit==w.data[2] && r.data[13]==2 && r.eventOrdinal<w.eventOrdinal;});
  if(!returned.r)return fail(7);
  auto& s=*returned.r;
  if(!has(s,JR_V_SUBMIT|JR_V_COMMAND|JR_V_JOB|JR_V_SLOT|JR_V_ITERATION) ||
     !s.command || !s.commandGeneration || s.slot!=w.slot || s.data[2]!=w.data[0] ||
     s.data[3]!=0 || s.data[0]<1 || s.data[0]>2 || s.data[8]!=1 || s.data[9]!=1 ||
     s.data[5]!=s.command || s.fenceEpoch==UINT64_MAX || w.fenceEpoch!=s.fenceEpoch+1)return fail(8);
  entry=latest([&](const JRRecord& r){return r.kind==JR_SUBMIT && r.submit==s.submit && r.data[13]==1 && r.eventOrdinal<s.eventOrdinal;});
  if(!entry.r)return fail(9);
  auto e=*entry.r, copy=s;e.data[13]=copy.data[13]=0;e.data[3]=copy.data[3]=0;
  // All ownership and actual Vulkan arguments must agree across the call.
  if(e.valid!=copy.valid || e.job!=copy.job || e.iteration!=copy.iteration ||
     e.command!=copy.command || e.commandGeneration!=copy.commandGeneration ||
     e.slot!=copy.slot || e.fenceEpoch!=copy.fenceEpoch ||
     std::memcmp(e.data,copy.data,sizeof(e.data)))return fail(10);
  row.slot=s.slot;row.job=s.job;row.iteration=s.iteration;row.submit=s.submit;
  row.fence=w.data[0];row.fenceEpoch=w.fenceEpoch;row.submitOrdinal=s.eventOrdinal;row.completionOrdinal=w.eventOrdinal;
  // Exactly one current owner row covers requested TE4. Other per-face owners
  // are intentionally excluded; a duplicate matching owner is not a tie-break.
  scan([&](Place p){
   auto& r=*p.r;
   if(r.kind!=JR_DRAW_OWNER || (r.data[2]!=1 && r.data[2]!=2) || r.job!=s.job || r.slot!=s.slot || !before(r) ||
      !has(r,JR_V_JOB|JR_V_SLOT|JR_V_OWNER|JR_V_MATERIAL) || r.data[3]!=root)return;
   if(!((r.data[4]==0 && r.data[5]==36) || (r.data[4]==24 && r.data[5]==6)))return;
   if(owner.r)fail(11);else owner=p;
  });
  if(!owner.r || !owner.r->material || !owner.r->data[24] || !owner.r->data[25])return fail(12);
  auto& o=*owner.r;
  scan([&](Place p){auto& r=*p.r;
   if(r.kind==JR_DRAW_OWNER && (r.data[2]==1 || r.data[2]==2) && r.job==s.job && r.slot==s.slot && before(r) &&
      r.data[1]==o.data[1] && r.eventOrdinal!=o.eventOrdinal)fail(11);
  });
  row.material=o.material;row.vertexBuffer=o.data[24];row.indexBuffer=o.data[25];
  geometry=latest([&](const JRRecord& r){return r.kind==37 && r.data[0]==1 && r.data[1]==root && before(r);});
  if(!geometry.r)return fail(13);
  auto& g=*geometry.r;
  if(g.eventOrdinal>o.eventOrdinal || g.data[3]!=row.vertexBuffer || g.data[4]!=row.indexBuffer ||
     g.data[5]!=36 || g.data[6]!=6 || g.data[7]!=24 || g.data[8]!=6 ||
     !((g.data[2]==1 && o.data[4]==0 && o.data[5]==36) || (g.data[2]==2 && o.data[4]==24 && o.data[5]==6)))return fail(14);
  row.requestedFirst=g.data[7];row.requestedCount=g.data[8];row.emitter=g.data[2];row.geometryOrdinal=g.eventOrdinal;
  row.valid=JR_ATLAS_REQUIRED|JR_ATLAS_MATERIAL_EXCLUSIVE;
  scan([&](Place p){auto& r=*p.r;if(r.kind==JR_DRAW_OWNER && (r.data[2]==1 || r.data[2]==2) && r.job==s.job && r.slot==s.slot && before(r) &&
    r.material==o.material && (!has(r,JR_V_OWNER) || r.data[3]!=root))row.valid&=~JR_ATLAS_MATERIAL_EXCLUSIVE;});
  return !reason;
 }
 struct State { const JRRecord *vb=nullptr,*ib=nullptr,*bind=nullptr,*pipeline=nullptr; };
 bool descriptor(const JRRecord& bind){
  uint64_t set=bind.data[4];
  auto life=latest([&](const JRRecord& r){return (r.kind==JR_DESC_ALLOC || r.kind==JR_DESC_FREE) && r.data[0]==set && before(r);});
  if(!life.r || life.r->kind!=JR_DESC_ALLOC || life.r->data[3]!=0 ||
     !has(*life.r,JR_V_MATERIAL|JR_V_SLOT) || life.r->material!=row.material || life.r->slot!=row.slot)return fail(15);
  auto d=latest([&](const JRRecord& r){return r.kind==JR_DESC_WRITE && r.data[30]==0 && r.data[3]==set && r.data[4]==6 && before(r);});
  if(!d.r)return fail(16);
  auto& a=*d.r;
  if(a.eventOrdinal<life.r->eventOrdinal || a.material!=row.material || a.slot!=row.slot ||
    !has(a,JR_V_MATERIAL|JR_V_SLOT) || a.data[5]!=0 || a.data[6]!=1 || a.data[7]!=1 ||
    !a.data[8] || !a.data[9] || !a.data[15])return fail(17);
  auto done=latest([&](const JRRecord& r){return r.kind==JR_DESC_WRITE && r.data[0]==a.data[0] && r.data[30]==1 && before(r);});
  if(!done.r || done.r->eventOrdinal<a.eventOrdinal || done.r->material!=a.material ||
     done.r->slot!=a.slot)return fail(18);
  row.descriptorSet=set;row.texture=a.data[15];row.view=a.data[8];row.sampler=a.data[9];row.descriptorOrdinal=a.eventOrdinal;
  return !reason;
 }
 bool instance(const JRRecord& draw,const State& state,uint64_t count,uint64_t instances,uint64_t first,int64_t vertex,uint64_t firstInstance){
  uint64_t end=0;if(!add(firstInstance,instances,end))return false;
  auto& o=*owner.r;if(o.data[1]<firstInstance || o.data[1]>=end)return true;
  if(++hits!=1)return fail(19);
  if(!count || count!=o.data[5] || !state.vb || !state.ib || !state.bind || !state.pipeline)return fail(20);
  if(state.ib->data[2]!=0 || o.data[26]!=0 || state.bind->data[5]!=0)return fail(21);
  auto vb=latest([&](const JRRecord& r){return r.kind==JR_BUFFER_MAP && r.data[0]==row.vertexBuffer && before(r);});
  auto ib=latest([&](const JRRecord& r){return r.kind==JR_BUFFER_MAP && r.data[0]==row.indexBuffer && before(r);});
  if(!vb.r || !ib.r || vb.r->data[1]!=state.vb->data[3] || ib.r->data[1]!=state.ib->data[0] ||
    vb.r->data[4]!=1872 || ib.r->data[4]!=72)return fail(22);
  uint64_t a=0,b=0,n=0;
  if(!mul(o.data[4],2,n) || !add(ib.r->data[2],n,a) || !mul(first,2,n) || !add(state.ib->data[1],n,b) || a!=b)return fail(23);
  if(!mul(o.data[27],52,n) || !add(vb.r->data[2],n,a))return false;
  // Signed vertex offset is an actual Vulkan argument, not an unsigned cast.
  uint64_t mag=vertex<0?uint64_t(-(vertex+1))+1:uint64_t(vertex);
  if(!mul(mag,52,n))return false;
  if(vertex<0){if(state.vb->data[4]<n)return fail(24);b=state.vb->data[4]-n;}
  else if(!add(state.vb->data[4],n,b))return false;
  if(a!=b)return fail(24);
  if(!descriptor(*state.bind))return false;
  row.actualFirst=first;row.actualCount=count;row.command=draw.command;row.commandGeneration=draw.commandGeneration;row.drawOrdinal=draw.eventOrdinal;
  return true;
 }
 bool program(uint64_t command,uint64_t generation,uint64_t inheritedPass,unsigned depth=0){
  if(depth>=4)return fail(25);
  auto latestBegin=latest([&](const JRRecord& r){return r.kind==JR_COMMAND && r.data[0]==1 && r.command==command && before(r);});
  if(!latestBegin.r || !cmd(*latestBegin.r,command,generation) || latestBegin.r->data[1]!=0)return fail(26);
  auto end=latest([&](const JRRecord& r){return r.kind==JR_COMMAND && r.data[0]==2 && cmd(r,command,generation) && before(r);});
  if(!end.r || end.r->data[1]!=0 || end.producer!=latestBegin.producer || end.index<=latestBegin.index)return fail(27);
  State state{};
  for(uint64_t i=latestBegin.index+1;i<end.index && !reason;i++){
   auto p=at(end.producer,i);if(!p)break;auto& r=*p;
   if(!cmd(r,command,generation))continue;
   auto pass=inheritedPass?inheritedPass:r.pass;
   if(r.kind==JR_EXECUTE){
    if(!program(r.data[0],r.data[1],r.pass?r.pass:pass,depth+1))return false;
    state={};continue; // no assumptions about state inheritance across secondary execution
   }
   if(r.kind==JR_BIND && r.data[0]==0 && r.data[2]+r.data[6]==1)state.bind=&r;
   if(r.kind==JR_VERTEX_BIND && r.data[0]+r.data[2]==0)state.vb=&r;
   if(r.kind==JR_INDEX_BIND)state.ib=&r;
   if(r.kind==JR_PIPELINE && r.data[0]==0)state.pipeline=&r;
   if(r.kind!=JR_DRAW || pass!=2)continue;
   if(r.data[0]==1){
    if(!instance(r,state,r.data[1],r.data[2],r.data[3],int64_t(r.data[4]),r.data[5]))return false;
   }else if(r.data[0]==2){
    if(r.data[3]>4096 || r.data[4]<20)return fail(28);
    for(uint64_t n=0;n<r.data[3] && !reason;n++){
     uint64_t offset=0,delta=0;if(!mul(n,r.data[4],delta)||!add(r.data[2],delta,offset))return false;
     Place bytes{};
     for(uint64_t j=latestBegin.index+1;j<i && !reason;j++){
      auto v=at(end.producer,j);if(v && v->kind==JR_INDIRECT_BYTES && cmd(*v,command,generation) &&
        v->data[0]==r.data[1] && v->data[1]==offset && v->data[2]==r.data[4])bytes={end.producer,j,v};
     }
     if(!bytes.r)return fail(29);
     struct Indirect {uint32_t count,instances,first;int32_t vertex;uint32_t firstInstance;} a{};
     static_assert(sizeof(a)==20,"indirect bytes");std::memcpy(&a,&bytes.r->data[3],20);
     if(!instance(r,state,a.count,a.instances,a.first,a.vertex,a.firstInstance))return false;
    }
   }else return fail(30);
  }
  return !reason;
 }
};
static_assert(sizeof(Query)+sizeof(Guard)+4*(sizeof(Query::State)+sizeof(Place)*3)<16384,"Atlas scratch reservation");
}
extern "C" int32_t JointRecorder_AtlasRoute(uint64_t root,uint64_t face,JRAtlasRouteV1* out,uint64_t bytes){
 if(!out || bytes!=sizeof(*out))return JR_CAPACITY_ERROR;
 if(root<300001 || root>300003 || face!=4)return JR_BAD_SCHEMA;
 if(queryBusy.test_and_set(std::memory_order_acquire))return JR_BUSY;
 Guard guard;if(!jr::prefixRead(guard.prefix))return JR_UNAVAILABLE;
 Query q{guard.prefix};
 bool ok=q.setup(root) && q.program(q.returned.r->command,q.returned.r->commandGeneration,0) && q.hits==1 && jr::prefixValid(guard.prefix);
 if(!ok){
  auto r=jr::record(39);r.data[0]=JR_ATLAS_VERSION;r.data[1]=root;r.data[2]=face;
  r.data[3]=q.reason?q.reason:31;r.data[4]=q.visits;jr::emit(r);return JR_UNAVAILABLE;
 }
 auto r=jr::record(38);std::memcpy(r.data,&q.row,sizeof(q.row));
 q.row.recordOrdinal=jr::emit(r);if(!q.row.recordOrdinal)return JR_UNAVAILABLE;
 *out=q.row;return JR_OK;
}
