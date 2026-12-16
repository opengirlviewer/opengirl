#include "../legacy_texture_projection.h"
#include <iostream>
#include <chrono>
#include <map>
#include <cstdlib>
#include <new>
using namespace rich_projection;
static std::atomic<uint64_t> allocations{0};
void* operator new(std::size_t n){allocations.fetch_add(1);if(void*p=std::malloc(n))return p;throw std::bad_alloc();}
void operator delete(void*p)noexcept{std::free(p);}
void operator delete(void*p,std::size_t)noexcept{std::free(p);}
static void check(bool v,const char*m){if(!v){std::cerr<<"FAIL "<<m<<"\n";std::exit(1);}}
static UUID uid(uint32_t n){UUID u{};for(int i=15;i>=12;--i){u.b[i]=uint8_t(n);n>>=8;}return u;}
static uint32_t id(const UUID&u){return uint32_t(u.b[12])<<24|uint32_t(u.b[13])<<16|uint32_t(u.b[14])<<8|u.b[15];}
static Update initial(uint32_t i){Update u{};u.id=uid(i);u.bd=float(i);u.br=float(i%31)/3;u.set=BD|BR|QUEUED;if(i<=73)u.set|=AVATAR;if(i<=1400){u.set|=LEGACY;u.ld=float(i);u.lr=float(i%17);}return u;}
struct Lease{uint32_t slot;uint64_t token;};
static Lease publish(State&s){Lease l{};check(s.prepare(l.slot,l.token)==OK,"prepare");check(s.finish(l.slot,l.token,true)==OK,"finish");return l;}
static uint32_t bits(float f){uint32_t w;std::memcpy(&w,&f,4);return w;}
struct Truth{float bd,br,ld,lr;uint32_t flags;int64_t sticky;};
static std::pair<float,float> project(const Truth&t){float d=(t.flags&BD)?t.bd:((t.flags&LEGACY)?t.ld:1e10f),r=(t.flags&BR)?t.br:((t.flags&LEGACY)?t.lr:1);
 if(t.flags&LEGACY){if(t.flags&BD)d=t.bd<=t.ld?t.bd:t.ld;if(t.flags&BR)r=t.br<=t.lr?t.lr:t.br;}return {d,r};}
static void oracle(State&s,Lease l,const std::map<uint32_t,Truth>&truth){
 std::vector<uint32_t> order;
 for(auto&[k,t]:truth){Row row{};check(s.find(l.slot,l.token,uid(k),row),"oracle membership");auto[d,r]=project(t);
  check(bits(row.d)==bits(d)&&bits(row.r)==bits(r),"oracle Float32/base-first");
  check(row.flags==t.flags,"oracle flags");if(t.flags&QUEUED)order.push_back(k);}
 std::sort(order.begin(),order.end(),[&](uint32_t a,uint32_t b){auto&x=truth.at(a);auto&y=truth.at(b);
  if(x.sticky<0||y.sticky<0){if(x.sticky!=y.sticky)return x.sticky<y.sticky;}
  auto[dx,rx]=project(x);auto[dy,ry]=project(y);int cx=bool(x.flags&AVATAR),cy=bool(y.flags&AVATAR);
  float px=dx/std::max(1.0f,rx*rx),py=dy/std::max(1.0f,ry*ry);
  return cx!=cy?cx<cy:px!=py?px<py:a<b;});
 check(s.queueSize(l.slot,l.token)==order.size(),"oracle queue size");
 for(uint32_t i=0;i<order.size();++i){Row r{};check(s.nth(l.slot,l.token,i,r)&&id(r.id)==order[i],"oracle UUID order");}
}
static void controls(){
 State s(128,8,512);std::map<uint32_t,Truth> truth;std::vector<Update> seed;
 for(uint32_t i=1;i<=96;++i){auto u=initial(i);seed.push_back(u);truth[i]={u.bd,u.br,u.ld,u.lr,u.set,0};}
 check(s.stage(1,1,seed.data(),uint32_t(seed.size()))==OK,"seed");auto current=publish(s);
 for(uint32_t step=2;step<=1201;++step){
  uint32_t k=1+(step*37)%96;Update u{};u.id=uid(k);u.ld=float(step%113);u.lr=float(step%23)/7;
  if(step%3)u.set|=LEGACY;else u.clear|=LEGACY;
  if(step%7==0){u.bd=float(step%211);u.set|=BD;}
  if(step%11==0)u.clear|=BR;else if(step%5==0){u.br=float(step%31)/9;u.set|=BR;}
  if(step%13==0)u.set|=AVATAR;else u.clear|=AVATAR;
  auto&t=truth[k];t.flags=(t.flags&~u.clear)|u.set;if(u.set&BD)t.bd=u.bd;if(u.set&BR)t.br=u.br;t.ld=u.ld;t.lr=u.lr;
  uint64_t before=allocations.load();check(s.stage(1,step,&u,1)==OK,"transition stage");auto next=publish(s);
  check(allocations.load()==before,"zero native hot allocation");oracle(s,next,truth);
  // Retained immutable generation is still readable after the new publish.
  Row old{};check(s.find(current.slot,current.token,uid(k),old),"retained previous membership");
  check(s.release(current.slot,current.token),"release");current=next;
 }
 check(s.counters().leaseWaitNs==0,"render lease wait zero");
 s.release(current.slot,current.token);
 // All free version candidates deliberately leased: no publication, one episode.
 State leases(16,3,32);auto u=initial(1);check(leases.stage(1,1,&u,1)==OK,"lease seed");
 auto a=publish(leases);u.bd=2;check(leases.stage(1,2,&u,1)==OK,"lease second");auto b=publish(leases);
 u.bd=3;check(leases.stage(1,3,&u,1)==OK,"lease third");auto c=publish(leases);
 auto stats=leases.counters();u.bd=4;check(leases.stage(1,4,&u,1)==OK,"pending leased");
 uint32_t v=0;uint64_t token=0;uint64_t allocation=allocations.load();
 check(leases.prepare(v,token)==HOLD_LEASE&&leases.prepare(v,token)==HOLD_LEASE,"all candidates leased HOLD");
 check(allocations.load()==allocation,"lease HOLD no allocation");
 Row r{};check(leases.find(c.slot,c.token,uid(1),r)&&r.bd==3,"HOLD coherent prior");
 check(leases.counters().publications==stats.publications&&leases.counters().episodes==1&&leases.counters().leaseWaitNs==0,"one episode/no publish/no wait");
 leases.release(a.slot,a.token);auto d=publish(leases);check(leases.find(d.slot,d.token,uid(1),r)&&r.bd==4,"pending after release exact");
 leases.release(b.slot,b.token);leases.release(c.slot,c.token);leases.release(d.slot,d.token);
 // Capacity HOLD, accumulated latest demand, safe deferred growth, and epochs.
 State small(2,4,16);Update base[2]={initial(1),initial(2)};check(small.stage(7,1,base,2)==OK,"small seed");auto old=publish(small);
 Update more=initial(3);check(small.stage(7,2,&more,1)==OK,"capacity pending");allocation=allocations.load();
 check(small.prepare(v,token)==HOLD_CAPACITY&&small.prepare(v,token)==HOLD_CAPACITY,"capacity HOLD");
 check(allocations.load()==allocation&&small.counters().episodes==1,"capacity episode allocation");
 check(!small.find(old.slot,old.token,uid(3),r)&&small.queueSize(old.slot,old.token)==2,"no half publication");
 more.bd=77;check(small.stage(7,3,&more,1)==OK,"latest retained update");
 State grown(16,4,64);check(!small.migrateTo(grown,7,2),"stale growth generation refused");
 check(small.migrateTo(grown,7,3),"safe-boundary growth");auto gl=publish(grown);
 check(grown.find(gl.slot,gl.token,uid(3),r)&&r.bd==77,"growth exact latest");
 Update epoch=initial(91);check(small.stage(8,1,&epoch,1)==OK,"epoch clears unapplied previous epoch");auto newer=publish(small);
 check(small.find(newer.slot,newer.token,uid(91),r)&&!small.find(newer.slot,newer.token,uid(1),r),"epoch slot identities");
 check(small.find(old.slot,old.token,uid(1),r)&&!small.find(old.slot,old.token,uid(91),r),"old binding never reused");
 check(small.reconcile(old.slot,old.token,0,2)==OK,"late old epoch pops");
 auto after=publish(small);check(small.queueSize(after.slot,after.token)==1,"late old epoch pop does not remove new identity");
 small.release(old.slot,old.token);small.release(newer.slot,newer.token);small.release(after.slot,after.token);grown.release(gl.slot,gl.token);
 // Avatar policy survives before a texture becomes an ordinary/legacy owner.
 State policy(8,6,32);Update avatar{};avatar.id=uid(99);avatar.set=AVATAR;
 check(policy.stage(1,1,&avatar,1)==OK,"avatar-only stage");auto av0=publish(policy);
 RawDemand raw{uid(99),4,2,1};check(policy.stageRaw(1,2,&raw,1)==OK,"late legacy on avatar policy");
 Update queue{};queue.id=uid(99);queue.set=QUEUED;check(policy.stage(1,2,&queue,1)==OK,"late queue");
 auto av1=publish(policy);check(policy.nth(av1.slot,av1.token,0,r)&&(r.flags&AVATAR),"avatar class not lost");
 policy.release(av0.slot,av0.token);policy.release(av1.slot,av1.token);
 State churn(2,6,16);Lease saved{};for(uint32_t i=0;i<192;++i){
  Update item{};item.id=uid(1000+i);item.set=QUEUED;
  check(churn.stage(4,i+1,&item,1)==OK,"queue-only churn stage");auto live=publish(churn);
  if(i==0){saved=live;check(churn.retain(saved.slot,saved.token),"retain churn witness");}
  if(i>0){check(churn.reconcile(saved.slot,saved.token,0,1)==OK,"old same-epoch late pop");
   check(churn.queueSize(live.slot,live.token)==1,"old slot identity cannot remove new binding");}
  check(churn.reconcile(live.slot,live.token,0,1)==OK,"current pop");auto empty=publish(churn);
  check(churn.queueSize(empty.slot,empty.token)==0,"pop membership");
  churn.release(live.slot,live.token);churn.release(empty.slot,empty.token);
 }
 check(churn.find(saved.slot,saved.token,uid(1000),r)&&id(r.id)==1000,"retained reused-slot binding");
 churn.release(saved.slot,saved.token);
 State scalar(8,6,32);Update zeros=initial(1);zeros.bd=-0.0f;zeros.br=-0.0f;zeros.ld=0.0f;zeros.lr=0.0f;
 check(scalar.stage(1,1,&zeros,1)==OK,"zero stage");auto z=publish(scalar);
 check(scalar.find(z.slot,z.token,uid(1),r)&&bits(r.d)==bits(-0.0f)&&bits(r.r)==bits(0.0f),"base-first signed-zero min/max");
 Update dup[2]={zeros,zeros};dup[0].bd=11;dup[1].bd=7;dup[0].clear=dup[1].clear=LEGACY;dup[0].set=dup[1].set=BD|BR|QUEUED;
 check(scalar.stage(1,2,dup,2)==OK,"duplicate ID input");auto du=publish(scalar);
 check(scalar.find(du.slot,du.token,uid(1),r)&&r.d==7,"duplicate last update exact");
 scalar.release(z.slot,z.token);scalar.release(du.slot,du.token);

 // NaN refusal is fail-atomic, including derived infinity/infinity.
 State bad(16,4,32);u=initial(1);check(bad.stage(1,1,&u,1)==OK,"bad seed");auto good=publish(bad);
 u.bd=std::numeric_limits<float>::quiet_NaN();check(bad.stage(1,2,&u,1)==INVALID,"NaN input refused");
 check(bad.find(good.slot,good.token,uid(1),r)&&r.bd==1,"invalid unchanged");
 bad.release(good.slot,good.token);
 std::cout<<"CONTROLS PASS 1200 independent full-state/order transitions; allocation; retained/lease/capacity/epoch/reuse/late-pop/NaN\n";
}
int main(int argc,char**argv){
 controls();
 if(argc==2&&std::strcmp(argv[1],"--controls-only")==0)return 0;
 if(argc!=1){std::cerr<<"unsupported CPU argument\n";return 2;}
 State s(8192,8,32768);std::vector<Update> init;for(uint32_t i=1;i<=8000;++i)init.push_back(initial(i));
 check(s.stage(1,1,init.data(),uint32_t(init.size()))==OK,"timing seed");auto old=publish(s);
 std::vector<RawDemand> changes(1465);double minimum=1e100;
 for(uint32_t sample=1;sample<=300;++sample){
  for(uint32_t i=0;i<changes.size();++i)changes[i]={uid((i*37)%8000+1),float(sample+i+1),float((i+1)%19),1};
  uint64_t before=allocations.load();auto t0=std::chrono::steady_clock::now();
  check(s.stageRaw(1,sample+1,changes.data(),uint32_t(changes.size()))==OK,"timing raw stage");
  auto next=publish(s);check(s.release(old.slot,old.token),"timing release");old=next;
  auto t1=std::chrono::steady_clock::now();check(allocations.load()==before,"timed native allocation");
  double us=std::chrono::duration<double,std::micro>(t1-t0).count();minimum=std::min(minimum,us);
  std::cout<<"KERNEL,scattered,1465,"<<sample<<","<<us<<",0,0\n";
 }
 auto st=s.counters();check(st.holds==0&&st.leaseWaitNs==0,"normal deciding samples no skips/waits");
 std::cout<<"SCREEN min_us="<<minimum<<" n=300 whole_gate=NOT_RUN boundary=raw-demand-stage+projection+AVL+immutable-pages+commit+release excludes=Haskell-marshalling+STM+distance-callback\n";
 s.release(old.slot,old.token);
}