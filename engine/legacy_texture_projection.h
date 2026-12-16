#pragma once
// PIN_RENDER. No scene pointers, global state, heap growth, or reader waits in step.
// Immutable generations own page references; workers only read an ordered rank.
#include <cstdint>
#include <cstring>
#include <cmath>
#include <vector>
#include <atomic>
#include <limits>
#include <memory>
#include <algorithm>
#include <stdexcept>
namespace rich_projection {
constexpr uint32_t nil=UINT32_MAX, tomb=UINT32_MAX-1, width=32;
struct UUID { uint8_t b[16]{}; };
inline bool eq(const UUID&a,const UUID&b){return std::memcmp(a.b,b.b,16)==0;}
inline uint64_t hash(const UUID&u){uint64_t a,b;std::memcpy(&a,u.b,8);std::memcpy(&b,u.b+8,8);
 uint64_t h=a^((b<<29)|(b>>35))^0x9e3779b97f4a7c15ULL;
 h^=h>>30;h*=0xbf58476d1ce4e5b9ULL;h^=h>>27;h*=0x94d049bb133111ebULL;return h^(h>>31);}
enum Bits:uint32_t {BD=1,BR=2,LEGACY=4,AVATAR=8,QUEUED=16};
struct Update { UUID id; float bd{},br{},ld{},lr{};uint32_t set{},clear{};int64_t sticky{};uint32_t stickyChanged{}; };
struct RawDemand { UUID id;float d,r;uint32_t present; };
static_assert(sizeof(RawDemand)==28,"native demand ABI");
struct Row {
 UUID id;float bd{},br{},ld{},lr{},d=1e10f,r=1;int64_t key{},sticky{};
 uint64_t lifetime{};uint32_t flags{},left=nil,right=nil,count{},height{},legacyPosition=nil;
};
struct RowPage{Row a[width];uint32_t legacySlots[width];uint32_t refs{};};
struct DirPage{uint32_t a[width];uint32_t refs{};};
struct Version {
 std::vector<uint32_t> rows,dir;std::atomic<uint32_t> leases{0};
 uint32_t root=nil,queued{},live{},legacy{};uint64_t epoch{},generation{},membership{};std::atomic<uint64_t> serial{0};
 bool populated=false;
 Version()=default;Version(const Version&)=delete;Version&operator=(const Version&)=delete;
};
struct Stats {uint64_t steps{},publications{},holds{},episodes{},leaseWaitNs{},hotAllocations{},rowsChanged{},pagesCopied{},pending{},epoch{},generation{};};
enum Status:uint32_t {OK=1,HOLD_CAPACITY=2,HOLD_LEASE=3,INVALID=4,STALE=5};
class State {
 uint32_t cap,np,dirN,dp,pendingCap,versionsN;
 std::vector<Row> work;
 std::vector<uint32_t> legacySlots;
 std::vector<UUID> distanceIds;std::vector<float> distanceValues;uint32_t distanceN=0;uint64_t distanceToken=0,membership=0;
 std::vector<uint32_t> dir,freeSlots;
 std::vector<uint8_t> rowDirty,dirDirty;
 std::vector<RowPage> rowPool;std::vector<DirPage> dirPool;
 std::vector<uint32_t> freeRows,freeDirs;
 std::unique_ptr<Version[]> versions;
 std::vector<Update> pending;
 std::vector<uint32_t> pendingDir,pendingSlots,pendingBuckets;
 uint32_t pendingN=0,pendingMask=0,root=nil,live=0,legacy=0,freeN=0,freeRowN=0,freeDirN=0,current=nil;
 uint64_t epoch=0,generation=0,serial=0,lifetime=0;bool episode=false;
 Stats stats{};
 uint32_t h(uint32_t s)const{return s==nil?0:work[s].height;}
 uint32_t n(uint32_t s)const{return s==nil?0:work[s].count;}
 void dirty(uint32_t s){rowDirty[s/width]=1;}
 void addLegacy(uint32_t s){work[s].legacyPosition=legacy;legacySlots[legacy]=s;dirty(legacy);++legacy;++membership;}
 void removeLegacy(uint32_t s){uint32_t at=work[s].legacyPosition;uint32_t moved=legacySlots[--legacy];
  legacySlots[at]=moved;work[moved].legacyPosition=at;dirty(moved);legacySlots[legacy]=nil;
  work[s].legacyPosition=nil;dirty(at);dirty(legacy);++membership;}
 void fix(uint32_t s){auto&r=work[s];r.height=1+std::max(h(r.left),h(r.right));r.count=1+n(r.left)+n(r.right);dirty(s);}
 uint32_t rotL(uint32_t a){uint32_t b=work[a].right;work[a].right=work[b].left;work[b].left=a;fix(a);fix(b);return b;}
 uint32_t rotR(uint32_t a){uint32_t b=work[a].left;work[a].left=work[b].right;work[b].right=a;fix(a);fix(b);return b;}
 uint32_t balance(uint32_t s){fix(s);auto&r=work[s];int z=int(h(r.left))-int(h(r.right));
  if(z>1){if(h(work[r.left].left)<h(work[r.left].right))r.left=rotL(r.left);return rotR(s);}
  if(z< -1){if(h(work[r.right].right)<h(work[r.right].left))r.right=rotR(r.right);return rotL(s);}return s;}
 bool less(uint32_t a,uint32_t b)const{auto&x=work[a];auto&y=work[b];return x.key!=y.key?x.key<y.key:std::memcmp(x.id.b,y.id.b,16)<0;}
 uint32_t insert(uint32_t at,uint32_t s){if(at==nil){work[s].left=work[s].right=nil;work[s].height=work[s].count=1;dirty(s);return s;}
  if(less(s,at))work[at].left=insert(work[at].left,s);else work[at].right=insert(work[at].right,s);return balance(at);}
 uint32_t erase(uint32_t at,uint32_t s){
  if(at==nil)return nil;
  if(at!=s){if(less(s,at))work[at].left=erase(work[at].left,s);else work[at].right=erase(work[at].right,s);return balance(at);}
  const uint32_t l=work[at].left,r=work[at].right;
  if(l==nil)return r;if(r==nil)return l;
  uint32_t succ=r;while(work[succ].left!=nil)succ=work[succ].left;
  uint32_t rr=erase(r,succ);work[succ].left=l;work[succ].right=rr;return balance(succ);
 }
 uint32_t locate(const UUID&u)const{uint32_t k=uint32_t(hash(u))&(dirN-1);
  for(uint32_t j=0;j<dirN;++j,k=(k+1)&(dirN-1)){uint32_t s=dir[k];if(s==nil)return nil;if(s!=tomb&&eq(work[s].id,u))return s;}return nil;}
 void putDir(const UUID&u,uint32_t slot){uint32_t k=uint32_t(hash(u))&(dirN-1),dead=nil;
  for(uint32_t j=0;j<dirN;++j,k=(k+1)&(dirN-1)){if(dir[k]==tomb&&dead==nil)dead=k;
   if(dir[k]==nil){k=dead==nil?k:dead;dir[k]=slot;dirDirty[k/width]=1;return;}}
  if(dead!=nil){dir[dead]=slot;dirDirty[dead/width]=1;return;}throw std::logic_error("directory capacity invariant");}
 void eraseDir(const UUID&u){uint32_t k=uint32_t(hash(u))&(dirN-1);
  for(uint32_t j=0;j<dirN;++j,k=(k+1)&(dirN-1)){uint32_t s=dir[k];if(s==nil)return;if(eq(work[s].id,u)){
    uint32_t hole=k,next=(k+1)&(dirN-1);
    while(dir[next]!=nil){uint32_t home=uint32_t(hash(work[dir[next]].id))&(dirN-1);
     if(((next-home)&(dirN-1))>=((next-hole)&(dirN-1))){dir[hole]=dir[next];dirDirty[hole/width]=1;hole=next;}
     next=(next+1)&(dirN-1);}
    dir[hole]=nil;dirDirty[hole/width]=1;return;}}}
 static int64_t code(float d,float r,uint32_t flags,int64_t sticky){
  if(sticky<0)return sticky;float rr=r*r;float denom=1<=rr?rr:1;float p=d/denom;
  uint32_t b; if(p==0)p=0;std::memcpy(&b,&p,4);uint32_t ordered=(b&0x80000000U)?~b:(b^0x80000000U);
  return int64_t(((flags&AVATAR)?1ULL:0ULL)<<32|ordered);
 }
 static void project(Row&r){
  r.d=(r.flags&BD)?r.bd:((r.flags&LEGACY)?r.ld:1e10f);
  r.r=(r.flags&BR)?r.br:((r.flags&LEGACY)?r.lr:1);
  if(r.flags&LEGACY){if(r.flags&BD)r.d=r.bd<=r.ld?r.bd:r.ld;if(r.flags&BR)r.r=r.br<=r.lr?r.lr:r.br;}
  r.key=code(r.d,r.r,r.flags,r.sticky);
 }
 uint32_t pendingFind(const UUID&u)const{uint32_t k=uint32_t(hash(u))&pendingMask;
  for(uint32_t j=0;j<=pendingMask;++j,k=(k+1)&pendingMask){uint32_t s=pendingDir[k];if(s==nil)return nil;if(eq(pending[s].id,u))return s;}return nil;}
 void stageUnchecked(const Update&u){uint32_t s=pendingFind(u.id);
  if(s==nil){s=pendingN++;pending[s]=Update{};pending[s].id=u.id;pendingSlots[s]=locate(u.id);uint32_t k=uint32_t(hash(u.id))&pendingMask;while(pendingDir[k]!=nil)k=(k+1)&pendingMask;pendingDir[k]=s;pendingBuckets[s]=k;}
  auto&p=pending[s];uint32_t bits=u.set|u.clear;
  p.set=(p.set&~bits)|u.set;p.clear=(p.clear&~bits)|u.clear;
  if(bits&BD)p.bd=u.bd;if(bits&BR)p.br=u.br;if(bits&LEGACY){p.ld=u.ld;p.lr=u.lr;}
  if(u.stickyChanged){p.sticky=u.sticky;p.stickyChanged=1;}
 }
 Status hold(Status s){++stats.holds;if(!episode){episode=true;++stats.episodes;}return s;}
 void dropVersion(uint32_t v){auto&x=versions[v];if(!x.populated)return;
  for(auto p:x.rows)if(p!=nil&&!--rowPool[p].refs)freeRows[freeRowN++]=p;
  for(auto p:x.dir)if(p!=nil&&!--dirPool[p].refs)freeDirs[freeDirN++]=p;
  std::fill(x.rows.begin(),x.rows.end(),nil);std::fill(x.dir.begin(),x.dir.end(),nil);x.populated=false;}
 const Row& row(const Version&v,uint32_t s)const{return rowPool[v.rows[s/width]].a[s%width];}
 uint32_t lookup(const Version&v,const UUID&u)const{uint32_t k=uint32_t(hash(u))&(dirN-1);
  for(uint32_t j=0;j<dirN;++j,k=(k+1)&(dirN-1)){uint32_t s=dirPool[v.dir[k/width]].a[k%width];if(s==nil)return nil;if(s!=tomb&&eq(row(v,s).id,u))return s;}return nil;}
 bool valid(uint32_t v,uint64_t token)const{return v<versionsN&&versions[v].leases.load(std::memory_order_acquire)>0&&versions[v].serial.load(std::memory_order_acquire)==token;}
public:
 State(uint32_t capacity,uint32_t versionCount,uint32_t inputCapacity):cap(capacity),np((capacity+31)/32),dirN(1),dp(0),pendingCap(inputCapacity),versionsN(versionCount){
  if(!cap||cap>1048576||versionsN<2||versionsN>256||pendingCap<cap||pendingCap>4194304)throw std::invalid_argument("projection capacities");
  while(dirN<cap*2)dirN*=2;dp=dirN/width;if(!dp)dp=1;dirN=dp*width;
  work.resize(cap);legacySlots.assign(cap,nil);distanceIds.resize(pendingCap);distanceValues.resize(pendingCap);dir.assign(dirN,nil);freeSlots.resize(cap);freeN=cap;for(uint32_t i=0;i<cap;++i)freeSlots[i]=cap-1-i;
  rowDirty.assign(np,1);dirDirty.assign(dp,1);
  rowPool.resize(size_t(np)*versionsN);dirPool.resize(size_t(dp)*versionsN);
  freeRows.resize(rowPool.size());freeRowN=uint32_t(freeRows.size());for(uint32_t i=0;i<freeRowN;++i)freeRows[i]=freeRowN-1-i;
  freeDirs.resize(dirPool.size());freeDirN=uint32_t(freeDirs.size());for(uint32_t i=0;i<freeDirN;++i)freeDirs[i]=freeDirN-1-i;
  versions.reset(new Version[versionsN]);for(uint32_t i=0;i<versionsN;++i){versions[i].rows.assign(np,nil);versions[i].dir.assign(dp,nil);}
  pending.resize(pendingCap);pendingSlots.resize(pendingCap);pendingBuckets.resize(pendingCap);uint32_t pn=1;while(pn<pendingCap*2)pn*=2;pendingDir.assign(pn,nil);pendingMask=pn-1;
 }
 // Input is caller-owned and borrowed only for this synchronous call. Refusal
 // consumes nothing. A caller must retain/re-offer refused input (or full resync).
 Status stage(uint64_t e,uint64_t g,const Update*us,uint32_t count){
  if((count&&!us)||e<epoch||(e==epoch&&g<generation))return INVALID;
  if(count>pendingCap)return hold(HOLD_CAPACITY);
  // Validate all input before any visible/private mutation. Worst-case capacity
  // reservation is conservative and safe; exact duplicate collapse is below.
  uint32_t additional=0;
  for(uint32_t i=0;i<count;++i){auto&u=us[i];if((u.set&u.clear)||(u.set|u.clear)&~31U||u.sticky>0)return INVALID;
   if(((u.set&BD)&&std::isnan(u.bd))||((u.set&BR)&&std::isnan(u.br))||((u.set&LEGACY)&&(std::isnan(u.ld)||std::isnan(u.lr))))return INVALID;
   if(e!=epoch||pendingFind(u.id)==nil)++additional;}
  if(additional>pendingCap-(e==epoch?pendingN:0))return hold(HOLD_CAPACITY);
  if(e!=epoch){
   // Epoch identity reset is explicit/timed. Old leased generations are intact.
   for(uint32_t i=0;i<cap;++i)work[i]=Row{};
   std::fill(dir.begin(),dir.end(),nil);freeN=cap;for(uint32_t i=0;i<cap;++i)freeSlots[i]=cap-1-i;
   std::fill(rowDirty.begin(),rowDirty.end(),1);std::fill(dirDirty.begin(),dirDirty.end(),1);
   root=nil;live=legacy=0;++membership;std::fill(legacySlots.begin(),legacySlots.end(),nil);pendingN=0;std::fill(pendingDir.begin(),pendingDir.end(),nil);epoch=e;
  }
  generation=g;for(uint32_t i=0;i<count;++i)stageUnchecked(us[i]);stats.pending=pendingN;return OK;
 }
 Status stageRaw(uint64_t e,uint64_t g,const RawDemand*us,uint32_t count){
  if((count&&!us)||e!=epoch||g<generation)return INVALID;
  if(count>pendingCap)return hold(HOLD_CAPACITY);
  uint32_t add=0;for(uint32_t i=0;i<count;++i){if(us[i].present>1||(us[i].present&&(std::isnan(us[i].d)||std::isnan(us[i].r))))return INVALID;if(pendingFind(us[i].id)==nil)++add;}
  if(add>pendingCap-pendingN)return hold(HOLD_CAPACITY);
  generation=g;for(uint32_t i=0;i<count;++i){Update u{};u.id=us[i].id;u.ld=us[i].d;u.lr=us[i].r;if(us[i].present)u.set=LEGACY;else u.clear=LEGACY;stageUnchecked(u);}
  stats.pending=pendingN;return OK;
 }
 // Reconcile only consumed members of an immutable queue before preparation.
 // Identity is UUID+lifetime. A reused slot is never removed by an old pop.
 Status reconcile(uint32_t v,uint64_t token,uint32_t from,uint32_t to){
  if(!valid(v,token)||from>to||to>versions[v].queued)return INVALID;
  for(uint32_t k=from;k<to;++k){Row old{};if(!nth(v,token,k,old))return INVALID;
   uint32_t s=locate(old.id);if(s!=nil&&work[s].lifetime==old.lifetime&&(work[s].flags&QUEUED)){
    root=erase(root,s);work[s].flags&=~QUEUED;dirty(s);
    if(!(work[s].flags&(BD|BR|LEGACY|AVATAR))){uint32_t p=pendingFind(old.id);if(p!=nil)pendingSlots[p]=nil;
     eraseDir(old.id);work[s]=Row{};freeSlots[freeN++]=s;--live;}}}
  return OK;
 }
 Status prepare(uint32_t&out,uint64_t&token){
  ++stats.steps;
  uint32_t additions=0,retired=0;
  for(uint32_t i=0;i<pendingN;++i){auto&u=pending[i];uint32_t s=pendingSlots[i];uint32_t f=s==nil?0:work[s].flags;uint32_t nf=(f&~u.clear)|u.set;
   if(s==nil&&(nf&(BD|BR|LEGACY|QUEUED|AVATAR)))++additions;
   if(s!=nil&&!(nf&(BD|BR|LEGACY|QUEUED|AVATAR)))++retired;}
  if(additions>freeN+retired)return hold(HOLD_CAPACITY);
  for(uint32_t i=0;i<pendingN;++i){auto&u=pending[i];uint32_t s=pendingSlots[i];Row r=s==nil?Row{}:work[s];
   uint32_t bits=u.set|u.clear;r.flags=(r.flags&~u.clear)|u.set;
   if(bits&BD)r.bd=u.bd;if(bits&BR)r.br=u.br;if(bits&LEGACY){r.ld=u.ld;r.lr=u.lr;}
   float d=(r.flags&BD)?r.bd:((r.flags&LEGACY)?r.ld:1e10f);
   float z=(r.flags&BR)?r.br:((r.flags&LEGACY)?r.lr:1);
   if(r.flags&LEGACY){if(r.flags&BD)d=r.bd<=r.ld?r.bd:r.ld;if(r.flags&BR)z=r.br<=r.lr?r.lr:r.br;}
   float zz=z*z;if(std::isnan(d/(1<=zz?zz:1)))return INVALID;
  }
  uint32_t target=nil;
  for(uint32_t i=0;i<versionsN;++i)if(i!=current&&versions[i].leases.load(std::memory_order_acquire)==0){dropVersion(i);if(target==nil)target=i;}
  if(target==nil)return hold(HOLD_LEASE);
  // Reserve worst-case changed pages before changing work. No waits/growth.
  if(freeRowN<np||freeDirN<dp)return hold(HOLD_LEASE);
  // First retire so freed stable slots may satisfy additions in this batch.
  for(uint32_t i=0;i<pendingN;++i){auto&u=pending[i];uint32_t s=pendingSlots[i];if(s==nil)continue;auto&r=work[s];uint32_t nf=(r.flags&~u.clear)|u.set;
   if(!(nf&(BD|BR|LEGACY|QUEUED|AVATAR))){if(r.flags&QUEUED)root=erase(root,s);if(r.flags&LEGACY)removeLegacy(s);
    eraseDir(r.id);r=Row{};pendingSlots[i]=nil;dirty(s);freeSlots[freeN++]=s;--live;}}
  for(uint32_t i=0;i<pendingN;++i){auto&u=pending[i];uint32_t s=pendingSlots[i];uint32_t nf=((s==nil?0:work[s].flags)&~u.clear)|u.set;
   if(!(nf&(BD|BR|LEGACY|QUEUED|AVATAR)))continue;
   if(s==nil){s=freeSlots[--freeN];pendingSlots[i]=s;work[s]=Row{};work[s].id=u.id;work[s].lifetime=++lifetime;putDir(u.id,s);++live;}
   auto&r=work[s];Row next=r;next.flags=nf;
   uint32_t bits=u.set|u.clear;if(bits&BD)next.bd=u.bd;if(bits&BR)next.br=u.br;if(bits&LEGACY){next.ld=u.ld;next.lr=u.lr;}
   if(u.stickyChanged)next.sticky=u.sticky;project(next);
   bool oldQ=(r.flags&QUEUED)!=0,newQ=(nf&QUEUED)!=0,rekey=oldQ!=newQ||(oldQ&&r.key!=next.key);
   if(rekey&&oldQ)root=erase(root,s);
   bool membershipChanged=(r.flags&LEGACY)!=(nf&LEGACY);
   if(membershipChanged&&(r.flags&LEGACY))removeLegacy(s);
   if(rekey)next.left=next.right=nil,next.count=next.height=0;
   r=next;if(membershipChanged){if(nf&LEGACY)addLegacy(s);else r.legacyPosition=nil;}
   dirty(s);if(rekey&&newQ)root=insert(root,s);
  }
  stats.rowsChanged+=pendingN;
  distanceN=0;
  for(uint32_t i=0;i<pendingN;++i){auto&u=pending[i];if(!((u.set|u.clear)&(BD|BR|LEGACY|AVATAR)))continue;
   uint32_t s=pendingSlots[i];distanceIds[distanceN]=u.id;distanceValues[distanceN]=s==nil?1e10f:work[s].d;++distanceN;}
  // Pending inputs survive a rejected Haskell publication; finish clears only
  // an accepted generation. No construction is deferred to a consumer.
  stats.pending=pendingN;
  auto&v=versions[target];const Version*old=current==nil?nullptr:&versions[current];
  for(uint32_t p=0;p<np;++p){uint32_t a;
   if(!old||rowDirty[p]){a=freeRows[--freeRowN];auto&dest=rowPool[a];for(uint32_t j=0;j<width;++j){dest.a[j]=p*width+j<cap?work[p*width+j]:Row{};dest.legacySlots[j]=p*width+j<cap?legacySlots[p*width+j]:nil;}dest.refs=1;++stats.pagesCopied;}
   else{a=old->rows[p];++rowPool[a].refs;}v.rows[p]=a;}
  for(uint32_t p=0;p<dp;++p){uint32_t a;if(!old||dirDirty[p]){a=freeDirs[--freeDirN];std::memcpy(dirPool[a].a,dir.data()+p*width,sizeof(uint32_t)*width);dirPool[a].refs=1;}
   else{a=old->dir[p];++dirPool[a].refs;}v.dir[p]=a;}
  v.root=root;v.queued=n(root);v.live=live;v.legacy=legacy;v.epoch=epoch;v.generation=generation;v.membership=membership;v.serial=++serial;distanceToken=serial;v.populated=true;
  v.leases.store(1,std::memory_order_release);out=target;token=v.serial.load(std::memory_order_acquire);return OK;
 }
 // Call AFTER the Haskell transaction accepts this exact candidate. No C++
 // mutation is invoked within retryable STM. Rejection retains work+dirty state.
 Status finish(uint32_t v,uint64_t token,bool accept){
  if(!valid(v,token))return INVALID;
  if(accept&&token!=serial)return STALE;
  if(accept){if(versions[v].epoch!=epoch||versions[v].generation!=generation)return STALE;
   versions[v].leases.fetch_add(1,std::memory_order_relaxed);
   if(current!=nil)versions[current].leases.fetch_sub(1,std::memory_order_release);
   current=v;std::fill(rowDirty.begin(),rowDirty.end(),0);std::fill(dirDirty.begin(),dirDirty.end(),0);
   for(uint32_t i=0;i<pendingN;++i)pendingDir[pendingBuckets[i]]=nil;pendingN=0;stats.pending=0;
   episode=false;++stats.publications;stats.epoch=epoch;stats.generation=generation;}
  return OK;
 }
 bool retain(uint32_t v,uint64_t t){if(v>=versionsN)return false;auto&x=versions[v];uint32_t n=x.leases.load(std::memory_order_acquire);
  if(!n||n>=UINT32_MAX-1||!x.leases.compare_exchange_strong(n,n+1,std::memory_order_acq_rel))return false;
  if(x.serial.load(std::memory_order_acquire)==t)return true;
  x.leases.fetch_sub(1,std::memory_order_release);return false;}
 bool release(uint32_t v,uint64_t t){if(!valid(v,t))return false;versions[v].leases.fetch_sub(1,std::memory_order_release);return true;}
 bool find(uint32_t v,uint64_t t,const UUID&u,Row&out)const{if(!valid(v,t))return false;auto&x=versions[v];uint32_t s=lookup(x,u);if(s==nil)return false;out=row(x,s);return true;}
 bool nth(uint32_t v,uint64_t t,uint32_t k,Row&out)const{if(!valid(v,t)||k>=versions[v].queued)return false;auto&x=versions[v];uint32_t s=x.root;
  while(s!=nil){auto&r=row(x,s);uint32_t nleft=r.left==nil?0:row(x,r.left).count;if(k==nleft){out=r;return true;}if(k<nleft)s=r.left;else{k-=nleft+1;s=r.right;}}return false;}
 uint32_t queueSize(uint32_t v,uint64_t t)const{return valid(v,t)?versions[v].queued:0;}
 uint32_t legacySize(uint32_t v,uint64_t t)const{return valid(v,t)?versions[v].legacy:0;}
 bool memberAt(uint32_t v,uint64_t t,uint32_t ordinal,UUID&out)const{
  if(!valid(v,t)||ordinal>=versions[v].legacy)return false;auto&x=versions[v];
  uint32_t s=rowPool[x.rows[ordinal/width]].legacySlots[ordinal%width];if(s==nil)return false;
  out=row(x,s).id;return true;}
 bool metadata(uint32_t v,uint64_t t,uint64_t*out)const{
  if(!valid(v,t)||!out)return false;auto&x=versions[v];
  out[0]=x.epoch;out[1]=x.generation;out[2]=x.membership;out[3]=x.live;out[4]=x.legacy;out[5]=x.queued;return true;}
 bool distances(uint32_t v,uint64_t t,const UUID*&ids,const float*&values,uint32_t&count)const{
  if(!valid(v,t)||v!=current||t!=distanceToken)return false;
  ids=distanceIds.data();values=distanceValues.data();count=distanceN;return true;}
 Stats counters()const{return stats;}
 // Explicit safe-boundary growth creates independent storage. Caller validates
 // epoch/generation before installation. Retained readers keep the old State.
 bool migrateTo(State&next,uint64_t expectedEpoch,uint64_t expectedGeneration)const{
  if(epoch!=expectedEpoch||generation!=expectedGeneration||next.cap<live+pendingN||next.pendingCap<live+pendingN)return false;
  if(next.epoch||next.live||next.pendingN)return false;
  next.epoch=epoch;next.generation=generation;next.lifetime=lifetime;
  for(uint32_t i=0;i<cap;++i)if(work[i].flags&(BD|BR|LEGACY|QUEUED|AVATAR)){const auto&r=work[i];Update u{};u.id=r.id;u.bd=r.bd;u.br=r.br;u.ld=r.ld;u.lr=r.lr;u.set=r.flags;u.sticky=r.sticky;u.stickyChanged=1;next.stageUnchecked(u);}
  for(uint32_t i=0;i<pendingN;++i)next.stageUnchecked(pending[i]);return true;
 }
};
} // namespace
