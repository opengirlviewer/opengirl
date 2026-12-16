// Actual recorder + AtlasRoute reconstruction; all Vulkan/scene events are CPU models.
// No Vulkan headers, loader, driver, renderer or engine resource calls.
#define JR_CPU_TEST
#include "joint_recorder.cpp"
#include "joint_atlas_route.cpp"
#include <cstdio>
#include <cstdlib>
#include <thread>
#include <functional>
namespace {
unsigned checks=0,failures=0;
void check(bool pass,const char* name){++checks;if(!pass)++failures;std::printf("%s %s\n",pass?"PASS":"FAIL",name);}
void reset(){
 JointRecorder_Stop();
 JRConfig c{};c.version=JR_VERSION;c.bytes=sizeof(c);c.recordBytes=JR_RECORD_BYTES;
 c.producerCount=JR_PRODUCERS;c.capacity=JR_CAPACITY;c.framesInFlight=2;c.jobDepth=2;
 if(JointRecorder_Start(&c,sizeof(c))!=JR_OK)std::abort();
 jr::context.valid=JR_V_JOB|JR_V_SLOT|JR_V_ITERATION;jr::context.job=7;jr::context.iteration=42;jr::context.slot=0;
}
JRRecord* put(JRRecord r){jr::emit(r);return &streams[0].records[streams[0].count.load()-1];}
JRRecord base(uint64_t k){return jr::record(k);}
JRRecord command(uint64_t k,uint64_t c=10,uint64_t g=100){auto r=base(k);r.command=c;r.commandGeneration=g;r.valid|=JR_V_COMMAND;r.pass=2;return r;}
struct Fixture {JRRecord *geo,*o,*vmap,*imap,*life,*write,*writeEnd,*vb,*ib,*bind,*draw,*entry,*ret,*wait,*begin,*end,*indirect=nullptr;};
Fixture fixture(bool face=false,bool secondary=false,bool indirect=false,unsigned extraOwner=0,bool extraDraw=false){
 reset();Fixture f{};
 auto r=base(JR_BUFFER_MAP);r.data[0]=101;r.data[1]=1001;r.data[2]=104;r.data[4]=1872;f.vmap=put(r);
 r=base(JR_BUFFER_MAP);r.data[0]=102;r.data[1]=1002;r.data[2]=72;r.data[4]=72;f.imap=put(r);
 r=base(37);r.data[0]=1;r.data[1]=300001;r.data[2]=face?2:1;r.data[3]=101;r.data[4]=102;r.data[5]=36;r.data[6]=6;r.data[7]=24;r.data[8]=6;f.geo=put(r);
 r=base(JR_DRAW_OWNER);r.valid|=JR_V_OWNER|JR_V_MATERIAL;r.material=3000;r.data[1]=5;r.data[2]=1;r.data[3]=300001;
 r.data[4]=face?24:0;r.data[5]=face?6:36;r.data[24]=101;r.data[25]=102;f.o=put(r);
 if(extraOwner){auto a=r;if(extraOwner==2){a.data[3]=300003;a.data[1]=6;}put(a);}
 r=base(JR_DESC_ALLOC);r.valid|=JR_V_MATERIAL;r.material=3000;r.data[0]=44;f.life=put(r);
 r=base(JR_DESC_WRITE);r.valid|=JR_V_MATERIAL;r.material=3000;r.data[0]=77;r.data[1]=2;r.data[3]=44;
 r.data[4]=6;r.data[6]=1;r.data[7]=1;r.data[8]=555;r.data[9]=666;r.data[15]=777;f.write=put(r);
 r=base(JR_DESC_WRITE);r.valid|=JR_V_MATERIAL;r.material=3000;r.data[0]=77;r.data[30]=1;f.writeEnd=put(r);
 uint64_t c=secondary?20:10,g=secondary?200:100;
 r=command(JR_COMMAND,c,g);r.data[0]=1;f.begin=put(r);
 r=command(JR_PIPELINE,c,g);r.data[1]=999;put(r);
 r=command(JR_VERTEX_BIND,c,g);r.data[1]=1;r.data[3]=1001;f.vb=put(r);
 r=command(JR_INDEX_BIND,c,g);r.data[0]=1002;f.ib=put(r);
 r=command(JR_BIND,c,g);r.data[2]=1;r.data[3]=1;r.data[4]=44;f.bind=put(r);
 if(indirect){
  r=command(JR_INDIRECT_BYTES,c,g);r.data[0]=9999;r.data[1]=20;r.data[2]=20;
  uint32_t args[5]={face?6u:36u,1,face?60u:36u,2,5};std::memcpy(&r.data[3],args,20);f.indirect=put(r);
  r=command(JR_DRAW,c,g);r.data[0]=2;r.data[1]=9999;r.data[2]=20;r.data[3]=1;r.data[4]=20;f.draw=put(r);
 }else{
  r=command(JR_DRAW,c,g);r.data[0]=1;r.data[1]=face?6:36;r.data[2]=1;r.data[3]=face?60:36;r.data[4]=2;r.data[5]=5;f.draw=put(r);if(extraDraw)put(r);
 }
 r=command(JR_COMMAND,c,g);r.data[0]=2;f.end=put(r);
 if(secondary){
  r=command(JR_COMMAND);r.data[0]=1;put(r);
  r=command(JR_EXECUTE);r.data[0]=20;r.data[1]=200;r.data[2]=1;put(r);
  r=command(JR_COMMAND);r.data[0]=2;put(r);
 }
 r=command(JR_SUBMIT);r.submit=800;r.valid|=JR_V_SUBMIT;r.data[0]=1;r.data[1]=900;r.data[2]=901;
 r.data[5]=10;r.data[8]=1;r.data[9]=1;r.data[13]=1;f.entry=put(r);
 r.data[13]=2;f.ret=put(r);
 jr::noteSubmit(0,800,901,true);jr::fenceWait(0,901,0);f.wait=&streams[0].records[streams[0].count.load()-1];
 return f;
}
bool unavailable(){
 JRAtlasRouteV1 row;std::memset(&row,0xa5,sizeof(row));auto copy=row;
 auto code=JointRecorder_AtlasRoute(300001,4,&row,sizeof(row));
 return code==JR_UNAVAILABLE && !std::memcmp(&row,&copy,sizeof(row));
}
void negative(const char* name,const std::function<void(Fixture&)>& change){
 auto f=fixture();change(f);check(unavailable(),name);
}
}
int main(){
 auto f=fixture();JRAtlasRouteV1 row{};
 f.o->data[2]=2;check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==0,"actual-owner schema2 preserves AtlasRoute ABI");
 f=fixture();
 check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==JR_OK,"normal whole-mesh completed route");
 check(sizeof(row)==256 && row.valid==511 && row.requestedFirst==24 && row.requestedCount==6 &&
  row.actualFirst==36 && row.actualCount==36 && row.emitter==1,"ABI TE4 and atlas-rebased whole range distinct");
 check(row.material==3000 && row.vertexBuffer==101 && row.indexBuffer==102 && row.texture==777 &&
  row.view==555 && row.sampler==666 && row.descriptorSet==44,"actual logical handles descriptor values");
 check(row.geometryOrdinal==f.geo->eventOrdinal && row.drawOrdinal==f.draw->eventOrdinal &&
  row.descriptorOrdinal==f.write->eventOrdinal && row.submitOrdinal==f.ret->eventOrdinal &&
  row.completionOrdinal==f.wait->eventOrdinal && row.recordOrdinal>row.completionOrdinal,"reconstructible source ordinals");
 check(streams[0].records[streams[0].count.load()-1].kind==38 &&
  streams[0].records[streams[0].count.load()-1].data[31]==0,"snapshot payload self-reference explicitly zero");
 f=fixture(true);check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==0 && row.emitter==2 &&
  row.actualFirst==60 && row.actualCount==6 && row.requestedFirst==24,"per-face submitted range");
 fixture(false,true);check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==0 && row.command==20 && row.commandGeneration==200,"cached secondary effective bind");
 fixture(false,true,true);check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==0,"cached secondary indirect bytes");
 negative("CPU completion cannot replace fence",[](Fixture& a){a.wait->kind=JR_JOB;});
 negative("failed submit",[](Fixture& a){a.ret->data[3]=uint64_t(-1);});
 negative("missing submit return",[](Fixture& a){a.ret->kind=JR_JOB;});
 negative("missing submit entry",[](Fixture& a){a.entry->kind=JR_JOB;});
 negative("submit argument mismatch",[](Fixture& a){a.ret->data[1]++;});
 negative("fence identity mismatch",[](Fixture& a){a.wait->data[0]++;});
 negative("fence epoch mismatch",[](Fixture& a){a.wait->fenceEpoch++;});
 negative("initial unknown fence",[](Fixture& a){a.wait->data[4]=1;});
 negative("failed fence wait",[](Fixture& a){a.wait->data[1]=2;});
 negative("slot mismatch",[](Fixture& a){a.wait->slot=1;});
 negative("unknown iteration",[](Fixture& a){a.ret->valid&=~JR_V_ITERATION;});
 negative("recovery submit unsupported",[](Fixture& a){a.entry->data[0]=a.ret->data[0]=3;});
 negative("fallback lacks generated selection",[](Fixture& a){a.geo->kind=JR_JOB;});
 negative("wrong generated buffers",[](Fixture& a){a.geo->data[3]++;});
 negative("requested face geometry mismatch",[](Fixture& a){a.geo->data[7]=0;});
 fixture(false,false,false,1);check(unavailable(),"ambiguous duplicated owner");
 fixture(false,false,false,0,true);check(unavailable(),"ambiguous duplicate submitted draw");
 negative("unknown owner",[](Fixture& a){a.o->valid&=~JR_V_OWNER;});
 negative("missing material bind",[](Fixture& a){a.bind->kind=JR_JOB;});
 negative("dynamic offsets unsupported",[](Fixture& a){a.bind->data[5]=1;});
 negative("wrong actual descriptor set",[](Fixture& a){a.bind->data[4]++;});
 negative("descriptor free latest",[](Fixture& a){a.life->kind=JR_DESC_FREE;});
 negative("missing descriptor return",[](Fixture& a){a.writeEnd->kind=JR_JOB;});
 negative("descriptor call mismatch",[](Fixture& a){a.writeEnd->data[0]++;});
 negative("wrong logical texture",[](Fixture& a){a.write->data[15]=0;});
 negative("unknown full buffer generation",[](Fixture& a){a.vmap->data[0]++;});
 negative("actual Vulkan buffer mismatch",[](Fixture& a){a.vb->data[3]++;});
 negative("vertex byte address mismatch",[](Fixture& a){a.vmap->data[2]++;});
 negative("index byte address mismatch",[](Fixture& a){a.imap->data[2]++;});
 negative("wrong index format",[](Fixture& a){a.ib->data[2]=1;});
 negative("missing command end",[](Fixture& a){a.end->kind=JR_JOB;});
 negative("failed command begin",[](Fixture& a){a.begin->data[1]=1;});
 negative("draw excluded from target instance",[](Fixture& a){a.draw->data[5]=6;});
 negative("draw outside selected pass",[](Fixture& a){a.draw->pass=3;});
 negative("recorded trace gap",[](Fixture&){auto r=base(JR_GAP);put(r);});
 f=fixture(false,false,true);f.indirect->kind=JR_JOB;check(unavailable(),"missing actual indirect bytes");
 f=fixture(false,false,false,2);
 check(JointRecorder_AtlasRoute(300001,4,&row,sizeof(row))==0 && row.valid==255,"shared material explicitly unavailable for exclusive fault scope");
 f=fixture();auto newer=*f.wait;newer.data[2]=999;put(newer);check(unavailable(),"no fallback from newest unresolved completed submit");
 f=fixture();auto before=row;
 check(JointRecorder_AtlasRoute(300001,4,&row,255)==JR_CAPACITY_ERROR && !std::memcmp(&before,&row,sizeof(row)),"short buffer untouched");
 check(JointRecorder_AtlasRoute(300001,4,nullptr,256)==JR_CAPACITY_ERROR,"null output");
 check(JointRecorder_AtlasRoute(300001,3,&row,256)==JR_BAD_SCHEMA && !std::memcmp(&before,&row,sizeof(row)),"unsupported face untouched");
 check(JointRecorder_AtlasRoute(1,4,&row,256)==JR_BAD_SCHEMA,"unsupported root");
 queryBusy.test_and_set();check(JointRecorder_AtlasRoute(300001,4,&row,256)==JR_BUSY,"nonwaiting contention");queryBusy.clear();
 jr::Prefix p;check(jr::prefixRead(p),"actual immutable prefix admission");
 auto n=p.counts[0];put(base(JR_JOB));check(p.counts[0]==n && jr::prefixAt(p,0,n)==nullptr,"later append excluded from prefix");
 check(JointRecorder_Stop()==JR_BUSY,"Stop observes admitted prefix");
 JRConfig configCopy=config;check(JointRecorder_Start(&configCopy,sizeof(configCopy))==JR_BAD_STATE,"restart prohibited during prefix");
 check(!jr::prefixValid(p),"closed recording invalidates snapshot");jr::prefixRelease(p);check(JointRecorder_Stop()==JR_OK,"prefix release permits Stop");
 f=fixture();overflow.store(1);check(unavailable(),"global overflow rejects before copy");
 f=fixture();streams[0].dropped=1;check(unavailable(),"producer dropped record rejects");
 f=fixture();jr::Prefix bounded;jr::prefixRead(bounded);Query q{bounded};q.visits=JR_ATLAS_SCAN_BUDGET;
 check(q.at(0,0)==nullptr && q.reason==1,"finite record visit budget");jr::prefixRelease(bounded);
 f=fixture();auto oldEpoch=epoch.load();fixture();check(epoch.load()>oldEpoch &&
 JointRecorder_AtlasRoute(300001,4,&row,256)==0,"new epoch reconstructs fresh completed provenance");
 std::printf("RESULT checks=%u failures=%u sizeofQuery=%zu sizeofGuard=%zu\n",checks,failures,sizeof(Query),sizeof(Guard));
 if(!failures)std::puts("PASS AtlasRoute actual helper controls");
 return failures?1:0;
}
