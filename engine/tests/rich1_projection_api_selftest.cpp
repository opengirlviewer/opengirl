#include "../legacy_texture_projection.cpp"
#include <atomic>
#include <cstdlib>
#include <iostream>
#include <new>
static std::atomic<long long> alive{0};
void* operator new(std::size_t n){if(void*p=std::malloc(n)){++alive;return p;}throw std::bad_alloc();}
void operator delete(void*p)noexcept{if(p){--alive;std::free(p);}}
void operator delete(void*p,std::size_t)noexcept{if(p){--alive;std::free(p);}}
static void check(bool b,const char*m){if(!b){std::cerr<<"FAIL "<<m<<"\n";std::exit(1);}}
int main(){
 auto before=alive.load();
 check(rich_projection_create(0,4,16)==nullptr,"bad capacity");
 void*p=rich_projection_create(8,4,32);check(p!=nullptr,"create");
 Update u{};u.id.b[15]=7;u.set=rich_projection::BD|rich_projection::BR|rich_projection::LEGACY|rich_projection::QUEUED;
 u.bd=10;u.br=2;u.ld=3;u.lr=4;
 check(rich_projection_stage(p,1,1,&u,1)==1,"stage");
 uint32_t slot;uint64_t token;check(rich_projection_prepare(p,&slot,&token)==1,"prepare");
 check(rich_projection_finish(p,slot,token,1)==1,"commit");
 uint64_t meta[6]{};check(rich_projection_metadata(p,slot,token,meta,6)==1&&meta[0]==1&&meta[4]==1&&meta[5]==1,"metadata");
 uint8_t id[16]{};check(rich_projection_member_at(p,slot,token,0,id)==1&&id[15]==7,"member identity");
 const uint8_t*ids;const float*dist;uint32_t n;
 check(rich_projection_distances(p,slot,token,&ids,&dist,&n)==1&&n==1&&ids[15]==7&&dist[0]==3,"actual distance POD");
 check(rich_projection_acquire(p,slot,token)==1,"reader acquire");
 rich_projection_destroy(p); // Owner gone; candidate+reader must keep allocation alive.
 check(rich_projection_release(p,slot,token)==1,"candidate release");
 float values[4]{};uint32_t flags=0;uint64_t identity=0;
 check(rich_projection_lookup(p,slot,token,u.id.b,values,&flags,&identity)==1&&values[0]==3&&values[1]==4&&identity!=0,"reader survives owner/candidate");
 check(rich_projection_release(p,slot,token)==1,"last reader release");
 check(alive.load()==before,"all owned allocations released by last reader");
 // Rejected publication keeps exact pending input and old coherent generation.
 p=rich_projection_create(8,4,32);check(rich_projection_stage(p,9,1,&u,1)==1,"second stage");
 check(rich_projection_prepare(p,&slot,&token)==1,"second prepare");
 check(rich_projection_finish(p,slot,token,0)==1,"reject");
 check(rich_projection_release(p,slot,token)==1,"reject candidate release");
 u.ld=1;check(rich_projection_stage(p,9,2,&u,1)==1,"latest overwrite after reject");
 check(rich_projection_prepare(p,&slot,&token)==1,"retry next frame");
 check(rich_projection_finish(p,slot,token,1)==1,"accept next frame");
 check(rich_projection_lookup(p,slot,token,u.id.b,values,&flags,&identity)==1&&values[0]==1,"latest exact");
 rich_projection_release(p,slot,token);rich_projection_destroy(p);
 check(alive.load()==before,"second lifetime balanced");
 std::cout<<"CABI PASS handle survives owner drop; dense member/distance POD; rejection retains latest; allocation balance\n";
}
