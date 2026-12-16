#include "../shadow_ticket_lifecycle.h"
#include <cassert>
#include <memory>
#include <cstdio>

int main() {
    ShadowTicketLifecycle<2> life;
    int releases=0;
    auto ticket=[&](uint64_t gen){
        auto t=std::make_unique<ShadowTicketLifecycle<2>::Ticket>();
        t->sourceGeneration=gen;
        t->release=[&]{++releases;};
        return t;
    };
    assert(life.stage(ticket(1)));
    assert(life.cancelUnrecorded() && releases==1);
    assert(life.stage(ticket(2)));
    assert(!life.submit(0,false));
    assert(life.uncertain() && releases==1);
    assert(!life.fence(0,true) && releases==1);
    assert(!life.stage(ticket(3)));
    assert(releases==2); // rejected ticket releases itself
    assert(!life.idle(false) && releases==2);
    assert(life.idle(true) && releases==3);
    assert(life.stage(ticket(4)));
    assert(life.submit(1,true));
    assert(!life.fence(0,true) && releases==3);
    assert(!life.fence(1,false) && releases==3);
    assert(life.fence(1,true) && releases==4);
    assert(life.stage(ticket(5)));
    assert(life.submit(0,true));
    assert(life.idle(true) && releases==5);
    std::puts("shadow_ticket_lifecycle_control PASS");
}
