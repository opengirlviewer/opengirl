#include "../renderer_c_api.h"
#include <iostream>
int main() {
    int rc=engine_legacy_route_cpu_control();
    std::cout<<"RICH1 actual skinned recipe/mixed-route controls rc="<<rc<<"\n";
    return rc;
}
