#include "../shadow_distance_policy.h"
#include <cassert>
#include <limits>

int main() {
    ShadowDistancePolicy p;
    assert(p.avatarRequest == 0 && p.objectRequest == 0);
    assert(p.avatarEffective == 32 && p.objectEffective == 32);
    assert(p.setDrawDistance(128));
    assert(p.avatarEffective == 128 && p.objectEffective == 128);
    assert(!p.setDrawDistance(128));
    assert(!p.setRequests(24, 0));
    assert(p.avatarEffective == 128 && p.objectEffective == 128);
    assert(p.avatarRequest == 0 && p.objectRequest == 0);
    assert(p.setDrawDistance(512));
    assert(p.avatarEffective == 512 && p.objectEffective == 512);
    assert(!p.setRequests(0, 0));
    assert(p.avatarEffective == 512 && p.objectEffective == 512);
    assert(p.setDrawDistance(16));
    assert(p.avatarEffective == 16 && p.objectEffective == 16);
    assert(!p.setRequests(-1, 24));
    assert(!p.setRequests(3, 24));
    assert(!p.setRequests(std::numeric_limits<float>::quiet_NaN(), 24));
    assert(p.avatarRequest == 0 && p.objectRequest == 0);
    assert(!p.setDrawDistance(513));
    assert(!p.setDrawDistance(std::numeric_limits<float>::infinity()));
    assert(p.drawDistance == 16);
}
