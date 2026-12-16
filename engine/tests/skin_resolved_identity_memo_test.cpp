#include "skin_resolved_identity_memo.h"
#include <unordered_map>
#include <stdexcept>
#include <cstdio>
#include <vector>
static void require(bool b, const char* s) { if (!b) throw std::runtime_error(s); }
struct SkinResolvedIdentityMemoTestAccess {
    static void corrupt(SkinResolvedIdentityMemo& memo, const float* key, const float* wrong) {
        for (auto& e : memo._entries) if (e.valid && e.key == key) e.value = wrong;
    }
};
int main() {
    try {
        std::vector<float> storage(32768);
        std::unordered_map<const float*,const float*> mapping;
        for (size_t i=0;i<8192;i+=2) mapping[&storage[i]]=&storage[16384+i];
        auto lookup=[&](const float* p) { auto it=mapping.find(p);return it==mapping.end()?p:it->second; };
        uint64_t checked=0,hits=0;
        // Each new frame has changed translations and a fresh memo. Exact keys
        // resolve collisions; unmapped keys and nullptr retain identity.
        for (int frame=0;frame<20;++frame) {
            for(auto& [key,value]:mapping) value=&storage[16384+(key-storage.data()+frame)%8192];
            SkinResolvedIdentityMemo memo;
            for (size_t i=0;i<8192;++i) for(int repeat=0;repeat<3;++repeat) {
                const float* key=&storage[i];
                require(memo.resolve(key,lookup,true)==lookup(key),"mapped or absent identity differs");++checked;
            }
            require(memo.resolve(nullptr,lookup,true)==nullptr,"null fallback changed");
            require(memo.mismatches==0 && memo.hits>0 && memo.misses>0,"oracle or coverage failed");
            hits+=memo.hits;
        }
        SkinResolvedIdentityMemo negative;
        const float* key=&storage[0];
        negative.resolve(key,lookup,true);
        SkinResolvedIdentityMemoTestAccess::corrupt(negative,key,&storage[32767]);
        require(negative.resolve(key,lookup,true)!=lookup(key) && negative.mismatches==1,
                "corrupted cached return was not detected");
        SkinResolvedIdentityMemo comparator;
        require(comparator.resolve(key,lookup,true,true)==lookup(key),"comparator control changed live pointer");
        comparator.resolve(key,lookup,true,true);
        require(comparator.injections==1 && comparator.mismatches==1,"comparator negative control failed");
        std::printf("PASS identity memo: %llu independent comparisons, %llu hits, 20 changed jobs, null/absent/collisions, cached-return NEGCTL and comparator NEGCTL\n",
                    (unsigned long long)checked,(unsigned long long)hits);
        return 0;
    } catch(const std::exception& e) {std::fprintf(stderr,"FAIL: %s\n",e.what());return 1;}
}
