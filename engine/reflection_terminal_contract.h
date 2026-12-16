#pragma once
#include <cstdint>
#include <cstring>
namespace rp977 {
// Validation input contract only. No UUID or renderer fallback is invented here.
inline bool parseTerminalUUID(const char* s,uint8_t out[16]) {
 if(!s||std::strlen(s)!=36)return false;
 unsigned n=0;int hi=-1;bool nonzero=false;
 for(unsigned i=0;i<36;++i){if(i==8||i==13||i==18||i==23){if(s[i]!='-')return false;continue;}
  const char c=s[i];int v=c>='0'&&c<='9'?c-'0':c>='a'&&c<='f'?c-'a'+10:c>='A'&&c<='F'?c-'A'+10:-1;
  if(v<0)return false;if(hi<0)hi=v;else{out[n]=uint8_t(hi*16+v);nonzero|=out[n++]!=0;hi=-1;}}
 return n==16&&nonzero;
}
inline bool terminalFaceEligible(bool reflection,bool perFace,bool legacy,bool missingLookup,const uint8_t* actual,const uint8_t* declared,bool enabled){
 return enabled&&reflection&&perFace&&legacy&&missingLookup&&actual&&declared&&std::memcmp(actual,declared,16)==0;
}
}
