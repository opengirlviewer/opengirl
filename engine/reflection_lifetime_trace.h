#pragma once
// Removable validation-only journal. Never enables itself or changes renderer decisions.
#include <windows.h>
#include <atomic>
#include <cstdint>
#include <initializer_list>
#include <stdexcept>
namespace rp977 {
inline void lifetimeTrace(uint64_t event,std::initializer_list<uint64_t> values){
 struct Journal {
  HANDLE file=INVALID_HANDLE_VALUE;uint64_t sequence=0;std::atomic_flag busy=ATOMIC_FLAG_INIT;
  Journal(){char path[4096];DWORD n=GetEnvironmentVariableA("OA2_REFLECTION_LIFETIME_TRACE",path,sizeof(path));
   if(!n)return;if(n>=sizeof(path))throw std::runtime_error("RP trace path");
   file=CreateFileA(path,GENERIC_WRITE,FILE_SHARE_READ,nullptr,CREATE_NEW,FILE_ATTRIBUTE_NORMAL,nullptr);
   if(file==INVALID_HANDLE_VALUE)throw std::runtime_error("RP trace fresh output");
  }
  ~Journal(){if(file!=INVALID_HANDLE_VALUE)CloseHandle(file);}
 };
 static Journal j;if(j.file==INVALID_HANDLE_VALUE)return;
 if(j.busy.test_and_set())throw std::runtime_error("RP trace concurrent writer");
 struct Release{std::atomic_flag& f;~Release(){f.clear();}} release{j.busy};
 if(values.size()>12||j.sequence>=16384)throw std::runtime_error("RP trace bounded overflow");
 LARGE_INTEGER q{};if(!QueryPerformanceCounter(&q))throw std::runtime_error("RP trace QPC");
 uint64_t row[16]={++j.sequence,event,uint64_t(q.QuadPart),GetCurrentThreadId()};unsigned i=4;
 for(auto v:values)row[i++]=v;DWORD bytes=0;
 if(!WriteFile(j.file,row,sizeof(row),&bytes,nullptr)||bytes!=sizeof(row))throw std::runtime_error("RP trace write failed");
}
template<class T> inline uint64_t traceBits(T v){return (uint64_t)(uintptr_t)v;}
// Observe the existing call exactly once; no additional synchronization.
template<class Device,class Call> inline auto traceShutdownIdle(Device device,Call call)->decltype(call()){
 lifetimeTrace(40,{traceBits(device)});
 auto result=call();
 lifetimeTrace(41,{traceBits(device),uint64_t(uint32_t(result))});
 return result;
}
}
