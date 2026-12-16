#pragma once
#include "joint_recorder.h"
#include <atomic>
#include <cstring>
#include <type_traits>
namespace jr {
template<class T> uint64_t bits(T v) {
 if constexpr(std::is_pointer<T>::value) return reinterpret_cast<uint64_t>(v);
 else return static_cast<uint64_t>(v);
}
struct Context {
 uint64_t valid=0, iteration=0, externalOrdinal=0, job=0, slot=0, pass=0;
 uint64_t uuidLo=0, uuidHi=0, version=0, mutationOrdinal=0;
};
extern thread_local Context context;
struct ContextScope { Context saved=context; ~ContextScope(){context=saved;} };
void admitCapture(uint64_t job,const Context&);
void outputSubmitted(uint64_t command,uint64_t submit,bool success);
struct Prefix { uint64_t epoch=0, counts[JR_PRODUCERS]{}; bool admitted=false; };
bool prefixRead(Prefix&);
bool prefixValid(const Prefix&);
void prefixRelease(Prefix&);
const JRRecord* prefixAt(const Prefix&,uint64_t producer,uint64_t index);
bool enabled();
uint64_t nextId();
uint64_t emit(JRRecord record);
JRRecord record(uint64_t kind);
void gap(uint64_t reason, uint64_t a=0, uint64_t b=0);
bool selected(uint64_t material);
uint64_t owner(uint64_t material);
uint64_t generation(uint64_t command);
uint64_t beginCommand(uint64_t command, uint64_t level, int32_t result);
void endCommand(uint64_t command, int32_t result);
void execute(uint64_t primary, uint64_t secondary, bool cached, uint64_t pass=0);
void publish(uint64_t job, uint64_t slot, uint64_t token);
void enterJob(uint64_t job, uint64_t slot);
void enterSlot(uint64_t slot);
void fenceWait(uint64_t slot, uint64_t fence, int32_t result);
uint64_t fenceEpoch(uint64_t slot);
uint64_t priorSubmit(uint64_t slot);
void noteSubmit(uint64_t slot, uint64_t submit, uint64_t fence, bool success);
bool dropDirty(const uint8_t uuid[16], bool changed, uint64_t action);
bool holdTexture(uint64_t handle, uint64_t view);
void textureRetired(uint64_t handle, uint64_t view);
bool leaseLive();
void releaseLease();
bool substitute(uint64_t material, uint64_t slot, uint64_t binding,
 uint64_t logicalTexture, uint64_t& finalView, bool deferred);
JRFaultScope faultScope();
void pending(uint64_t material, uint64_t set, uint64_t slot, uint64_t reason);
void descriptorLifetime(uint64_t material, uint64_t set, uint64_t pool,
 uint64_t slot, int32_t result, bool allocate);
uint64_t snapshotUBO(uint64_t material,uint64_t slot,const void* data,uint64_t bytes);
uint64_t bufferBytes(uint64_t handle,uint64_t type,const void* data,uint64_t bytes);
void setOutputWriter(uint64_t command, uint64_t shadowGeneration);
uint64_t commandShadowWriter(uint64_t command);
void completeCaptures(uint64_t slot,uint64_t fence,uint64_t retiredSubmit);
void submitCaptures(uint64_t job,uint64_t submit,bool success);
}
#ifdef JOINT_NATIVE_RECORDER
#define JR_HOOK(...) do { if(jr::enabled()) { __VA_ARGS__; } } while(0)
#else
#define JR_HOOK(...) do {} while(0)
#endif
