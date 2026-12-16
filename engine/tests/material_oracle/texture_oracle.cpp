#include "joint_recorder.h"
#include "../../renderer_api.cpp"
extern "C" __declspec(dllexport) int oracle_evict() {
    return getTextureManager().evictLRU(getTextureManager().lookupFrameNumber(), 0.0f, 128);
}

extern "C" __declspec(dllexport) int oracle_depth(const char* prefix) {
 return gEngine && gEngine->oracleCaptureDepth(prefix) ? 1 : 0;
}

extern "C" __declspec(dllexport) void oracle_stale_static_once() {
 if(gEngine) { callerMutationBarrier(); gEngine->_oracleForceStaticReuse=1; }
}

#include "scheduler_fixture.inc"

#ifdef JOINT_NATIVE_RECORDER
extern "C" __declspec(dllexport) int32_t JointRecorder_PrepareNative(){
 return gEngine?gEngine->jointRecorderPrepare():JR_UNAVAILABLE;
}
extern "C" __declspec(dllexport) int32_t JointRecorder_FinishNative(){
 return gEngine?gEngine->jointRecorderFinish():JR_UNAVAILABLE;
}
extern "C" __declspec(dllexport) int32_t JointRecorder_DisposeNative(){
 if(!gEngine)return JR_UNAVAILABLE;gEngine->jointRecorderDispose();return JR_OK;
}

#endif
