#pragma once
#include <stdint.h>
#if defined(_WIN32)
#define RP977_API __declspec(dllexport)
#else
#define RP977_API
#endif
#ifdef __cplusplus
extern "C" {
#endif
/* Additive ABI v1. All calls belong to the application's bound render phase.
 * No implicit wait, scene commit, renderer initialization, or texture upload.
 * The app owns UUID/generation/world-transform and completed-publication inputs.
 * Native owns GPU capture/filtering/publication and environment readiness. */
enum RP977Status {
 RP977_OK=0, RP977_BAD_INPUT=1, RP977_UNSUPPORTED=2, RP977_STALE=3,
 RP977_CAPACITY=4, RP977_NOT_FOUND=5, RP977_NOT_READY=6, RP977_BUSY=7
};
enum RP977Shape { RP977_STATIC_SPHERE=1 };
enum RP977State {
 RP977_ABSENT=0, RP977_PENDING=1, RP977_CAPTURING=2,
 RP977_FILTERING=3, RP977_READY=4, RP977_UNAVAILABLE=5, RP977_RETIRED=6
};
/* 128 bytes, natural 8-byte alignment. UUID is wire order; no integer swap.
 * centerEngine=(-SL.y, SL.z, -SL.x), radius=uniform world diameter/2.
 * Parent transforms must already be resolved. shape=1 only.
 * rawParams preserves EXACT 9 bytes: LE float ambiance, LE float clip, flags.
 * Initially supported rawParams == nine zero bytes (the captured static class).
 * raw clip0 uses the existing renderer near plane0.1m; nonzero is unsupported.
 * reserved bytes/words MUST be zero. size=128/version=1. */
typedef struct RP977Probe {
 uint32_t size, version;                          /* 0,4 */
 uint64_t sceneEpoch, objectGeneration, sourceRevision; /* 8,16,24 */
 uint8_t uuid[16];                                /* 32 */
 uint32_t localID, shape;                         /* 48,52 */
 float centerEngine[3], radius;                   /* 56,68 */
 uint8_t rawParams[9], reservedBytes[7];           /* 72,81 */
 uint64_t sceneRevision, materialRevision, environmentRevision; /* 88,96,104 */
 uint32_t reserved[4];                            /* 112 */
} RP977Probe;
/* Exact lifecycle key; size=40/version=1. Never delete by localID alone. */
typedef struct RP977Key {
 uint32_t size, version;
 uint64_t sceneEpoch, objectGeneration;
 uint8_t uuid[16];
} RP977Key;
/* Completion of the app's coherent native scene/material/environment delivery.
 * size=48/version=1. Monotonic revisions; no main-camera/delta completeness claim.
 * Native independently obtains full resident world inputs and resource readiness. */
typedef struct RP977Publication {
 uint32_t size, version;
 uint64_t sceneEpoch, sceneRevision, materialRevision, environmentRevision;
 uint64_t publication;
} RP977Publication;
/* Caller zeroes output and sets size=96/version=1 before query.
 * readyGeneration zero => no published resource. faceMask is diagnostic only.
 * GPU readiness is native fence completion, never app publication alone. */
typedef struct RP977Observation {
 uint32_t size, version;
 uint64_t sceneEpoch, objectGeneration, sourceRevision, readyGeneration;
 uint64_t capturedSceneRevision, capturedMaterialRevision, capturedEnvironmentRevision;
 uint32_t state, status, faceMask, flags;
 uint64_t publication, reserved;
} RP977Observation;
RP977_API int32_t renderer_reflection_reset_v1(uint64_t sceneEpoch);
RP977_API int32_t renderer_reflection_upsert_v1(const RP977Probe* probe);
RP977_API int32_t renderer_reflection_remove_v1(const RP977Key* key);
RP977_API int32_t renderer_reflection_commit_v1(const RP977Publication* publication);
RP977_API int32_t renderer_reflection_query_v1(const RP977Key* key, RP977Observation* out);
#ifdef __cplusplus
}
static_assert(sizeof(RP977Probe)==128,"probe ABI");
static_assert(sizeof(RP977Key)==40,"key ABI");
static_assert(sizeof(RP977Publication)==48,"publication ABI");
static_assert(sizeof(RP977Observation)==96,"observation ABI");
#endif
