#ifndef BABY_JOINT_RECORDER_H
#define BABY_JOINT_RECORDER_H
/* Validation ABI v1. All integers are native little-endian fixed-width values.
 * No pointer, size_t, bool, Vulkan typedef, or C++ type crosses this ABI. */
#include <stdint.h>
#define JR_VERSION 1u
#define JR_PRODUCERS 32u
#define JR_CAPACITY 16384u /* Fixed diagnostic variant; preserved v1 structures. */
#define JR_RECORD_BYTES 384u
#define JR_RECORD_STORAGE_BYTES (1ull * JR_PRODUCERS * JR_CAPACITY * JR_RECORD_BYTES)
#define JR_CAPTURE_SLOTS 8u
#define JR_CAPTURE_SLOT_BYTES 33554432ull
#define JR_CAPTURE_STORAGE_BYTES 268435456ull
#define JR_TOTAL_PAYLOAD_BYTES (JR_RECORD_STORAGE_BYTES + JR_CAPTURE_STORAGE_BYTES)
#define JR_OK 0
#define JR_BAD_SCHEMA -1
#define JR_BAD_STATE -2
#define JR_CAPACITY_ERROR -3
#define JR_BUSY -4
#define JR_UNAVAILABLE -5
#define JR_V_ITERATION (1ull<<0)
#define JR_V_JOB (1ull<<1)
#define JR_V_COMMAND (1ull<<2)
#define JR_V_MATERIAL (1ull<<3)
#define JR_V_SLOT (1ull<<4)
#define JR_V_SUBMIT (1ull<<5)
#define JR_V_UUID (1ull<<6)
#define JR_V_OWNER (1ull<<7)
#define JR_V_CAPTURE (1ull<<8)
#define JR_V_MUTATION (1ull<<9)
enum JRKind {
 JR_EXTERNAL=1, JR_JOB=2, JR_SLOT_WAIT=3, JR_DESC_ALLOC=4, JR_DESC_FREE=5,
 JR_DESC_WRITE=6, JR_UBO_BYTES=7, JR_BIND=8, JR_DRAW=9, JR_COMMAND=10,
 JR_EXECUTE=11, JR_SUBMIT=12, JR_PRESENT=13, JR_TEXTURE=14,
 JR_PENDING=15, JR_FAULT=16, JR_CAPTURE=17, JR_STATIC_DIRTY=18,
 JR_GAP=19, JR_OUTPUT_WRITER=20, JR_DRAW_OWNER=21, JR_PIPELINE=22, JR_BUFFER_BYTES=23,
 JR_BUFFER_MAP=24, JR_VERTEX_BIND=25, JR_INDEX_BIND=26, JR_INDIRECT_BYTES=27
};
enum JRFault { JR_FAULT_NONE=0, JR_FAULT_LIVE_A=1, JR_FAULT_STATIC_DIRTY=2 };
/* Ordering between events is not inferred from these numeric IDs. eventOrdinal
 * is observation order; OA1's real STM ordinal/version belongs in payload. */
typedef struct JRRecord {
 uint64_t kind, valid, eventOrdinal, producer, threadId, clockTicks;
 uint64_t iteration, externalOrdinal, job, command, commandGeneration;
 uint64_t pass, material, slot, fenceEpoch, submit;
 uint64_t data[32];
} JRRecord;
typedef struct JRConfig {
 uint64_t version, bytes, recordBytes, producerCount, capacity;
 uint64_t framesInFlight, jobDepth, queryRotation;
 uint64_t runId, sourceIdentity, fixtureIdentity;
 uint64_t reserved[5];
} JRConfig;
typedef struct JRHeader {
 uint64_t version, bytes, recordBytes, producerCount, capacity, state;
 uint64_t eventCount, overflow, rejected, activeWriters, clockFrequency;
 uint64_t recordStorageBytes, captureStorageBytes, captureSlots, captureSlotBytes, runId;
 uint64_t stored[JR_PRODUCERS], dropped[JR_PRODUCERS];
} JRHeader;
typedef struct JRFaultScope {
 uint64_t version, bytes, mode, material, binding, slot;
 uint64_t oldTexture, newTexture, oldView, uuidLo, uuidHi, versionOrdinal;
 uint64_t selectedOwner, reserved[3];
} JRFaultScope;
/* Export metadata for retained image bytes. A successful submit and completed
 * fence are separate. shadowSubmit may predate main submit (retained map). */
typedef struct JRCapture {
 uint64_t version, bytes, status, id, job, submit, slot, fenceEpoch;
 uint64_t imageIndex, imageGeneration, shadowSubmit, shadowGeneration;
 uint64_t colorFormat, depthFormat, shadowFormat, width, height, shadowWidth, shadowHeight;
 uint64_t colorOffset, colorBytes, depthOffset, depthBytes, shadowOffset, shadowBytes;
 uint64_t totalBytes, completed, overflow, reserved[4];
 float view[16], projection[16], shadowVP[16];
 uint64_t reservedTail[8];
} JRCapture;
#ifdef _WIN32
# ifdef JR_BUILD
#  define JR_API __declspec(dllexport)
# else
#  define JR_API
# endif
#else
# define JR_API
#endif
#ifdef __cplusplus
extern "C" {
#endif
/* Configure/start only while renderer and external producers are quiescent.
 * Stop closes admission. BUSY means retry export after producers have exited;
 * no waiting, formatting, allocation or filesystem I/O occurs in a hook. */
JR_API int32_t JointRecorder_Start(const JRConfig*, uint64_t bytes);
JR_API int32_t JointRecorder_Stop(void);
JR_API int32_t JointRecorder_Header(JRHeader*, uint64_t bytes);
JR_API int32_t JointRecorder_Read(uint64_t producer, uint64_t first,
 JRRecord*, uint64_t capacity, uint64_t* total);
JR_API int32_t JointRecorder_Emit(const JRRecord*, uint64_t bytes);
/* Set only iteration/event context on this calling thread; native job assignment
 * explicitly copies it at publication. It never synthesizes a job from frame. */
JR_API int32_t JointRecorder_Context(uint64_t iteration, uint64_t externalOrdinal);
JR_API int32_t JointRecorder_ClearContext(void);
/* Per-table-call metadata, set and cleared by OA1 around each actual mutation;
 * ordinal=0 explicitly clears validity. It never stands in for batch membership. */
JR_API int32_t JointRecorder_Mutation(uint64_t uuidLo, uint64_t uuidHi,
 uint64_t version, uint64_t enqueueOrdinal);
JR_API int32_t JointRecorder_SelectMaterial(uint64_t material, uint64_t owner);
JR_API int32_t JointRecorder_LeaseTexture(uint64_t fullHandle);
JR_API int32_t JointRecorder_Fault(const JRFaultScope*, uint64_t bytes);
/* Arm names a real Haskell iteration before its publication. Native publication
 * atomically admits the matching plan before dispatch and attaches its actual
 * job ID. Only the first matching publication may consume it; late/unconsumed
 * requests are unavailable. RequestCapture cannot retroactively admit a job.
 * No guessed iteration+1 mapping.
 * Configure native staging before measurement. Fetch never schedules a readback.
 * Missing/failed/not-yet-completed output is JR_UNAVAILABLE, never relabeled. */
JR_API int32_t JointRecorder_PrepareNative(void);
JR_API int32_t JointRecorder_FinishNative(void);
JR_API int32_t JointRecorder_DisposeNative(void);
JR_API int32_t JointRecorder_ArmCapture(uint64_t iteration, uint64_t captureId);
JR_API int32_t JointRecorder_RequestCapture(uint64_t job, uint64_t captureId);
JR_API int32_t JointRecorder_Capture(uint64_t captureId, JRCapture*, uint64_t bytes,
 void* output, uint64_t capacity, uint64_t* required);
#ifdef __cplusplus
}
static_assert(sizeof(JRRecord)==384, "JRRecord ABI");
static_assert(sizeof(JRConfig)==128, "JRConfig ABI");
static_assert(sizeof(JRHeader)==640, "JRHeader ABI");
static_assert(sizeof(JRFaultScope)==128, "JRFaultScope ABI");
static_assert(sizeof(JRCapture)==512, "JRCapture ABI");
#endif
#endif
