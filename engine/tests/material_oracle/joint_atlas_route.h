#pragma once
#include "joint_recorder.h"
/* NEW validation API, absent from37cc provider. Exact little-endian256-byte row.
 * Route selection: root300001/300002/300003, requested TE4 ONLY, generated volume,
 * main G-buffer pass2, newest recorded fence retirement with a prior submit.
 * That submit must succeed and contain the selected main route; shadow-only or
 * otherwise unsupported newest retirements are unavailable (no older fallback).
 * Exactly one matching submitted instance/range. No fallback to an older success.
 * Whole-mesh emitter keeps actualFirst/Count separate from requested24/6.
 * A valid row is historical completed provenance, NOT current resource residency.
 */
#define JR_ATLAS_VERSION 1ull
#define JR_ATLAS_BYTES 256ull
#define JR_ATLAS_GENERATED (1ull<<0)
#define JR_ATLAS_OWNER (1ull<<1)
#define JR_ATLAS_BUFFERS (1ull<<2)
#define JR_ATLAS_DESCRIPTOR (1ull<<3)
#define JR_ATLAS_SUBMITTED (1ull<<4)
#define JR_ATLAS_FENCE_COMPLETED (1ull<<5)
#define JR_ATLAS_UNIQUE_ROUTE (1ull<<6)
#define JR_ATLAS_COMMAND_COMPLETE (1ull<<7)
#define JR_ATLAS_REQUIRED 255ull
/* OPTIONAL fact: no different root in the same submitted owner table shares M.
 * The fixed live-A scope MUST require this; absence means unavailable fault scope.
 * Recreated material/nonfiring fault remains separately unavailable. */
#define JR_ATLAS_MATERIAL_EXCLUSIVE (1ull<<8)
#define JR_ATLAS_SCAN_BUDGET 1048576ull
typedef struct JRAtlasRouteV1 {
 uint64_t version,bytes,valid,status,root,requestedFace,requestedFirst,requestedCount;
 uint64_t actualFirst,actualCount,emitter,material,vertexBuffer,indexBuffer,descriptorSet;
 uint64_t texture,view,sampler,slot,job,iteration,command,commandGeneration;
 uint64_t submit,fence,fenceEpoch,geometryOrdinal,drawOrdinal,descriptorOrdinal;
 uint64_t submitOrdinal,completionOrdinal,recordOrdinal;
} JRAtlasRouteV1;
/* vertexBuffer/indexBuffer are full logical generation handles; actual Vulkan
 * buffer/offset/index-format arguments remain at drawOrdinal's command and the
 * referenced existing JR_BUFFER_MAP records. geometryOrdinal names the actual
 * generated-registry selection, not a fabricated registration timestamp.
 * descriptorOrdinal names the actual binding6 write; its matching return is required.
 * submitOrdinal names its actual successful return; completionOrdinal the fence wait.
 * recordOrdinal names the exported snapshot event (payload's self-reference is0).
 *
 * Exact bytes256 required. Null/short/wrong root/face rejected before writing.
 * JR_OK copies ONE fully valid row. Every other result leaves all output bytes intact.
 * Concurrent call returns JR_BUSY without waiting. Overflow/unknown/ambiguous/
 * exhausted scan budget returns JR_UNAVAILABLE, never partial success.
 * A bounded immutable prefix is read once; no engine getter, barrier, wait, retry,
 * renderer callback or allocation. Source changes after that prefix are not inferred.
 */
#ifdef __cplusplus
extern "C" {
#endif
JR_API int32_t JointRecorder_AtlasRoute(uint64_t root,uint64_t requestedFace,JRAtlasRouteV1*,uint64_t bytes);
#ifdef __cplusplus
}
static_assert(sizeof(JRAtlasRouteV1)==256,"AtlasRoute ABI");
#endif
