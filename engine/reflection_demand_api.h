#pragma once
#include "reflection_probe_api.h"
#ifdef __cplusplus
extern "C" {
#endif
/* Additive bounded preparation snapshot; the five RP977 APIs are unchanged.
 * Ordinary bound app phase only. No fetch, upload, wait or scene mutation. */
enum RP977DemandKind {
 RP977_DEMAND_TEXTURE=1, RP977_DEMAND_MESH=2,
 RP977_DEMAND_MATERIAL_INSPECT=3, RP977_DEMAND_PARENT_INSPECT=4,
 RP977_DEMAND_GEOMETRY_INSPECT=5
};
enum RP977DemandReason {
 RP977_TEXTURE_LOOKUP_MISSING=10, RP977_MESH_REGISTRY_MISSING=20,
 RP977_MESH_READY_SET_MISSING=21, RP977_MESH_TIER_NOT_HOT=22,
 RP977_MESH_LOD_UNAVAILABLE=23, RP977_MATERIAL_UNRESOLVED=30,
 RP977_PARENT_UNRESOLVED=40, RP977_GEOMETRY_INVALID=50,
 RP977_SOURCE_CHANGED=51, RP977_PREPARATION_CAPACITY=52,
 RP977_GENERATED_VOLUME_REGISTRY_MISSING=53
};
enum RP977DemandFlags {
 RP977_DEMAND_COMPLETE=1, RP977_DEMAND_OVERFLOW=2,
 RP977_DEMAND_PREPARATION_OK=4, RP977_DEMAND_UNRESOLVED_IDENTITY=8,
 RP977_DEMAND_STALE_SOURCE=16
};
enum { RP977_DEMAND_MAX_ROWS=2048, RP977_LOD_UNKNOWN=0xffffffffu };
/* 128 bytes. UUIDs use wire byte order. selectedLOD: 0=high,1=medium,
 * 2=low,3=lowest,UINT32_MAX=not selected/unknown. No inferred LOD success.
 * reason is a versioned producer reason, sourceLine is diagnostic only.
 * An INSPECT row is NOT permission to issue a replacement asset request.
 * nativeHandle0 means absent/unbound, never a descriptor index.
 * distance/radius are actual selection operands, zero if not reached;
 * operandFlags bit0 says both operands were observed. */
typedef struct RP977Demand {
 uint32_t size,version,kind,reason;
 uint32_t face,selectedLOD,localID,sourceLine;
 uint8_t objectUUID[16],assetUUID[16],materialUUID[16];
 uint64_t nativeHandle;
 float distance,radius;
 uint32_t operandFlags,reserved0;
 uint64_t reserved[3];
} RP977Demand;
/* 136 bytes. attempt is a monotonic snapshot identity, ticketSerial identifies
 * the native capture ticket; query/readiness remains the existing API.
 * COMPLETE means all encountered unsatisfied obligations were retained.
 * It never means fetched/resident/complete cube. Overflow invalidates COMPLETE.
 * scene/transform are actual preparation snapshot generations. Other revisions
 * are the exact committed ticket inputs. frame/QPC describe preparation,
 * not an app replay index, GPU completion or presentation. */
typedef struct RP977DemandHeader {
 uint32_t size,version;
 uint64_t sceneEpoch,attempt,ticketSerial,publication,objectGeneration,sourceRevision;
 uint64_t sceneRevision,transformRevision,materialRevision,environmentRevision;
 uint64_t nativeFrame,preparationQPC;
 uint32_t rowCount,attemptedRows,gapMask,flags;
 uint8_t probeUUID[16];
} RP977DemandHeader;
/* expectedEpoch must be current; expectedAttempt0 requests latest atomically.
 * Caller supplies header size/version. Successful call copies header+all rows.
 * capacity<=2048. Insufficient capacity returns CAPACITY with header only.
 * No snapshot=>NOT_FOUND; mismatched epoch/attempt=>STALE; invalid args=>BAD_INPUT.
 * A successful copy may report OVERFLOW/unavailable: consumers must inspect
 * flags/reasons, reject stale source/probe identities, and never infer uptake.
 * No partial rows, allocation, dynamic growth or cross-epoch reuse. */
RP977_API int32_t renderer_reflection_demand_snapshot_v1(
 uint64_t expectedEpoch,uint64_t expectedAttempt,
 RP977DemandHeader* header,RP977Demand* rows,uint32_t capacity);
#ifdef __cplusplus
}
static_assert(sizeof(RP977Demand)==128,"demand row ABI");
static_assert(sizeof(RP977DemandHeader)==136,"demand header ABI");
#endif

