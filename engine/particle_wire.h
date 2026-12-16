#pragma once
#include <stdint.h>
// Additive Stage-A ABI. All vectors are already resolved ENGINE WORLD coordinates.
// Static source pose only; no parent tracking, wind, target, ribbon or extended blend semantics.
// Version 2 (grate fog, 2026-11-04) gives the first four v1 reserved words to the emitter's world rotation, so ANGLE_CONE
// can be aimed. Same 192 bytes; a v1 wire stays valid (its rotation words must be zero, as reserved words were).
typedef struct ParticleWireV1 {
 uint32_t version, bytes, pattern, flags; // v1|v2, sizeof; DROP=1/EXPLODE=2, ANGLE_CONE=8 (v2 only); interpolation bits 1/2 only
 uint8_t uuid[16];
 uint64_t texture;
 float position[3], acceleration[3];
 float startColor[4], endColor[4];
 float startScale[2], endScale[2];
 float sourceMaxAge, sourceStartAge, particleLifetime, burstPeriod, burstRadius, speedMin, speedMax;
 uint32_t burstCount;
 float angularVelocity[3], innerAngle, outerAngle; // nonzero angular velocity unsupported; angles bound the ANGLE_CONE band
 float rotation[4]; // v2: unit quaternion (w,x,y,z), emitter local -> engine world; v1: all zero
 uint32_t reserved[3];
} ParticleWireV1;
#ifdef __cplusplus
static_assert(sizeof(ParticleWireV1)==192,"ParticleWireV1 ABI");

#endif
enum ParticleWireStatus { PW_OK=0, PW_INVALID=1, PW_UNSUPPORTED=2, PW_CAPACITY=3, PW_STALE=4, PW_NOT_INITIALIZED=5, PW_CLOCK_RANGE=6 };
