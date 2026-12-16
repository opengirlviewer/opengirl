#pragma once
#include <stdint.h>
#ifdef _WIN32
#define J7_API __declspec(dllexport)
#else
#define J7_API
#endif
#ifdef __cplusplus
extern "C" {
#endif
/* One fixture case per process, call on one app OS thread, recorder active.
 * Queue once, let the normal renderer process uploads, Prepare only when resident.
 * Apply only changes this fixture's two scene IDs; never initializes/renders.
 * 0=success, -1=bad arguments, -2=bad state, -4=contended, -5=not resident/failure.
 * After a partial native failure the fixture becomes failed; no retry.
 */
/* Opt-in one-shot input, before the first JointRecorder_Start. Pass nonnegative
 * finite float32 bits in the low32 bits (e.g. 0x41480000 = 12.5 seconds).
 * Default: unmodified real elapsed shader time. No disable/rearm after Start.
 * 0=accepted; -1=invalid bits; -2=already configured or sealed by Start.
 * Configuration may precede renderer initialization; never changes real clocks. */
J7_API int32_t J7Fixture_ShaderTime(uint64_t float32Bits);
J7_API int32_t J7Fixture_Queue(void);
/* Opt-in surface witness setup: same five uploads plus zero-R transmission texture,
 * actual main-stage creation export; permits appended forward cases32..43. */
J7_API int32_t J7Fixture_QueueSurface(void);
J7_API int32_t J7Fixture_Prepare(uint32_t caseId);
J7_API int32_t J7Fixture_Apply(uint32_t includeCaster);
#ifdef __cplusplus
}
#endif
