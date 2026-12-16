/* particle-wire-selftest only (lane-GRATE 2026-11-04): Renderer.ParticleWire's three engine imports,
 * so the pure modules link without the engine DLL. The selftest drives reconcileWires/reconcileFrame
 * with its own fake engine and never calls these; each answers PW_NOT_INITIALIZED (5) if it ever is. */
#include <stdint.h>
int32_t renderer_particle_wire_create_v1(const void* wire, uint64_t* handle) { (void)wire; (void)handle; return 5; }
int32_t renderer_particle_wire_destroy_v1(uint64_t handle) { (void)handle; return 5; }
int32_t renderer_particle_wire_status_v1(uint64_t handle) { (void)handle; return 5; }
