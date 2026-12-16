/* mesh-hit-selftest only (lane-HPFEED 2026-11-30, MESH-HIT): the library's Viewer.ReplayAssets imports
 * engine_capture_miss_note (engine/avatar_wait.cpp, an engine DLL export), and Viewer.MeshCache pulls ReplayAssets.o,
 * so the selftest did not link without the engine DLL (BoxName build of 94f8c6c15: ld.lld undefined symbol). The selftest
 * runs with replay INACTIVE (its PRE checks that before H4 / H4N), so the replay capture-miss path never runs and this
 * stub is never called. Same pattern as app/particle_wire_selftest_stubs.c. */
#include <stdint.h>
void engine_capture_miss_note(const uint8_t* uuid16, uint8_t kind) { (void)uuid16; (void)kind; }
