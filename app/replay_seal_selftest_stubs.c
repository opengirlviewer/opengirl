/* replay-seal-selftest only (lane-GUI 2026-12-19, SEAL item 3): the library's Viewer.ReplayAssets imports
 * engine_capture_miss_note (an engine DLL export), so an exe that links ReplayAssets.o needs it resolved. The
 * selftest never reaches the replay capture-miss path (it calls lookupBundleAssetIn / storeBundleAsset /
 * bundleHas and the NetworkReplay serve path only), so this stub is never called. Same pattern as
 * app/mesh_hit_selftest_stubs.c. */
#include <stdint.h>
void engine_capture_miss_note(const uint8_t* uuid16, uint8_t kind) { (void)uuid16; (void)kind; }
