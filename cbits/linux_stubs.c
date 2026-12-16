/* Linux stubs for FFI functions not yet in the Linux engine build.
   These no-op until the engine is rebuilt with support. */

#include <stdint.h>
#include <string.h>

/* WndProc forwarding — Windows-only concept, no-op on Linux */
uint8_t renderer_forward_wndproc(void* hwnd, uint32_t msg, uintptr_t wparam, intptr_t lparam) {
    return 0;
}

/* UI struct size verification */
uint32_t renderer_sizeof_ui_command(void) { return 152; }
uint32_t renderer_sizeof_ui_event(void) { return 24; }

/* renderer_submit_ui is in submit_ui.cpp (C++ for ImGui calls) */

/* G-buffer capture — not yet in Linux engine build */
void renderer_capture_gbuffer(const char* path) { (void)path; }

/* World position readback — not yet in Linux engine build */
void renderer_read_world_position(int32_t x, int32_t y, float* out) {
    (void)x; (void)y;
    out[0] = 0.0f; out[1] = 0.0f; out[2] = 0.0f;
}

/* Depth readback — not yet in Linux engine build */
float renderer_read_depth_at(int32_t x, int32_t y) {
    (void)x; (void)y;
    return 1.0f;
}
