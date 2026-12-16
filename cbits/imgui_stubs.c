/* No-op stubs for ImGui panel functions not yet in Windows engine DLL.
   These will be replaced when the engine is rebuilt with panel support. */

#include <stdint.h>

/* ImGui input forwarding — mouse_move etc. are no-ops (we use forward_wndproc instead) */
uint8_t renderer_imgui_mouse_move(float x, float y) { return 0; }
uint8_t renderer_imgui_mouse_button(uint32_t btn, uint8_t pressed, float x, float y) { return 0; }
uint8_t renderer_imgui_mouse_wheel(float delta) { return 0; }
uint8_t renderer_imgui_key(uint32_t keycode, uint8_t pressed) { return 0; }
uint8_t renderer_imgui_char(uint32_t codepoint) { return 0; }
/* NOTE: renderer_imgui_wants_keyboard/mouse and renderer_forward_wndproc are in the real DLL */

/* About / agent info */
void renderer_set_agent_info(const char* a, const char* b, const char* c, const char* d) {}
void renderer_set_region_info(const char* name, float ver, int32_t flags) {}
void renderer_set_scene_stats(int32_t prims, int32_t texs, int32_t meshes) {}
void renderer_record_frame(float fps, float draw, float render, uint32_t draws, uint32_t culled, uint32_t total) {}

/* Status bar */
void renderer_statusbar_set_position(float x, float y, float z) {}
void renderer_statusbar_set_region(const char* name) {}
void renderer_statusbar_set_fps(float fps) {}
void renderer_statusbar_set_region_flags(uint32_t flags, uint8_t access) {}

/* Minimap */
void renderer_minimap_set_avatar_pos(float x, float y) {}
void renderer_minimap_set_region_name(const char* name) {}

/* Console log */
void renderer_console_log(const char* msg) {}
void renderer_console_log_info(const char* msg) {}
void renderer_console_log_warning(const char* msg) {}
void renderer_console_log_error(const char* msg) {}

/* Chat */
void renderer_chat_add_message(const char* from, const char* msg, int32_t type) {}
void renderer_chat_set_send_callback(void* cb) {}

/* Friends */
void renderer_friends_add_buddy(const char* uuid, const char* name, uint8_t online, int32_t rg, int32_t rh) {}
void renderer_friends_set_online(const char* uuid, uint8_t online) {}
void renderer_friends_set_name(const char* uuid, const char* name) {}

/* World map */
void renderer_worldmap_set_region(const char* name, float rx, float ry, float ax, float ay, float az) {}
void renderer_worldmap_set_tile_fetch_callback(void* cb) {}
void renderer_worldmap_set_tile_ready(int32_t x, int32_t y, int32_t z, uint64_t w, uint64_t h) {}
void renderer_worldmap_set_tile_from_handle(int32_t x, int32_t y, int32_t z, uint64_t handle) {}
void renderer_worldmap_set_tile_failed(int32_t x, int32_t y, int32_t z) {}

/* Nearby */
void renderer_nearby_update(uint8_t* positions, const char** uuids, int32_t count, int32_t youIdx) {}
void renderer_nearby_set_name(const char* uuid, const char* name) {}

/* Screenshot — now implemented in engine DLL (renderer_api.cpp Phase 2 β residue capture) */
/* renderer_capture_screenshot is exported from sl-engine-dll.dll — no stub needed */

/* Persistent input buffers — now implemented in engine DLL (renderer_c_api.cpp) */
/* renderer_get_last_input_text, renderer_get_input_buf, renderer_set_input_buf
   are exported from sl-engine-dll.dll — no stubs needed */

/* Threading — renderer_set_parallel_mode is now a real DLL export
   (engine/renderer_c_api.cpp); the former no-op stub here was removed so the
   FFI resolves to exactly ONE definition (the DLL export). No stub needed. */

/* Texture pipeline stats */
uint32_t renderer_get_pending_texture_upload_count(void) { return 0; }
uint32_t renderer_get_texture_uuid_count(void) { return 0; }
