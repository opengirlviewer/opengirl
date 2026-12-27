/*
 * Link-only shims for the phase-0/1 in-process gate.
 *
 * The gate exercises typed registry adapters, production UICmd renderers,
 * event routing, and persistence without loading the viewer or engine DLL.
 * The few read-only/no-op calls reached while constructing panel streams have
 * exact signatures below; all remaining symbols are link-only and never called.
 * Keeping them local to the test target makes the zero-viewer/no-engine boundary
 * executable rather than environmental.
 *
 * DO NOT hand-regenerate this list.  `ffiStubCoverageSuite` in test/Gate/Main.hs
 * now checks it on every run of the gate: every foreign import under src/ whose
 * symbol family this file owns (engine_ feed_ mesh_ opj_ refit_ renderer_
 * scene_) must be defined here, and every symbol defined here must belong to
 * one of those families.  Add the stub the failure names; do not widen the
 * families without reading the comment on ffiStubFamilies.
 *
 * The named-module sentence that used to live here ("regenerate from Renderer.FFI,
 * Viewer.UIFFI and LLImage.OpenJPEG") was already stale -- Viewer.SceneFFI's 75
 * imports are stubbed below and were never in that list -- and stale is how the
 * three drift catch-ups further down happened.
 */
#include <stdint.h>
#include <string.h>

#define M31_LINK_STUB(name) uintptr_t name(void) { return 0; }

M31_LINK_STUB(engine_arm_mesh_ready)
M31_LINK_STUB(engine_attachment_follow_probe)
M31_LINK_STUB(engine_attachment_follow_tick)
M31_LINK_STUB(engine_avatar_skin_state_count)
M31_LINK_STUB(engine_avatar_skin_state_set)
M31_LINK_STUB(engine_avbudget_set_cheap)
M31_LINK_STUB(engine_avdemand_active)
M31_LINK_STUB(engine_avwait_budget_held_ids)
M31_LINK_STUB(engine_avwait_first_v2_zero)
M31_LINK_STUB(engine_avwait_map_hold_set)
M31_LINK_STUB(engine_budget_mesh_pump)
M31_LINK_STUB(engine_budget_note_mesh)
M31_LINK_STUB(engine_capture_miss_note)
M31_LINK_STUB(engine_build_draws_shadow)
M31_LINK_STUB(engine_build_draws_submit)
M31_LINK_STUB(engine_build_nonrigged_draws_add_to_graph)
M31_LINK_STUB(engine_build_skinned_draws)
M31_LINK_STUB(engine_build_skinned_draws_add_to_graph)
M31_LINK_STUB(engine_build_skinned_draws_own)
M31_LINK_STUB(engine_clear_failed_textures)
M31_LINK_STUB(engine_clear_mesh_entries)
M31_LINK_STUB(engine_clear_mesh_ready)
M31_LINK_STUB(engine_clear_sculpt_registry)
M31_LINK_STUB(engine_clear_volume_registry)
M31_LINK_STUB(engine_cloud_held_filter)
M31_LINK_STUB(engine_committed_handles_validate)
M31_LINK_STUB(engine_drawbuild_a1_count)
M31_LINK_STUB(engine_drawbuild_a1_get)
M31_LINK_STUB(engine_drawbuild_a1_sizeof_rec)
M31_LINK_STUB(engine_drawcache_l1_frame)
M31_LINK_STUB(engine_frustum_delta_status)
M31_LINK_STUB(engine_frustum_drain_entered)
M31_LINK_STUB(engine_frustum_drain_left)
M31_LINK_STUB(engine_frustum_read_members)
M31_LINK_STUB(engine_frustum_sched_last_full)
M31_LINK_STUB(engine_frustum_sched_query_gen)
M31_LINK_STUB(engine_frustum_sched_shadow_consider_count)
M31_LINK_STUB(engine_frustum_sched_shadow_due_count)
M31_LINK_STUB(engine_mark_texture_failed)
M31_LINK_STUB(engine_nr_arm_delta)
M31_LINK_STUB(engine_nr_clear_delta)
M31_LINK_STUB(engine_nr_clear_visible)
M31_LINK_STUB(engine_nr_set_delta)
M31_LINK_STUB(engine_nr_set_departed)
M31_LINK_STUB(engine_nr_set_visible)
M31_LINK_STUB(engine_nrdrift_check)
M31_LINK_STUB(engine_nrretain_clear)
M31_LINK_STUB(engine_query_frustum_membership)
M31_LINK_STUB(engine_query_frustum_membership_delta)
M31_LINK_STUB(engine_refeed_meshes_own)
M31_LINK_STUB(engine_register_mesh_from_handle)
M31_LINK_STUB(engine_register_prim_fallback)
M31_LINK_STUB(engine_register_sculpt)
M31_LINK_STUB(engine_register_skin_input)
M31_LINK_STUB(engine_register_volume)
M31_LINK_STUB(engine_rigged_clear_decisions)
M31_LINK_STUB(engine_rigged_decisions_count)
M31_LINK_STUB(engine_rigged_invbind_count)
M31_LINK_STUB(engine_rigged_mesh_set_invbind)
M31_LINK_STUB(engine_rigged_set_decisions)
M31_LINK_STUB(engine_set_face_centroids)
/* Renderer.FFI engineRegisterSkinInput's g_faceSigns feed (NEON back-face fix 3b2845963): its import had no stub, so the gate exe did not link. */
M31_LINK_STUB(engine_set_face_signs)
M31_LINK_STUB(engine_set_hide_untextured)
M31_LINK_STUB(engine_set_mesh_ready)
M31_LINK_STUB(engine_set_mesh_ready_batch)
M31_LINK_STUB(engine_skin_input_begin)
M31_LINK_STUB(engine_skinbuild_a2_count)
M31_LINK_STUB(engine_skinbuild_a2_get)
M31_LINK_STUB(engine_skinbuild_a2_sizeof_rec)
M31_LINK_STUB(engine_skinned_built_meshids)
M31_LINK_STUB(engine_skinned_built_meshids_sig)
M31_LINK_STUB(engine_skinown_begin)
M31_LINK_STUB(engine_skinown_diff)
M31_LINK_STUB(engine_skinown_shadow_set)
M31_LINK_STUB(engine_skinown_skipstats)
M31_LINK_STUB(engine_unregister_mesh)
M31_LINK_STUB(engine_visual_r9_snapshot_avatar_diag)
M31_LINK_STUB(opj_create_decompress)
M31_LINK_STUB(opj_decode)
M31_LINK_STUB(opj_decoder_set_strict_mode)
M31_LINK_STUB(opj_destroy_codec)
M31_LINK_STUB(opj_end_decompress)
M31_LINK_STUB(opj_image_destroy)
M31_LINK_STUB(opj_read_header)
M31_LINK_STUB(opj_set_default_decoder_parameters)
M31_LINK_STUB(opj_setup_decoder)
M31_LINK_STUB(opj_stream_create)
M31_LINK_STUB(opj_stream_destroy)
M31_LINK_STUB(opj_stream_set_read_function)
M31_LINK_STUB(opj_stream_set_seek_function)
M31_LINK_STUB(opj_stream_set_skip_function)
M31_LINK_STUB(opj_stream_set_user_data)
M31_LINK_STUB(opj_stream_set_user_data_length)
M31_LINK_STUB(renderer_anim_echo)
M31_LINK_STUB(renderer_anim_eval_shadow)
M31_LINK_STUB(renderer_anim_query)
M31_LINK_STUB(renderer_anim_register)
M31_LINK_STUB(renderer_anim_registry_stats)
M31_LINK_STUB(renderer_anim_unit_run)
M31_LINK_STUB(renderer_anim_unit_run_batch)
M31_LINK_STUB(renderer_anim_unit_solve_oracle)
M31_LINK_STUB(renderer_avatar_slot_echo)
M31_LINK_STUB(renderer_avatar_slot_feed)
M31_LINK_STUB(renderer_avatar_slot_free)
M31_LINK_STUB(renderer_avatar_slot_query)
M31_LINK_STUB(renderer_avatar_slot_stats)
M31_LINK_STUB(renderer_begin_frame)
M31_LINK_STUB(renderer_blink_frame)
M31_LINK_STUB(renderer_capture_gbuffer)
M31_LINK_STUB(renderer_capture_screenshot)
M31_LINK_STUB(renderer_chat_add_message)
M31_LINK_STUB(renderer_chat_set_send_callback)
M31_LINK_STUB(renderer_clear_draws)
M31_LINK_STUB(renderer_console_log)
M31_LINK_STUB(renderer_console_log_error)
M31_LINK_STUB(renderer_console_log_info)
M31_LINK_STUB(renderer_console_log_warning)
M31_LINK_STUB(renderer_consume_drawgate_visible_uploads)
M31_LINK_STUB(renderer_create_buffer)
M31_LINK_STUB(renderer_create_material)
M31_LINK_STUB(renderer_create_particle_source)
M31_LINK_STUB(renderer_create_portal)
M31_LINK_STUB(renderer_create_texture)
M31_LINK_STUB(renderer_create_texture_ex)
M31_LINK_STUB(renderer_create_texture_ui)
M31_LINK_STUB(renderer_demand_numeric_texture)
M31_LINK_STUB(renderer_destroy_buffer)
M31_LINK_STUB(renderer_destroy_material)
M31_LINK_STUB(renderer_destroy_particle_source)
M31_LINK_STUB(renderer_destroy_portal)
M31_LINK_STUB(renderer_destroy_texture)
M31_LINK_STUB(renderer_drain_held_textures)
M31_LINK_STUB(renderer_end_frame)
M31_LINK_STUB(renderer_forward_wndproc)
M31_LINK_STUB(renderer_friends_add_buddy)
M31_LINK_STUB(renderer_friends_set_name)
M31_LINK_STUB(renderer_friends_set_online)
M31_LINK_STUB(renderer_get_active_particle_count)
M31_LINK_STUB(renderer_get_atlas_full_count)
M31_LINK_STUB(renderer_get_atlas_usage_stats)
M31_LINK_STUB(renderer_get_camera)
M31_LINK_STUB(renderer_get_cmdrecord_spans)
M31_LINK_STUB(renderer_get_descriptor_destroy_failure_count)
M31_LINK_STUB(renderer_get_descriptor_set_count)
M31_LINK_STUB(renderer_get_descriptor_set_created_total)
M31_LINK_STUB(renderer_get_descriptor_set_destroyed_total)
M31_LINK_STUB(renderer_get_descriptor_set_max)
/* G5 (12-13): CALLED now -- the Landmarks and World Map panels skip their viewport placement when the
   engine reports them natively docked. The gate has no docks: none. */
uint32_t renderer_get_docked_ids(uint32_t *out, uint32_t cap) { (void)out; (void)cap; return 0; }
M31_LINK_STUB(renderer_get_draw_transform_map)
M31_LINK_STUB(renderer_get_endframe_split)
M31_LINK_STUB(renderer_get_engine_frame_count)
M31_LINK_STUB(renderer_get_fence_spans)
M31_LINK_STUB(renderer_get_fence_wait_ms)
M31_LINK_STUB(renderer_get_focused_window_id)
void renderer_get_frame_stats(void *out) { memset(out, 0, 200); }
M31_LINK_STUB(renderer_get_gpu_span_integrity)
M31_LINK_STUB(renderer_get_gpu_volumetric_ms)
M31_LINK_STUB(renderer_get_host_atlas_usage)
M31_LINK_STUB(renderer_get_hover_pixel_count)
static char g_gate_input_bufs[16][256] = {{0}};
/* 1100-1199, the conversations' text boxes, have a buffer each, as in engine/ui_input_buffers.h. */
static char g_gate_chat_bufs[100][256] = {{0}};
/* A macro, not a function: the gate takes every function in this file for a stand-in of a DLL function (ffi.stubs.unknown-family). */
#define GATE_INPUT_BUF(id) ((id) >= 1100 && (id) < 1200 ? g_gate_chat_bufs[(id) - 1100] : g_gate_input_bufs[(id) % 16])
void renderer_get_input_buf(uint32_t widget_id, char *out, uint32_t max_len) {
    if (!out || max_len == 0) return;
    strncpy(out, GATE_INPUT_BUF(widget_id), max_len - 1);
    out[max_len - 1] = '\0';
}
/* The chat line the gate "typed": TextChanged 1001 reads it from input slot 1001 (alpha A12 gate). */
void renderer_get_last_input_text(char *out, uint32_t max_len) {
    if (!out || max_len == 0) return;
    strncpy(out, g_gate_input_bufs[1001 % 16], max_len - 1);
    out[max_len - 1] = '\0';
}
M31_LINK_STUB(renderer_get_lens_shift_x)
/* G2 (lane-GUI 12-13): real signatures, so the out-pointer is filled and the floats are real 0s. */
float renderer_get_lens_shift_y(void) { return 0.0f; }
void renderer_set_lens_shift(float sx, float sy) { (void)sx; (void)sy; }
/* [KEEPPLACE] Where the menu bar ends and the free rectangle between the docks, as the gate says. */
static float g_gate_band[5] = {0.0f, 0.0f, 0.0f, 0.0f, 0.0f};
void renderer_gate_set_band(float top, float x0, float y0, float x1, float y1)
{
    g_gate_band[0] = top; g_gate_band[1] = x0; g_gate_band[2] = y0; g_gate_band[3] = x1; g_gate_band[4] = y1;
}
void renderer_get_view_central(float *out4) { if (out4) { for (int i = 0; i < 4; ++i) out4[i] = g_gate_band[i + 1]; } }
int renderer_get_panels_rect(float *out4) { if (out4) { out4[0] = out4[1] = out4[2] = out4[3] = 0.0f; } return 0; }
M31_LINK_STUB(renderer_get_mem_pool_stats)
float renderer_get_onair_width(void) { return 0.0f; }
M31_LINK_STUB(renderer_get_particle_source_count)
M31_LINK_STUB(renderer_get_pending_texture_upload_count)
/* [UPLGATE row 69] the byte gate reads cap 0 here = gate off. */
M31_LINK_STUB(renderer_get_pending_texture_upload_bytes)
M31_LINK_STUB(renderer_get_pending_texture_upload_bytes_cap)
M31_LINK_STUB(renderer_get_portal_state)
M31_LINK_STUB(renderer_get_shadow_quality)
M31_LINK_STUB(renderer_get_submit_latency)
M31_LINK_STUB(renderer_get_texture_resolution)
M31_LINK_STUB(renderer_get_texture_state)
M31_LINK_STUB(renderer_get_texture_uuid_count)
/* Landmarks r4 (lane-GUI 12-17): the theme is ENGINE-owned. The viewer's theme switch
 * (EventHandlers, buttons 19060..19062) calls renderer_apply_theme, and renderMenuBar
 * re-reads renderer_get_theme every frame. One shared value here, so a gate that clicks
 * a theme sees it stick through renderAllPanels. Starts at 0 = the old link stubs. */
static int g_gate_theme = 0;
void renderer_apply_theme(int theme) { g_gate_theme = theme; }
int renderer_get_theme(void) { return g_gate_theme; }
/* [UPLREJECT-SRC] row 69 v4: returns 0 fields here = no engine diag, bake allowance 0. */
M31_LINK_STUB(renderer_get_upload_reject_diag)
M31_LINK_STUB(renderer_get_visible_mesh_hashes)
float renderer_get_workarea_top(void) { return g_gate_band[0]; }
M31_LINK_STUB(renderer_gpu_cull_set_enabled)
M31_LINK_STUB(renderer_gpu_cull_visible_count)
M31_LINK_STUB(renderer_gpu_vendor_id)
M31_LINK_STUB(renderer_imgui_char)
M31_LINK_STUB(renderer_imgui_key)
M31_LINK_STUB(renderer_imgui_mouse_button)
M31_LINK_STUB(renderer_imgui_mouse_move)
M31_LINK_STUB(renderer_imgui_mouse_wheel)
M31_LINK_STUB(renderer_imgui_wants_keyboard)
M31_LINK_STUB(renderer_imgui_wants_mouse)
M31_LINK_STUB(renderer_imgui_wants_text_input)
M31_LINK_STUB(renderer_init)
M31_LINK_STUB(renderer_invalidate_hud_cache)
M31_LINK_STUB(renderer_is_descriptor_pool_full)
M31_LINK_STUB(renderer_is_descriptor_pool_near_full)
/* One flag, as in the engine (overlay_system.h _enabled): Shift+F1 flips it, the Engine checkbox reads and sets it. */
static uint8_t g_gate_engine_window = 1;
uint8_t renderer_is_imgui_enabled(void) { return g_gate_engine_window; }
void renderer_toggle_imgui(void) { g_gate_engine_window = !g_gate_engine_window; }
/* GUI-6 (2026-09-20, dC): reached by renderAllPanels while the Panels chrome is open
 * (renderPanelControl's Engine checkbox), so these two carry exact signatures. */
uint8_t renderer_get_engine_panel_visible(void) { return g_gate_engine_window; }
void renderer_set_engine_panel_visible(uint8_t visible) { g_gate_engine_window = visible != 0; }
void renderer_allow_start_error_box(uint8_t allow) { (void)allow; }
M31_LINK_STUB(renderer_j2c_drain_completions)
M31_LINK_STUB(renderer_j2c_stats)
M31_LINK_STUB(renderer_j2c_submit)
M31_LINK_STUB(renderer_log_imagepool_state)
M31_LINK_STUB(renderer_lookup_texture)
M31_LINK_STUB(renderer_minimap_set_avatar_pos)
M31_LINK_STUB(renderer_minimap_set_region_name)
M31_LINK_STUB(renderer_nearby_set_name)
M31_LINK_STUB(renderer_nearby_update)
M31_LINK_STUB(renderer_notify_resize)
M31_LINK_STUB(renderer_palette_clear)
M31_LINK_STUB(renderer_palette_count)
M31_LINK_STUB(renderer_palette_gather_clear)
M31_LINK_STUB(renderer_palette_register)
M31_LINK_STUB(renderer_palette_update)
M31_LINK_STUB(renderer_palette_update_gather)
M31_LINK_STUB(renderer_palette_update_range)
M31_LINK_STUB(renderer_palsolve_amdahl_take)
M31_LINK_STUB(renderer_prepare_frame)
M31_LINK_STUB(renderer_prewarm_host_atlas)
M31_LINK_STUB(renderer_process_texture_queue)
M31_LINK_STUB(renderer_queue_material_destroy_batch)
M31_LINK_STUB(renderer_queue_texture_upload)
M31_LINK_STUB(renderer_queue_texture_upload_j2c)
M31_LINK_STUB(renderer_read_depth_at)
M31_LINK_STUB(renderer_read_world_position)
M31_LINK_STUB(renderer_readback_gbuffer_position_hash)
M31_LINK_STUB(renderer_record_frame)
M31_LINK_STUB(renderer_record_scene)
M31_LINK_STUB(renderer_register_crash_crumbs)
M31_LINK_STUB(renderer_reset_all_resources)
M31_LINK_STUB(renderer_reset_hover_pixel_count)
M31_LINK_STUB(renderer_rt_supported)
M31_LINK_STUB(renderer_sample_mesh_hash_at)
M31_LINK_STUB(renderer_scene_add)
M31_LINK_STUB(renderer_scene_add_multi)
M31_LINK_STUB(renderer_scene_add_skinned)
M31_LINK_STUB(renderer_scene_add_skinned_with_palette)
M31_LINK_STUB(renderer_scene_clear)
M31_LINK_STUB(renderer_scene_committed_skinned_count)
M31_LINK_STUB(renderer_scene_get_object_count)
M31_LINK_STUB(renderer_scene_get_skinned_count)
M31_LINK_STUB(renderer_scene_is_enabled)
M31_LINK_STUB(renderer_scene_remove)
M31_LINK_STUB(renderer_scene_remove_skinned)
M31_LINK_STUB(renderer_scene_remove_skinned_mesh_range)
M31_LINK_STUB(renderer_scene_set_enabled)
M31_LINK_STUB(renderer_scene_skinned_dirty)
M31_LINK_STUB(renderer_scene_snapshot_committed_skinned_avatar_ids)
M31_LINK_STUB(renderer_scene_update_joints)
M31_LINK_STUB(renderer_scene_update_material)
M31_LINK_STUB(renderer_scene_update_skinned_mesh_transform)
M31_LINK_STUB(renderer_scene_update_skinned_transform)
M31_LINK_STUB(renderer_scene_update_skinned_transforms_batch)
M31_LINK_STUB(renderer_scene_update_transform)
M31_LINK_STUB(renderer_scene_update_transforms_batch)
M31_LINK_STUB(renderer_set_agent_info)
M31_LINK_STUB(renderer_set_camera)
M31_LINK_STUB(renderer_set_camera_matrices)
M31_LINK_STUB(renderer_set_cloud_particle_texture)
void renderer_set_dock_bottom_inset(float ignored) { (void)ignored; }
void renderer_set_dock_top_inset(float ignored) { (void)ignored; }
M31_LINK_STUB(renderer_set_environment)
M31_LINK_STUB(renderer_set_gpu_skin_split)
M31_LINK_STUB(renderer_set_hover_hash)
/* Added 2026-09-14: these two engine imports reached Renderer.FFI without their
 * gate stubs, so the m31-gate-phase01 EXE failed to LINK on
 * perf-integration-2026-09-14 @55fa8aa7 (`ld.lld: undefined symbol`). Both are
 * reachable from processUIEvents / applyGraphicsKnobs, which the gate does run,
 * so they get EXACT signatures rather than the link-only M31_LINK_STUB(void)
 * form. Pre-existing; the suite also failed to COMPILE on that base for two
 * unrelated reasons, both fixed in the same commit. */
void renderer_set_hover_hash_set(const uint32_t *hashes, uint32_t count) {
    (void)hashes; (void)count;
}
M31_LINK_STUB(renderer_set_hud_camera)
M31_LINK_STUB(renderer_set_indoor_boxes)
void renderer_set_input_buf(uint32_t widget_id, const char *text) {
    const char *source = text ? text : "";
    char *buf = GATE_INPUT_BUF(widget_id);
    strncpy(buf, source, 255);
    buf[255] = '\0';
}
M31_LINK_STUB(renderer_set_lights)
M31_LINK_STUB(renderer_set_parallel_mode)
M31_LINK_STUB(renderer_set_region_info)
M31_LINK_STUB(renderer_set_render_resolution)
M31_LINK_STUB(renderer_set_rt_reflection_quality)
M31_LINK_STUB(renderer_set_rt_reflections_enabled)
M31_LINK_STUB(renderer_set_rt_shadow_quality)
M31_LINK_STUB(renderer_set_rt_shadows_enabled)
M31_LINK_STUB(renderer_set_scene_stats)
/* Added 2026-09-14 alongside renderer_set_hover_hash_set above — same defect,
 * same reason for the exact signature (Panels.processUIEvents and
 * GraphicsPrefs.applyGraphicsKnobs both reference it). */
void renderer_set_shadow_caster_distance(float near_m, float far_m) {
    (void)near_m; (void)far_m;
}
/* lane M M8 (2026-10-02): GraphicsPrefs.applyGraphicsKnobs pushes the mesh-detail tier. */
int renderer_set_mesh_detail(int mode) { return mode < -1 ? 0 : mode; }
M31_LINK_STUB(renderer_set_shadow_quality)
M31_LINK_STUB(renderer_set_sky_params)
M31_LINK_STUB(renderer_set_ssao_enabled)
M31_LINK_STUB(renderer_set_ssao_quality)
M31_LINK_STUB(renderer_set_terrain_draw_distance)
M31_LINK_STUB(renderer_set_upscale_enabled)
M31_LINK_STUB(renderer_set_upscale_sharpness)
M31_LINK_STUB(renderer_set_water_params)
M31_LINK_STUB(renderer_shutdown)
M31_LINK_STUB(renderer_sizeof_camera_params)
M31_LINK_STUB(renderer_sizeof_draw_command)
M31_LINK_STUB(renderer_sizeof_frame_stats)
M31_LINK_STUB(renderer_sizeof_light_data)
M31_LINK_STUB(renderer_sizeof_material_params)
M31_LINK_STUB(renderer_sizeof_pbr_vertex)
M31_LINK_STUB(renderer_sizeof_renderer_config)
M31_LINK_STUB(renderer_sizeof_skinned_draw_command)
M31_LINK_STUB(renderer_sizeof_sky_params)
M31_LINK_STUB(renderer_sizeof_ui_command)
M31_LINK_STUB(renderer_sizeof_ui_event)
M31_LINK_STUB(renderer_sizeof_water_params)
M31_LINK_STUB(renderer_skeleton_echo)
M31_LINK_STUB(renderer_skeleton_register)
M31_LINK_STUB(renderer_skip_hud_rebuild)
M31_LINK_STUB(renderer_skip_imgui_rebuild)
M31_LINK_STUB(renderer_skip_scene_rebuild)
M31_LINK_STUB(renderer_snapshot_failed_textures)
M31_LINK_STUB(renderer_snapshot_inflight_textures)
M31_LINK_STUB(renderer_snapshot_max_repeats)
M31_LINK_STUB(renderer_snapshot_permanently_dropped)
M31_LINK_STUB(renderer_snapshot_resolution)
M31_LINK_STUB(renderer_snapshot_resolved_textures)
M31_LINK_STUB(renderer_stamp_visible_textures)
M31_LINK_STUB(renderer_statusbar_set_fps)
M31_LINK_STUB(renderer_statusbar_set_position)
M31_LINK_STUB(renderer_statusbar_set_region)
M31_LINK_STUB(renderer_statusbar_set_region_flags)
M31_LINK_STUB(renderer_submit_and_present)
M31_LINK_STUB(renderer_submit_draws)
M31_LINK_STUB(renderer_submit_draws_with_hashes)
M31_LINK_STUB(renderer_submit_hud_draws)
M31_LINK_STUB(renderer_submit_skinned_draws)
M31_LINK_STUB(renderer_submit_skinned_draws_with_hashes)
M31_LINK_STUB(renderer_submit_terrain_draws)
M31_LINK_STUB(renderer_submit_ui)
M31_LINK_STUB(renderer_submit_water_draws)
M31_LINK_STUB(renderer_sync_cloud_particle_sources)
M31_LINK_STUB(renderer_terrain_auto_submit)
M31_LINK_STUB(renderer_terrain_load_heightmap)
M31_LINK_STUB(renderer_terrain_set_origin)
M31_LINK_STUB(renderer_terrain_set_params)
M31_LINK_STUB(renderer_terrain_set_ground_mix)
M31_LINK_STUB(renderer_terrain_set_textures)
M31_LINK_STUB(renderer_texture_clear_all)
M31_LINK_STUB(renderer_texture_clear_claims)
M31_LINK_STUB(renderer_texture_clear_failed)
M31_LINK_STUB(renderer_texture_device_frac)
M31_LINK_STUB(renderer_texture_live_bytes)
/* [BAKE-OVERCAP] row 69 v4: no engine here; the mark is dropped. */
M31_LINK_STUB(renderer_texture_mark_bake)
M31_LINK_STUB(renderer_texture_mark_failed)
M31_LINK_STUB(renderer_texture_max_repeat)
M31_LINK_STUB(renderer_texture_release_claim)
M31_LINK_STUB(renderer_texture_residency)
M31_LINK_STUB(renderer_texture_to_imgui_id)
M31_LINK_STUB(renderer_texture_try_claim)
M31_LINK_STUB(renderer_thread_ledger_sample)
M31_LINK_STUB(renderer_thread_register)
M31_LINK_STUB(renderer_ui_picture_clear)
/* returns 0 here = "refused": there is no ImGui in the gate. */
M31_LINK_STUB(renderer_ui_picture_set)
M31_LINK_STUB(renderer_update_crash_heap_bounds)
M31_LINK_STUB(renderer_update_particle_source)
M31_LINK_STUB(renderer_update_portal)
M31_LINK_STUB(renderer_update_transform)
M31_LINK_STUB(renderer_update_transforms_batch)
M31_LINK_STUB(renderer_worldmap_set_region)
M31_LINK_STUB(renderer_worldmap_set_tile_failed)
M31_LINK_STUB(renderer_worldmap_set_tile_fetch_callback)
M31_LINK_STUB(renderer_worldmap_set_tile_from_handle)
M31_LINK_STUB(renderer_worldmap_set_tile_ready)
M31_LINK_STUB(scene_clear_facedata_fallback)
M31_LINK_STUB(scene_remove_gltf_material)
M31_LINK_STUB(scene_set_facedata_fallback)
M31_LINK_STUB(scene_set_gltf_material)
void scene_get_pbr_population(
    uint64_t *seen, uint64_t *active, uint64_t *fallback) {
    if (seen) *seen = 0;
    if (active) *active = 0;
    if (fallback) *fallback = 0;
}
M31_LINK_STUB(engine_nr_drain_ready_uuids)
M31_LINK_STUB(engine_nr_journalfix_cost)
M31_LINK_STUB(engine_nr_journalfix_stats)
M31_LINK_STUB(engine_nr_ready_fan_owners)
M31_LINK_STUB(engine_occl_filtered_erase)
M31_LINK_STUB(engine_occl_recomp_drain)
M31_LINK_STUB(engine_sk_prepare_material_events)
M31_LINK_STUB(renderer_host_topology)
M31_LINK_STUB(renderer_pool_sizing)
M31_LINK_STUB(renderer_pool_sizing_audit)
M31_LINK_STUB(renderer_thread_ledger_rows)
M31_LINK_STUB(renderer_vram_scale)
/* [S2G-PET] witness watch set (2026-11-04, lane-PET-C): Viewer.S2gPetWatch's foreign import. */
M31_LINK_STUB(renderer_s2g_pet_watch)
M31_LINK_STUB(scene_avatar_parents)
M31_LINK_STUB(scene_clear)
M31_LINK_STUB(scene_cull_and_diff)
M31_LINK_STUB(scene_cull_commit_lastvisible)
M31_LINK_STUB(scene_cull_get_delta)
M31_LINK_STUB(scene_cull_get_lastvisible)
M31_LINK_STUB(scene_cull_get_lastvisible_count)
M31_LINK_STUB(scene_cull_get_vis)
M31_LINK_STUB(scene_cull_order_abi)
M31_LINK_STUB(scene_cull_order_rows)
M31_LINK_STUB(scene_cull_order_state)
M31_LINK_STUB(scene_cull_reset_lastvisible)
M31_LINK_STUB(scene_cull_state_abi)
M31_LINK_STUB(scene_cull_state_create)
M31_LINK_STUB(scene_cull_state_destroy)
M31_LINK_STUB(scene_cull_state_resident)
M31_LINK_STUB(scene_cull_state_rows)
M31_LINK_STUB(scene_drawrec_oracle_count)
M31_LINK_STUB(scene_drawrec_oracle_get)
M31_LINK_STUB(scene_drawrec_oracle_record)
M31_LINK_STUB(scene_drawrec_oracle_reset)
M31_LINK_STUB(scene_drawrec_oracle_sizeof_rec)
M31_LINK_STUB(scene_find_by_uuid)
M31_LINK_STUB(scene_get_avatar_closure)
M31_LINK_STUB(scene_get_avatars)
M31_LINK_STUB(scene_get_changes_since)
M31_LINK_STUB(scene_get_children)
M31_LINK_STUB(scene_get_count)
M31_LINK_STUB(scene_get_generation)
M31_LINK_STUB(scene_get_nearby_objects)
M31_LINK_STUB(scene_get_nearby_slim)
M31_LINK_STUB(scene_get_object)
M31_LINK_STUB(scene_get_objects_batch)
M31_LINK_STUB(scene_get_store_orphans)
M31_LINK_STUB(scene_get_struct_generation)
M31_LINK_STUB(scene_get_transform_generation)
M31_LINK_STUB(scene_insert)
M31_LINK_STUB(scene_joint_snapshot_abi)
M31_LINK_STUB(scene_joint_snapshot_acquire)
M31_LINK_STUB(scene_joint_snapshot_intent)
M31_LINK_STUB(scene_joint_snapshot_publish)
M31_LINK_STUB(scene_joint_snapshot_release)
M31_LINK_STUB(scene_joint_snapshot_should_publish)
M31_LINK_STUB(scene_object_material_fps)
M31_LINK_STUB(scene_object_texsigs)
M31_LINK_STUB(scene_part_shelter_arm)
M31_LINK_STUB(scene_part_shelter_refresh)
M31_LINK_STUB(scene_part_shelter_tick)
M31_LINK_STUB(scene_referenced_asset_uuids)
M31_LINK_STUB(scene_remove)
M31_LINK_STUB(scene_remove_batch)
M31_LINK_STUB(scene_resolve_bind_abi)
M31_LINK_STUB(scene_resolve_bind_draw_state)
M31_LINK_STUB(scene_resolve_bind_stats)
M31_LINK_STUB(scene_resolve_draw_bound_state)
M31_LINK_STUB(scene_resolve_ex_abi)
M31_LINK_STUB(scene_resolve_gen_ex)
M31_LINK_STUB(scene_resolve_get_cull)
M31_LINK_STUB(scene_resolve_get_ordered_visible)
M31_LINK_STUB(scene_resolve_get_ordered_visible_ex)
M31_LINK_STUB(scene_resolve_lookup_xform_ex)
M31_LINK_STUB(scene_resolve_num_attach_joints)
M31_LINK_STUB(scene_resolve_set_attachment_joints)
M31_LINK_STUB(scene_resolve_sizeof_outxform)
M31_LINK_STUB(scene_resolve_sizeof_resolvedcull)
M31_LINK_STUB(scene_resolve_sizeof_resolveinput)
M31_LINK_STUB(scene_resolve_transforms)
M31_LINK_STUB(scene_resolve_transforms_ex)
M31_LINK_STUB(scene_select_object_lod)
M31_LINK_STUB(scene_select_object_lod_sizeof_out)
M31_LINK_STUB(scene_sizeof_avatar_root)
M31_LINK_STUB(scene_sizeof_object)
M31_LINK_STUB(scene_sizeof_texture_entry)
M31_LINK_STUB(scene_sizeof_volume_params)
M31_LINK_STUB(scene_update_face_data)
M31_LINK_STUB(scene_update_gltf_override)
M31_LINK_STUB(scene_update_sound)
M31_LINK_STUB(scene_update_sound_gain)
M31_LINK_STUB(scene_update_terse)
M31_LINK_STUB(scene_update_texture_ids)
M31_LINK_STUB(scene_worker_lanes)
M31_LINK_STUB(scene_worker_lanes_census)
M31_LINK_STUB(scene_worker_lanes_perf)

/*
 * Drift catch-up, 2026-09-13.  Foreign imports added to Renderer.FFI / the
 * scene FFI since this list was last regenerated.  Without them the whole gate
 * binary failed to LINK -- which is silent, because a suite that cannot be
 * built also cannot report a failure.  Link-only, never called: the gate still
 * loads no engine DLL.
 */
M31_LINK_STUB(refit_scan_run)
float renderer_get_input_height(uint32_t widget_id) { (void)widget_id; return 0.0f; }
M31_LINK_STUB(renderer_is_windowed)
M31_LINK_STUB(renderer_particle_wire_create_v1)
M31_LINK_STUB(renderer_particle_wire_destroy_v1)
M31_LINK_STUB(renderer_particle_wire_status_v1)
M31_LINK_STUB(renderer_set_ui_scale)
M31_LINK_STUB(renderer_set_windowed)
M31_LINK_STUB(scene_cached_attachment_epoch)
M31_LINK_STUB(scene_expire_cached_attachment)
M31_LINK_STUB(scene_get_nearby_perf)
M31_LINK_STUB(scene_journal_drain)
M31_LINK_STUB(scene_part_shelter_is_synthetic)
M31_LINK_STUB(scene_restore_cached_attachment)
M31_LINK_STUB(scene_sizeof_snap_meta)
M31_LINK_STUB(scene_snapshot_advance)
M31_LINK_STUB(scene_snapshot_counters)
M31_LINK_STUB(scene_visible_material_uuids)
M31_LINK_STUB(scene_xform_drain)
M31_LINK_STUB(engine_dp_freeze)
M31_LINK_STUB(engine_dp_members)
M31_LINK_STUB(engine_dp_negctl_set)
M31_LINK_STUB(engine_dp_publish_accum)
M31_LINK_STUB(engine_dp_publish_full)
M31_LINK_STUB(engine_dp_size)
M31_LINK_STUB(engine_dp_slice_add)
M31_LINK_STUB(engine_dp_stats)
M31_LINK_STUB(engine_fp_stats)
M31_LINK_STUB(engine_frtex_build)
M31_LINK_STUB(engine_frtex_builds)
M31_LINK_STUB(engine_frtex_members)
M31_LINK_STUB(engine_frtex_negctl_set)
M31_LINK_STUB(engine_frust_drain_sets)
M31_LINK_STUB(engine_frust_sets_fixture)
M31_LINK_STUB(engine_prim_fill_tangents)
M31_LINK_STUB(engine_protect_negctl_set)
M31_LINK_STUB(engine_protect_stats)
M31_LINK_STUB(engine_protect_union_members)
M31_LINK_STUB(engine_protect_union_size)
M31_LINK_STUB(engine_skinned_body_splice)
/* L1F (62be81d5b) added this Renderer.FFI import with no stub, so m31-gate-phase01 did not link (BoxName, a656bc55f:
 * "undefined symbol: engine_l1_note_arm_cause"). Returns nothing, the gate never runs a build: link-only. */
M31_LINK_STUB(engine_l1_note_arm_cause)
M31_LINK_STUB(feed_build_plan_cancel)
M31_LINK_STUB(engine_fp_build)
M31_LINK_STUB(engine_fp_gen)
M31_LINK_STUB(engine_fp_members)
M31_LINK_STUB(engine_fp_minmax)
M31_LINK_STUB(engine_fp_negctl_set)
M31_LINK_STUB(engine_fp_size)
M31_LINK_STUB(engine_fp_touch)
M31_LINK_STUB(feed_build_plan_begin)
M31_LINK_STUB(feed_build_plan_end)
M31_LINK_STUB(mesh_frustum_resident_mask)
M31_LINK_STUB(refit_scan_engine_tables)
M31_LINK_STUB(refit_scan_sizeof_inputs)
M31_LINK_STUB(refit_scan_sizeof_kvf)
M31_LINK_STUB(refit_scan_sizeof_kvi)
M31_LINK_STUB(refit_scan_sizeof_out)
M31_LINK_STUB(refit_scan_sizeof_row)
M31_LINK_STUB(refit_scan_sizeof_table)
M31_LINK_STUB(renderer_get_ui_scale)
M31_LINK_STUB(renderer_scene_snapshot_committed_skinned_body_avatar_ids)
M31_LINK_STUB(scene_set_gltf_material_v2)
M31_LINK_STUB(feed_build_plan_abi)
M31_LINK_STUB(refit_scan_sizeof_params)
/* build-hygiene: symbols added to the engine by the 2026-09-13 camera/collision
   and Hi-Z work; the gate links the library but not the engine DLL. */
M31_LINK_STUB(scene_camera_probe)
M31_LINK_STUB(scene_camera_probe_set_draw_distance)
M31_LINK_STUB(renderer_hiz_depth_at_ndc)

/*
 * Coverage closure, 2026-09-15.  Everything above was added reactively, after a
 * link had already broken -- three separate catch-up blocks say so.  These 86
 * are the remainder: library foreign imports in owned families whose modules the
 * gate link does not currently pull in, so no linker error ever named them.
 * They are here so that the day one of these modules DOES enter the link, it
 * links.  Same contract as the rest of the file: link-only, never called, no
 * engine DLL is loaded.  Verified against cbits/{audio_bridge,audio_stream,
 * miniaudio}.c -- zero duplicate definitions.
 *
 * Deliberately NOT stubbed, and this is the reason the family list is narrow:
 * Win32 (Viewer.Win32, Viewer.Splash) resolves from user32/gdi32/kernel32/
 * comdlg32, ma_* from cbits/miniaudio.c, and xcb_* is Linux-only.  Stubbing any
 * of those would shadow a real implementation instead of standing in for an
 * absent one.
 */

/* Renderer.MeshBuffersFFI */
M31_LINK_STUB(mesh_asset_is_rigged)
M31_LINK_STUB(mesh_buffers_create)
M31_LINK_STUB(mesh_buffers_create_from_asset)
M31_LINK_STUB(mesh_buffers_create_from_blob)
M31_LINK_STUB(mesh_buffers_demote_to_warm)
M31_LINK_STUB(mesh_buffers_get_index_count)
M31_LINK_STUB(mesh_buffers_get_skin_info)
M31_LINK_STUB(mesh_buffers_get_submesh_ranges)
M31_LINK_STUB(mesh_buffers_get_tier)
M31_LINK_STUB(mesh_buffers_is_rigged)
M31_LINK_STUB(mesh_buffers_promote_epoch)
M31_LINK_STUB(mesh_buffers_promote_to_hot)
M31_LINK_STUB(mesh_buffers_release)
M31_LINK_STUB(mesh_buffers_retain)
M31_LINK_STUB(mesh_buffers_select_lod)
M31_LINK_STUB(mesh_buffers_swap_active_lod)
M31_LINK_STUB(mesh_buffers_swap_active_lod_from_asset)
M31_LINK_STUB(mesh_cache_drain_buffer_swapped)
M31_LINK_STUB(mesh_cache_drain_nonrigged_redispatch)
M31_LINK_STUB(mesh_cache_drain_pending_tier_transitions)
M31_LINK_STUB(mesh_cache_drain_skinned_redispatch)
M31_LINK_STUB(mesh_cache_get_pending_demote_count)
M31_LINK_STUB(mesh_cache_get_pending_promote_count)
M31_LINK_STUB(mesh_cache_get_tier_transition_completed_gen)
M31_LINK_STUB(mesh_cache_get_warm_tier_path)
M31_LINK_STUB(mesh_cache_reset_buffer_swapped)
M31_LINK_STUB(mesh_clear_claims)
M31_LINK_STUB(mesh_clear_dropped)
M31_LINK_STUB(mesh_count_by_tier)
M31_LINK_STUB(mesh_create_async_stats)
M31_LINK_STUB(mesh_create_blob_free)
M31_LINK_STUB(mesh_create_decode_to_blob)
M31_LINK_STUB(mesh_decode_last_fail_reason)
M31_LINK_STUB(mesh_decode_set_skeleton)
M31_LINK_STUB(mesh_inventory_gen)
M31_LINK_STUB(mesh_lookup_by_uuid)
M31_LINK_STUB(mesh_mark_dropped)
M31_LINK_STUB(mesh_pump_filter)
M31_LINK_STUB(mesh_query_oldest_hot)
M31_LINK_STUB(mesh_query_oldest_hot_v2)
M31_LINK_STUB(mesh_query_oldest_warm)
M31_LINK_STUB(mesh_register_uuid)
M31_LINK_STUB(mesh_release_all)
M31_LINK_STUB(mesh_release_claim)
M31_LINK_STUB(mesh_snapshot_dropped)
M31_LINK_STUB(mesh_snapshot_inflight)
M31_LINK_STUB(mesh_snapshot_resolved)
M31_LINK_STUB(mesh_staging_bytes)
M31_LINK_STUB(mesh_staging_clear)
M31_LINK_STUB(mesh_staging_depth)
M31_LINK_STUB(mesh_staging_drain)
M31_LINK_STUB(mesh_staging_free)
M31_LINK_STUB(mesh_staging_ownership_snapshot)
M31_LINK_STUB(mesh_staging_push)
M31_LINK_STUB(mesh_staging_push_prepared)
M31_LINK_STUB(mesh_staging_requeue)
M31_LINK_STUB(mesh_staging_requeue_prepared)
M31_LINK_STUB(mesh_staging_snapshot_uuids)
M31_LINK_STUB(mesh_touch_batch)
M31_LINK_STUB(mesh_try_claim)
M31_LINK_STUB(mesh_warm_members_batch)

/* Viewer.EvictStage */
M31_LINK_STUB(mesh_buffers_swap_active_lod_level)
M31_LINK_STUB(mesh_lod_clear_all)
M31_LINK_STUB(mesh_lod_inflight)
M31_LINK_STUB(mesh_lod_memo)
M31_LINK_STUB(mesh_lod_outcome)
M31_LINK_STUB(mesh_lod_seed)
M31_LINK_STUB(mesh_lod_snapshot)
M31_LINK_STUB(mesh_lod_telemetry)

/* Viewer.EvictStageRun */
M31_LINK_STUB(engine_evict_stage_attach)
M31_LINK_STUB(engine_evict_stage_cache_clear)
M31_LINK_STUB(engine_evict_stage_cache_put)
M31_LINK_STUB(engine_evict_stage_commit)
M31_LINK_STUB(engine_evict_stage_configure)
M31_LINK_STUB(engine_evict_stage_debug)
M31_LINK_STUB(engine_evict_stage_entered)
M31_LINK_STUB(engine_evict_stage_fixture)
M31_LINK_STUB(engine_evict_stage_query)
M31_LINK_STUB(engine_evict_stage_run)

/* Renderer.ReflectionWire */
M31_LINK_STUB(renderer_reflection_commit_v1)
M31_LINK_STUB(renderer_reflection_query_v1)
M31_LINK_STUB(renderer_reflection_remove_v1)
M31_LINK_STUB(renderer_reflection_reset_v1)
M31_LINK_STUB(renderer_reflection_upsert_v1)

/* Viewer.Frame.PerfTrace, Viewer.WndProc */
M31_LINK_STUB(renderer_present_extent)
M31_LINK_STUB(renderer_set_cursor_hidden)

/*
 * DRIFT CATCH-UP 2026-09-20 (master candidate, adapted from dC's ed6869cc).
 *
 * The gate target did not LINK on this base (perf line 0a1ec367):
 *   ld.lld: error: undefined symbol: lod_staging_* / lod_decode_to_cpu /
 *                                    occlusion_* / skin_info_get_*
 * and `ffiStubCoverageSuite` could not warn about any of it, because that suite runs
 * INSIDE the gate and the gate could not be built -- the exact "a suite that cannot be
 * built also cannot report a failure" case its own header names.  Three families were
 * not declared at all, so nothing was checking them for drift: `lod_`, `occlusion_`,
 * `skin_info_` (now added to `ffiStubFamilies`).
 *
 * This is dC's list adapted to THIS tree, not copied: her ed6869cc also stubbed
 * `renderer_set_genlod_*`, which belongs to her decimator GraphicsPrefs work and has no
 * foreign import here, while this tree foreign-imports eight symbols her branch did not
 * (`lod_staging_apply`, `lod_staging_bytes`, `occlusion_coverage_sync`,
 * `occlusion_drain_one`, `occlusion_enqueue`, `occlusion_enqueue_batch`,
 * `occlusion_frame_stats`, `occlusion_stats`).  The set below is exactly the symbols
 * this tree's `foreign import`s name in those three families -- the minimum that links.
 *
 * Link-only, like every other shim here: the gate does not load the viewer or the engine
 * DLL.  If one of these turns out to be CALLED by a gate path, it needs the exact-signature
 * form used above rather than this macro.
 */
/* Renderer.MeshBuffersFFI, Viewer.MeshCache, Viewer.EvictStage -- LOD staging + decode */
M31_LINK_STUB(lod_decode_to_cpu)
M31_LINK_STUB(lod_staging_apply)
M31_LINK_STUB(lod_staging_apply_frame)
M31_LINK_STUB(lod_staging_bytes)
M31_LINK_STUB(lod_staging_clear)
M31_LINK_STUB(lod_staging_depth)
M31_LINK_STUB(lod_staging_drain)
M31_LINK_STUB(lod_staging_push)
/* Renderer.MeshBuffersFFI, Viewer.MeshCache -- skin accessors */
M31_LINK_STUB(skin_info_get_alt_inv_bind_matrices_ptr)
M31_LINK_STUB(skin_info_get_inv_bind_matrices_ptr)
M31_LINK_STUB(skin_info_get_joint_count)
M31_LINK_STUB(skin_info_get_joint_name)
/* Viewer.Occlusion.OcclusionFFI, Viewer.Occlusion.AvatarOcclusion */
M31_LINK_STUB(occlusion_coverage_sync)
M31_LINK_STUB(occlusion_drain_one)
M31_LINK_STUB(occlusion_enqueue)
M31_LINK_STUB(occlusion_enqueue_batch)
M31_LINK_STUB(occlusion_frame_stats)
M31_LINK_STUB(occlusion_pending_count)
M31_LINK_STUB(occlusion_result_count)
M31_LINK_STUB(occlusion_stage_abort)
M31_LINK_STUB(occlusion_stage_add_body)
M31_LINK_STUB(occlusion_stage_add_garment)
M31_LINK_STUB(occlusion_stage_begin)
M31_LINK_STUB(occlusion_stage_commit)
M31_LINK_STUB(occlusion_stats)

/*
 * Drift catch-up, 2026-10-28 (lane-ALPHA).  The gate target stopped LINKING on master
 * c9781c5ef (BoxName pin lanealpha-962b1f23: ld.lld "undefined symbol" x20+, cabal rc 1):
 * 29 foreign imports in owned families reached src/ after this file's last sync
 * (6bb5abc0a, 10-19) with no stub, and ffiStubCoverageSuite cannot name them while the
 * link is broken (see its comment).  The list below is that suite's own rule applied by
 * hand: owned-family imports under src/ minus the symbols defined here.  The two CFloat
 * getters get exact signatures (a float return travels in xmm0, which a uintptr_t stub
 * would leave unset); the rest return integers or nothing and stay link-only.
 *
 * Same pass: Viewer.Frame.Stamp (fcst_) and Viewer.Frame.VisCore (fcvis_) are in the
 * gate's import closure, and their 21 imports resolve from the engine DLL (the viewer)
 * or a STANDALONE build of engine/frame_core_{stamp,vis}.cpp (their own selftests),
 * neither of which the gate links.  Both families were undeclared, so nothing checked
 * them; they are declared in ffiStubFamilies now, for the reason lod_ & co. were.
 */
/* Renderer.FFI */
M31_LINK_STUB(engine_attach_oracle_tick)
M31_LINK_STUB(renderer_broadcast_state_visible)
M31_LINK_STUB(renderer_broadcast_ui_version)
M31_LINK_STUB(renderer_drain_texture_discard_events)
M31_LINK_STUB(renderer_get_host_atlas_full_count)
float renderer_get_ui_frost(void) { return 0.0f; }
M31_LINK_STUB(renderer_set_hovertext_visible)
M31_LINK_STUB(renderer_set_hud_pinned_textures)
M31_LINK_STUB(renderer_set_ui_frost)
M31_LINK_STUB(renderer_update_texture_distances)
M31_LINK_STUB(scene_attach_live_bind)
M31_LINK_STUB(scene_attach_live_world_pos)
M31_LINK_STUB(scene_attach_live_world_pos_batch)
/* Viewer.UIFFI */
float renderer_get_status_height(void) { return 0.0f; }
/* Viewer.SceneFFI */
M31_LINK_STUB(scene_set_hover_text)
/* Viewer.TextureAnimPublication */
M31_LINK_STUB(renderer_texanim_clear)
M31_LINK_STUB(renderer_texanim_frame)
M31_LINK_STUB(renderer_texanim_hud_build)
M31_LINK_STUB(renderer_texanim_hud_material)
M31_LINK_STUB(renderer_texanim_serial)
M31_LINK_STUB(renderer_texanim_set)
/* Viewer.MeshCache -- shadow demand */
M31_LINK_STUB(engine_shadow_demand_active)
M31_LINK_STUB(engine_shadow_demand_clear)
M31_LINK_STUB(engine_shadow_demand_epoch)
M31_LINK_STUB(engine_shadow_demand_rearm_after)
M31_LINK_STUB(engine_shadow_demand_rearm_if_current)
M31_LINK_STUB(engine_shadow_demand_start)
M31_LINK_STUB(engine_shadow_demand_stop)
M31_LINK_STUB(engine_shadow_demand_wait_pop)
/* Viewer.Frame.PerfTrace */
M31_LINK_STUB(engine_ladder_cost_frame)
/* Viewer.Frame.Stamp */
M31_LINK_STUB(fcst_config)
M31_LINK_STUB(fcst_kept_set)
M31_LINK_STUB(fcst_kept_stamp)
M31_LINK_STUB(fcst_kept_warm)
M31_LINK_STUB(fcst_negctl_set)
M31_LINK_STUB(fcst_pending_members)
M31_LINK_STUB(fcst_skbuilt_stamp)
M31_LINK_STUB(fcst_stamp)
M31_LINK_STUB(fcst_stats)
M31_LINK_STUB(fcst_touch_flush)
M31_LINK_STUB(fcst_vis_advance)
M31_LINK_STUB(fcst_vis_members)
M31_LINK_STUB(fcst_window_members)
/* Viewer.Frame.VisCore */
M31_LINK_STUB(fcvis_commit)
M31_LINK_STUB(fcvis_frame)
M31_LINK_STUB(fcvis_get_absent)
M31_LINK_STUB(fcvis_reset_hyst)
M31_LINK_STUB(fcvis_seed_committed)
M31_LINK_STUB(fcvis_seed_hyst)
M31_LINK_STUB(fcvis_set_negctl)
M31_LINK_STUB(fcvis_stats)

/*
 * Drift catch-up, 2026-10-28 (lane-ALPHA, gate-green item 0).  E-1 (d992418a3) added
 * Viewer.EvictTier's 8 engine_ imports with no stub; ffiStubCoverageSuite named them
 * (ffi.stubs.missing: 8).  The gate still links because EvictTier is not in its import
 * closure yet.  Every one returns an integer, a pointer or nothing: link-only.
 */
/* Viewer.EvictTier */
M31_LINK_STUB(engine_evict_tier_dry_pick)
M31_LINK_STUB(engine_evict_tier_grace)
M31_LINK_STUB(engine_evict_tier_grace_fold_pod)
M31_LINK_STUB(engine_evict_tier_pick_grace)
M31_LINK_STUB(engine_evict_tier_run)
M31_LINK_STUB(engine_evict_tier_union_hash)
M31_LINK_STUB(engine_evict_tier_win_stats)
M31_LINK_STUB(engine_evict_tier_window)

/*
 * Drift catch-up, 2026-11-04 (lane-OUTFIT).  BODYVIEW (d2b4fc833) and joinWaitMs
 * (30a7aadd9) added two Renderer.FFI imports with no stub; the gate's link named
 * them (ld.lld: undefined symbol, BoxName build laneoutfit-8fa8e485).  Both write
 * through out-pointers and return nothing; the gate never calls them: link-only.
 */
/* Renderer.FFI */
M31_LINK_STUB(renderer_take_body_view)
M31_LINK_STUB(renderer_take_join_wait_ms)
/* PETROOT e5ff867ff (11-07) added this Renderer.FFI import with no stub; the gate never calls it: link-only. */
M31_LINK_STUB(scene_attach_live_owners_set)
/* lane-HP glTF overrides (8c0cbfefe..922dbd873, landed 8add4b541) added these two FFI imports with no
 * stub; the gate's link named them (ld.lld: undefined symbol, BoxName build lanealpha-cb600b4a). Both
 * return nothing; the gate never calls them: link-only. */
M31_LINK_STUB(scene_update_gltf_override_factors)
M31_LINK_STUB(scene_get_ovr_fallthrough)
/* lane-HP SHADOWS-OFF (02cea2e8e + 9df57e8dc, land candidate 3bb098323) added this Renderer.FFI import
 * with no stub; the gate's link named it (ld.lld: undefined symbol, BoxName build
 * lanehp-shadowsoff-land-2026-11-18-nb-user-3bb09832). Returns nothing; the gate never calls it: link-only. */
M31_LINK_STUB(renderer_set_shadows_off)
/* lane-HPSCENE AV-ADM (2026-11-19): Viewer.AvatarAdmitFFI imports engine/avatar_admit.cpp. The gate never
 * calls them (the admit pass does not run in the gate): link-only. */
/* Viewer.AvatarAdmitFFI (lane-HPSCENE) */
M31_LINK_STUB(engine_avadm_push)
M31_LINK_STUB(engine_avadm_stats)
M31_LINK_STUB(engine_avadm_part_bits)
M31_LINK_STUB(engine_avadm_fixture)
M31_LINK_STUB(engine_avadm_counters)
/* lane-HP GBSPAN (794bf2470) added this Renderer.FFI import with no stub, so m31-gate-phase01 stopped
 * building (BoxName manifests of f626fdebb / d6637133f: FAIL(rc 1)). Returns nothing; link-only. */
M31_LINK_STUB(renderer_get_gbuf_span_counts)
/* lane-BUG DISKCAP-SCOPE (2026-11-25): Viewer.Frame.PerfTrace reads the engine disk caches' totals for the
 * [DISKCAP] line. The gate never runs that readout: link-only. */
M31_LINK_STUB(engine_disk_cache_totals)
/* lane-HPFEED SDBW (2026-11-26): Viewer.SceneFFI imports the engine's HUD candidate lids for the SDB
 * worker's resolve arm. The gate never runs that arm: link-only. */
M31_LINK_STUB(scene_resolve_hud_candidates_ex)
/* lane-HPSCENE RQM-L2 fused (2026-11-29): Renderer.MeshBuffersFFI imports mesh_redrive_flags for runMeshRedrive
 * (the engine per-uuid membership flags). The gate never runs a redrive pass: link-only. */
M31_LINK_STUB(mesh_redrive_flags)
/* lane-HPFEED [FOLLOWGATHER-RACE] (2026-11-28): app/AnimeshAnimSelftest.hs imports the G1 follow gather-skip counters
 * for its --followgather-race mode. The gate scans src/ only and never runs that mode: link-only (Envy ruling e). */
M31_LINK_STUB(scene_follow_gather_stats)
/* lane-UPLOAD (2026-12-22): Viewer.Upload.Preview draws the model of the upload window with engine/upload_preview.cpp,
 * which reads its pictures as well. The gate does neither: link-only. */
M31_LINK_STUB(upload_preview_draw)
M31_LINK_STUB(upload_preview_fit)
M31_LINK_STUB(upload_preview_read_picture)
M31_LINK_STUB(upload_levels_open)   /* Viewer.Upload.Levels over engine/upload_levels.cpp */
M31_LINK_STUB(upload_levels_drop)
M31_LINK_STUB(upload_levels_work)
M31_LINK_STUB(upload_levels_take)
M31_LINK_STUB(upload_levels_copy)
M31_LINK_STUB(upload_levels_close)
/* lane-WATER (2026-12-21): Renderer.FFI imports the Water quality setting (Settings > Advanced Graphics). The gate has no engine and
 * never opens that page: link-only. */
M31_LINK_STUB(renderer_set_water_quality)
M31_LINK_STUB(renderer_get_water_quality)
