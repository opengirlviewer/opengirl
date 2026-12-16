/*
 * opengirlH.h — C interface to all Haskell LL library replacements
 *
 * This header declares every foreign export ccall from the opengirlH DLL.
 * Include this in Firestorm's C++ shim layer to call Haskell functions.
 *
 * IMPORTANT: Call hs_init() before any other function, and hs_exit() on shutdown.
 * On Windows with standalone DLL, this is handled automatically by DllMain.
 *
 * String ownership: Functions returning char* allocate with malloc.
 * Caller must free with the corresponding *_free_string() function.
 *
 * Handle ownership: Functions returning uint64_t handles allocate internal objects.
 * Caller must destroy with the corresponding *_destroy() function.
 */

#ifndef OPENGIRLH_H
#define OPENGIRLH_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* ================================================================
 * GHC RTS (call these if not using standalone DLL)
 * ================================================================ */
extern void hs_init(int* argc, char*** argv);
extern void hs_exit(void);

/* ================================================================
 * llmath — Transform Pipeline (TransformFFI)
 * ================================================================ */

/* Lifecycle (no-ops, symmetric with hs_init/hs_exit) */
void hs_transform_init(void);
void hs_transform_shutdown(void);

/* Coordinate conversions */
void sl_to_engine(const float* sl_pos, float* engine_pos);
void engine_to_sl(const float* engine_pos, float* sl_pos);
void remap_vector_sl_to_engine(const float* sl_vec, float* engine_vec);

/* Quaternion operations — all [x,y,z,w] order */
void quat_rotate_vector(const float* quat, const float* vec, float* out);
void hamilton_product(const float* q1, const float* q2, float* out);
void quat_conjugate(const float* q, float* out);
void quat_normalize(const float* q, float* out);
void quat_slerp(float t, const float* q1, const float* q2, float* out);
void quat_nlerp(float t, const float* q1, const float* q2, float* out);
void quat_shortest_arc(const float* from, const float* to, float* out);
void quat_from_matrix(const float* mat4x4, float* quat_out);

/* Vector3 operations */
float vec3_dot(const float* a, const float* b);
void  vec3_cross(const float* a, const float* b, float* out);
void  vec3_normalize(const float* v, float* out);
float vec3_length(const float* v);
float vec3_length_squared(const float* v);
float vec3_dist(const float* a, const float* b);
float angle_between_vecs(const float* a, const float* b);
void  vec3_lerp(float t, const float* a, const float* b, float* out);
void  vec3_scale_vec(const float* v, const float* scale, float* out);

/* Matrix operations — row-major float[16] */
void build_model_matrix(const float* pos, const float* rot, const float* scale, float* out);
void init_all_sl(const float* scale, const float* quat, const float* pos, float* out);
void mat4_multiply(const float* a, const float* b, float* out);
void vec3_transform_by_mat4(const float* vec, const float* mat, float* out);
void vec3_rotate_by_mat4(const float* vec, const float* mat, float* out);
void mat4_init_rot_trans(const float* quat, const float* pos, float* out);
void mat4_get_translation(const float* mat, float* out);
void mat4_invert(const float* mat, float* out);
void coord_frame_to_matrix(const float* origin_axes, const float* eye, float* out);

/* Parent-child transform composition */
void child_world_transform(const float* parent_rot, const float* parent_pos,
                           const float* child_pos, const float* child_rot,
                           float* world_pos, float* world_rot);

/* Camera pipeline */
void camera_world_pos_engine(float offset_dist, const float* heading_quat,
                             const float* avatar_pos, float* out);
void camera_rotation_engine(float yaw, float pitch, float* out);

/* ================================================================
 * llcommon — UUID (LLCommon.FFI)
 * ================================================================ */

uint64_t lluuid_create_null(void);
uint64_t lluuid_create_from_bytes(const uint8_t* bytes16);
uint64_t lluuid_create_from_string(const char* str);
uint64_t lluuid_generate(void);
void     lluuid_destroy(uint64_t handle);
int      lluuid_is_null(uint64_t handle);
void     lluuid_to_string(uint64_t handle, char* out36);
void     lluuid_get_bytes(uint64_t handle, uint8_t* out16);
uint32_t lluuid_get_crc32(uint64_t handle);
int      lluuid_compare(uint64_t a, uint64_t b);
uint64_t lluuid_xor(uint64_t a, uint64_t b);
uint64_t lluuid_combine(uint64_t a, uint64_t b);

/* ================================================================
 * llcommon — LLSD (LLCommon.FFI)
 * ================================================================ */

/* Constructors */
uint64_t llsd_create_undef(void);
uint64_t llsd_create_bool(int val);
uint64_t llsd_create_integer(int32_t val);
uint64_t llsd_create_real(double val);
uint64_t llsd_create_string(const char* val);
uint64_t llsd_create_map(void);
uint64_t llsd_create_array(void);
uint64_t llsd_create_uuid(uint64_t uuid_handle);
uint64_t llsd_create_date(double seconds);
uint64_t llsd_create_uri(const char* uri);
uint64_t llsd_create_binary(const uint8_t* data, int len);

/* Lifecycle */
void llsd_destroy(uint64_t handle);

/* Type queries */
int llsd_get_type(uint64_t handle);
int llsd_is_defined(uint64_t handle);

/* Scalar accessors */
int     llsd_as_boolean(uint64_t handle);
int32_t llsd_as_integer(uint64_t handle);
double  llsd_as_real(uint64_t handle);
char*   llsd_as_string(uint64_t handle);  /* caller must free */
uint64_t llsd_as_uuid(uint64_t handle);

/* Map operations */
int      llsd_map_has(uint64_t handle, const char* key);
uint64_t llsd_map_get(uint64_t handle, const char* key);
void     llsd_map_insert(uint64_t handle, const char* key, uint64_t val_handle);
void     llsd_map_erase(uint64_t handle, const char* key);
int      llsd_map_size(uint64_t handle);

/* Array operations */
uint64_t llsd_array_get(uint64_t handle, int index);
void     llsd_array_append(uint64_t handle, uint64_t val_handle);
int      llsd_array_size(uint64_t handle);

/* Serialization */
uint8_t* llsd_serialize_binary(uint64_t handle, int* out_len);
uint64_t llsd_deserialize_binary(const uint8_t* data, int len);
char*    llsd_serialize_xml(uint64_t handle);       /* caller must free */
char*    llsd_serialize_notation(uint64_t handle);  /* caller must free */

/* String cleanup */
void llcommon_free_string(char* ptr);

/* ================================================================
 * llcommon — LLDate (LLCommon.FFI)
 * ================================================================ */

uint64_t lldate_create(double seconds_since_epoch);
double   lldate_seconds_since_epoch(uint64_t handle);
int      lldate_is_null(uint64_t handle);
void     lldate_destroy(uint64_t handle);

/* ================================================================
 * llcommon — Asset Types (LLCommon.FFI)
 * ================================================================ */

char* llasset_type_name(int32_t asset_type);  /* caller must free */

/* ================================================================
 * llmessage — Message System (LLMessage.FFI)
 * ================================================================ */

/* Lifecycle */
int  llmsg_init(void);
void llmsg_shutdown(void);

/* Message building (send path) */
void llmsg_new_message(const char* name);
void llmsg_next_block(const char* block_name);
void llmsg_add_u8(const char* var, uint8_t val);
void llmsg_add_u16(const char* var, uint16_t val);
void llmsg_add_u32(const char* var, uint32_t val);
void llmsg_add_u64(const char* var, uint64_t val);
void llmsg_add_s8(const char* var, int8_t val);
void llmsg_add_s16(const char* var, int16_t val);
void llmsg_add_s32(const char* var, int32_t val);
void llmsg_add_f32(const char* var, float val);
void llmsg_add_f64(const char* var, double val);
void llmsg_add_bool(const char* var, int val);
void llmsg_add_string(const char* var, const char* val);
void llmsg_add_uuid(const char* var, const uint8_t* uuid16);
void llmsg_add_uuid_string(const char* var, const char* uuid_str);
void llmsg_add_vector3(const char* var, const float* xyz);
void llmsg_add_quat(const char* var, const float* xyzw);
void llmsg_add_binary(const char* var, const uint8_t* data, int len);

/* Message reading (receive path) */
uint8_t  llmsg_get_u8(const char* block, const char* var, int block_idx);
uint32_t llmsg_get_u32(const char* block, const char* var, int block_idx);
int32_t  llmsg_get_s32(const char* block, const char* var, int block_idx);
float    llmsg_get_f32(const char* block, const char* var, int block_idx);
void     llmsg_get_uuid(const char* block, const char* var, int block_idx, uint8_t* out16);
char*    llmsg_get_string(const char* block, const char* var, int block_idx);  /* caller must free */
int      llmsg_get_bool(const char* block, const char* var, int block_idx);
int      llmsg_get_number_of_blocks(const char* block_name);

/* Sender info */
char*    llmsg_get_sender(void);  /* caller must free */
uint32_t llmsg_get_sender_ip(void);
uint16_t llmsg_get_sender_port(void);

/* Handler registration */
typedef void (*llmsg_handler_fn)(const char* msg_name);
void llmsg_set_handler(const char* msg_name, llmsg_handler_fn handler);

/* Circuit management */
void llmsg_enable_circuit(uint32_t ip, uint16_t port, uint32_t circuit_code);
void llmsg_disable_circuit(uint32_t ip, uint16_t port);

/* Host operations */
uint64_t llhost_create(uint32_t ip, uint16_t port);
char*    llhost_to_string(uint32_t ip, uint16_t port);  /* caller must free */
int      llhost_is_ok(uint32_t ip, uint16_t port);

/* Message state queries */
char* llmsg_get_current_msg_name(void);  /* caller must free */
int   llmsg_is_building(void);
int   llmsg_get_message_size(void);

/* String cleanup */
void llmsg_free_string(char* ptr);

/* ================================================================
 * llxml — XML DOM (LLXml.FFI)
 * ================================================================ */

uint64_t llxml_parse_string(const char* xml);
void     llxml_destroy(uint64_t handle);
char*    llxml_get_name(uint64_t handle);       /* caller must free */
char*    llxml_get_value(uint64_t handle);       /* caller must free */
int      llxml_has_attribute(uint64_t handle, const char* attr);
char*    llxml_get_attribute(uint64_t handle, const char* attr);  /* caller must free */
int      llxml_child_count(uint64_t handle);
uint64_t llxml_get_child(uint64_t handle, int index);
uint64_t llxml_get_child_by_name(uint64_t handle, const char* name);
void     llxml_free_string(char* ptr);

/* ================================================================
 * llcorehttp — HTTP Client (LLCoreHttp.FFI)
 * ================================================================ */

int      llhttp_init(void);
void     llhttp_shutdown(void);
uint32_t llhttp_create_policy_class(void);

/* Headers */
uint64_t llhttp_headers_create(void);
void     llhttp_headers_add(uint64_t handle, const char* key, const char* val);
void     llhttp_headers_destroy(uint64_t handle);

/* Options */
uint64_t llhttp_options_create(void);
void     llhttp_options_set_timeout(uint64_t handle, int seconds);
void     llhttp_options_set_retries(uint64_t handle, int count);
void     llhttp_options_destroy(uint64_t handle);

/* Constants */
int      llhttp_status_ok(void);
uint32_t llhttp_default_policy_id(void);

/* ================================================================
 * llfilesystem — Path Resolution (LLFilesystem.FFI)
 * ================================================================ */

void  lldir_init(const char* app_dir, const char* user_dir, const char* temp_dir);
char* lldir_get_expanded(uint32_t path_type, const char* filename);  /* caller must free */
char* lldir_get_delimiter(void);                                      /* caller must free */
char* lldir_get_base_filename(const char* path, int strip_ext);       /* caller must free */
char* lldir_get_dir_name(const char* path);                           /* caller must free */
char* lldir_get_extension(const char* path);                          /* caller must free */
char* lldiskcache_filepath(const char* cache_dir, const char* uuid, int8_t asset_type);  /* caller must free */
int   llfs_glob_match(const char* pattern, const char* name);
void  llfs_free_string(char* ptr);

/* ================================================================
 * llprimitive — Texture Entry, Materials, Prims (LLPrimitive.FFI)
 * ================================================================ */

/* Texture entry bit extraction (packed byte) */
uint8_t llte_get_bump(uint8_t packed);
uint8_t llte_get_shiny(uint8_t packed);
int     llte_get_fullbright(uint8_t packed);
uint8_t llte_get_texgen(uint8_t packed);
int     llte_get_media_flags(uint8_t packed);

/* Material properties */
float llmat_get_friction(uint8_t material_code);
float llmat_get_restitution(uint8_t material_code);
float llmat_get_density(uint8_t material_code);

/* Prim operations */
int   llprim_can_link(float dist, float size1, float size2);
float llvol_constrain_profile(float param);
float llvol_constrain_path(float param);
int   llobj_has_flag(uint32_t flags, uint32_t flag);

/* Constants */
int llprim_max_tes(void);
int llprim_max_prims(void);

/* ================================================================
 * llimage — Image Codec (LLImage.FFI)
 * ================================================================ */

int   llimage_codec_from_extension(const char* ext);
int   llimage_min_size(void);
int   llimage_max_size(void);
int   llimage_max_discard(void);
int   llimage_first_packet_size(void);
int   llimage_http_packet_size(void);
int   llimage_codec_j2c(void);
int   llimage_codec_png(void);
int   llimage_codec_jpeg(void);
float llimage_default_compression_rate(void);

/* ================================================================
 * llcharacter — Skeleton & Animation (LLCharacter.FFI)
 * ================================================================ */

int   llchar_max_animated_joints(void);
int   llchar_max_joints_per_mesh(void);
int   llchar_max_priority(void);
int   llchar_hand_pose_count(void);
char* llchar_hand_pose_name(int index);  /* caller must free */
int   llchar_gesture_step_count(void);
float llchar_max_anim_duration(void);
int   llchar_keyframe_version(void);
int   llchar_max_chain_length(void);
int   llchar_max_visual_params(void);

/* ================================================================
 * llappearance — Wearables & Textures (LLAppearance.FFI)
 * ================================================================ */

int32_t llapp_tex_num_indices(void);
char*   llapp_tex_index_name(int index);  /* caller must free */
int32_t llapp_baked_num_indices(void);
int32_t llapp_mesh_num_indices(void);
int32_t llapp_wearable_count(void);
char*   llapp_wearable_name(int index);  /* caller must free */
int32_t llapp_max_clothing_layers(void);
int     llapp_max_color_values(void);
int32_t llapp_avatar_hover(void);

/* ================================================================
 * llwindow — Window & Input Constants (LLWindow.FFI)
 * ================================================================ */

int      llwin_cursor_count(void);
char*    llwin_cursor_name(int index);  /* caller must free */
uint32_t llwin_mask_none(void);
uint32_t llwin_mask_control(void);
uint32_t llwin_mask_alt(void);
uint32_t llwin_mask_shift(void);
uint32_t llwin_mask_modifiers(void);
uint32_t llwin_osmb_ok(void);
uint32_t llwin_osmb_okcancel(void);
uint32_t llwin_osmb_yesno(void);
int32_t  llwin_osbtn_yes(void);
int32_t  llwin_osbtn_no(void);
int32_t  llwin_osbtn_ok(void);
int32_t  llwin_osbtn_cancel(void);
int      llwin_swap_method_count(void);

#ifdef __cplusplus
}
#endif

#endif /* OPENGIRLH_H */
