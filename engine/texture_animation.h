#pragma once
#include <stdint.h>
#include "renderer_c_api.h"
#ifdef __cplusplus
extern "C" {
#endif
/* [TEXANIM] general texture animation (engine/texanim_runtime.h). The viewer passes each TextureAnim block on
 * change only; the engine owns the clock, the per-face material copies and the per-frame evaluation.
 * block = the 16 wire bytes. epoch = the viewer's scene epoch; an older epoch is ignored, a newer one resets. */
RENDERER_API int32_t  renderer_texanim_set(uint32_t localId, const uint8_t* uuid16, const uint8_t* block16, uint64_t epoch);
RENDERER_API void     renderer_texanim_clear(uint32_t localId, uint64_t epoch);
RENDERER_API int32_t  renderer_texanim_frame(void);   /* hs-render, once per frame: 1 = drawn face set may have changed */
RENDERER_API uint64_t renderer_texanim_serial(uint32_t localId);
RENDERER_API uint64_t renderer_texanim_hud_material(uint32_t localId, const uint8_t* uuid16, uint32_t face, uint64_t base);
RENDERER_API void     renderer_texanim_hud_build(int32_t phase);   /* 0 = HUD rebuild opens, 1 = closes */
/* Called only after renderer cleanup; GPU resources belong to ResourceManager. */
void texture_animation_forget_after_cleanup(void);
#ifdef __cplusplus
}
#endif
