#pragma once
#include "texture_animation.h"
#ifdef __cplusplus
extern "C" {
#endif
/* A discrete frame-animation cell on a measured grid, as the default-off animated reflection capture consumes it
 * (texanim_rt::atlasRows). face=-1 means all faces. */
typedef struct TextureAtlasRowV1 {
 uint8_t uuid[16]; uint32_t localId; int32_t face;
 uint32_t frameIndex, sizeX, sizeY, reserved; uint64_t revision;
} TextureAtlasRowV1;
#ifdef __cplusplus
}
static_assert(sizeof(TextureAtlasRowV1)==48,"atlas row ABI");
#endif
