#pragma once
#include <cstdint>
// Measured full-range mode3 classes only. Grid is independent of texture extent.
inline bool textureAtlasGridSupported(uint32_t x,uint32_t y) {
 return (x==4 && y==4) || (x==2 && y==3) || (x==4 && y==2);
}
inline bool textureAtlasFaceSupported(int32_t face) { return face>=-1 && face<=127; }
inline bool textureAtlasIncludesFace(int32_t requested,uint32_t actual) {
 return requested==-1 || (requested>=0 && uint32_t(requested)==actual);
}
