#pragma once
#include "scene_object_manager.h"
#ifdef __cplusplus
extern "C" {
#endif
SCENE_API void* rich_material_create(void);
SCENE_API void rich_material_stop(void*);
SCENE_API void rich_material_destroy(void*);
SCENE_API void rich_material_epoch(void*,uint64_t);
SCENE_API uint32_t rich_material_submit(void*,uint64_t,const uint8_t*,const void*,uint32_t);
SCENE_API uint32_t rich_material_requests(void*,uint64_t,uint64_t*,uint8_t*,uint32_t);
SCENE_API uint32_t rich_material_pump(void*,float,float,float,uint32_t,uint64_t*);
#ifdef __cplusplus
}
#endif
