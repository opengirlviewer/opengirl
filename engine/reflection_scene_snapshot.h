#pragma once
#include "scene_object_manager.h"
#include <cstdint>
// Internal C++ snapshot seam, not an app ABI. Copies every loaded object under
// the existing scene read lock; never a camera/nearby/visible/delta subset.
// Returns false without partial copying if capacity is insufficient.
bool reflectionSceneSnapshot(CSceneObject* out,uint32_t capacity,uint32_t& count,
                             uint64_t& sceneGeneration,uint64_t& transformGeneration);
