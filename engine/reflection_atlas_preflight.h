#pragma once
#include "reflection_draws.h"
#include "reflection_atlas_key.h"
#include "texture_atlas_material.h"
#include "resource_manager.h"
namespace rp977 {
// Owner frame lane only. Inspect the entire bounded atlas snapshot before GPU
// allocation. No cache, descriptor writes or lifetime claim: SceneGPU retains
// its consumption-time checks and the owning frame retains borrowed resources.
inline bool atlasCapturePreflight(const DrawFaces& input, ResourceManager& resources, unsigned slot) {
 if(input.atlas.empty())return true; // Preserve sky and non-atlas paths.
 if(slot>=kEngineFramesInFlight || input.atlas.size()>DrawFaces::MaxAtlasDraws)return false;
 for(const auto& a:input.atlas) {
  if(a.cubeFace>=6 || input.faces[a.cubeFace].size()>DrawFaces::MaxDrawsPerFace
     || a.drawIndex>=input.faces[a.cubeFace].size()
     || !atlasCaptureScope(a.sizeX,a.sizeY,a.cell,a.addressedFace,a.materialFace)
     || input.faces[a.cubeFace][a.drawIndex].material!=a.base)return false;
  const auto* mat=resources.getMaterial(a.base);
  if(!mat || !mat->staticReflectionSource || !mat->descriptorSet[slot]
     || mat->descRewritePending[slot] || !textureAtlasMaterialSupported(mat->params)
     || mat->params.alphaMode!=AlphaMode::Opaque
     || resources.staleMaterialTexture(mat)!=INVALID_TEXTURE)return false;
 }
 return true;
}
}

