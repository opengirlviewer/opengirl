#pragma once

#include "renderer_types.h"
#include "vendor/cgltf/cgltf.h"

// Validate the material subset this renderer can consume without silently
// weakening glTF schema defaults, dependencies, types, or numeric domains.
// reason receives a bounded static label and never asset content.
bool gltfMaterialContractValid(const cgltf_data* data,
                               const char** reason = nullptr) noexcept;

// Single cgltf -> renderer scalar packing choke point used by production and
// the compiled cross-route corpus.
MaterialParams gltfMaterialParamsFromCGLTF(
    const cgltf_material& material) noexcept;

// glTF 2.0 material used by primitives with no material property.
MaterialParams gltfDefaultMaterialParams() noexcept;
