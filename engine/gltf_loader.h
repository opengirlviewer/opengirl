#pragma once

#include "renderer_types.h"
#include <vector>
#include <string>

// ======================================================================
// glTF Loader — Milestone 7d
//
// Loads .glb/.gltf models using cgltf + stb_image, creates renderer
// resources via the public API. Zero Vulkan dependencies.
// ======================================================================

struct LoadedMesh {
    BufferHandle   vertexBuffer = INVALID_BUFFER;
    BufferHandle   indexBuffer  = INVALID_BUFFER;
    uint32_t       indexCount   = 0;
    MaterialHandle material     = INVALID_MATERIAL;
    float          modelMatrix[16] = {};
    RenderLayer    renderLayer  = RenderLayer::Opaque; // P5a: set from glTF alphaMode
};

struct LoadedModel {
    std::vector<LoadedMesh>    meshes;
    std::vector<TextureHandle> textures;
    std::vector<MaterialHandle> materials;
    std::vector<BufferHandle>  buffers;
    std::string name;
};

// Load a glTF/glb model from disk. Returns true on success.
// Creates all GPU resources (buffers, textures, materials) via Renderer_* API.
bool loadGLTF(const char* path, LoadedModel& outModel);

// Destroy all GPU resources owned by the model.
void unloadModel(LoadedModel& model);
