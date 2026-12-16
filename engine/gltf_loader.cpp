#include "gltf_loader.h"
#include "gltf_material_contract.h"
#include "renderer_api.h"

#include "vendor/cgltf/cgltf.h"
#include "vendor/stb/stb_image.h"

#include <cstdio>
#include <cstring>
#include <cmath>
#include <string>
#include <vector>
#include <unordered_map>

// ======================================================================
// glTF Loader — Milestone 7d + P5a (alphaMode, UV transforms, ORM)
// ======================================================================

static void mat4Identity(float m[16]) {
    memset(m, 0, sizeof(float) * 16);
    m[0] = m[5] = m[10] = m[15] = 1.0f;
}

static void mat4FromCgltf(float out[16], const cgltf_node* node) {
    if (node->has_matrix) {
        memcpy(out, node->matrix, sizeof(float) * 16);
    } else {
        // Compose from TRS
        float tx = 0, ty = 0, tz = 0;
        float qx = 0, qy = 0, qz = 0, qw = 1;
        float sx = 1, sy = 1, sz = 1;

        if (node->has_translation) {
            tx = node->translation[0];
            ty = node->translation[1];
            tz = node->translation[2];
        }
        if (node->has_rotation) {
            qx = node->rotation[0];
            qy = node->rotation[1];
            qz = node->rotation[2];
            qw = node->rotation[3];
        }
        if (node->has_scale) {
            sx = node->scale[0];
            sy = node->scale[1];
            sz = node->scale[2];
        }

        // Quaternion to rotation matrix, then scale and translate
        // Column-major for GLSL compatibility
        float xx = qx*qx, yy = qy*qy, zz = qz*qz;
        float xy = qx*qy, xz = qx*qz, yz = qy*qz;
        float wx = qw*qx, wy = qw*qy, wz = qw*qz;

        out[0]  = (1 - 2*(yy+zz)) * sx;
        out[1]  = (2*(xy+wz)) * sx;
        out[2]  = (2*(xz-wy)) * sx;
        out[3]  = 0;
        out[4]  = (2*(xy-wz)) * sy;
        out[5]  = (1 - 2*(xx+zz)) * sy;
        out[6]  = (2*(yz+wx)) * sy;
        out[7]  = 0;
        out[8]  = (2*(xz+wy)) * sz;
        out[9]  = (2*(yz-wx)) * sz;
        out[10] = (1 - 2*(xx+yy)) * sz;
        out[11] = 0;
        out[12] = tx;
        out[13] = ty;
        out[14] = tz;
        out[15] = 1;
    }
}

static void mat4Multiply(float out[16], const float a[16], const float b[16]) {
    float tmp[16];
    for (int col = 0; col < 4; col++) {
        for (int row = 0; row < 4; row++) {
            float sum = 0;
            for (int k = 0; k < 4; k++) {
                sum += a[k*4+row] * b[col*4+k];
            }
            tmp[col*4+row] = sum;
        }
    }
    memcpy(out, tmp, sizeof(float) * 16);
}

// Read accessor data as floats (handles all component types)
static bool readAccessorFloats(const cgltf_accessor* accessor, float* out, cgltf_size floatCount) {
    return cgltf_accessor_unpack_floats(accessor, out, floatCount) == floatCount;
}

// Read accessor data as uint16 indices
static bool readAccessorIndices(const cgltf_accessor* accessor, std::vector<uint16_t>& out) {
    out.resize(accessor->count);
    for (cgltf_size i = 0; i < accessor->count; i++) {
        out[i] = static_cast<uint16_t>(cgltf_accessor_read_index(accessor, i));
    }
    return true;
}

// Load a texture from glTF image data
static TextureHandle loadGltfTexture(const cgltf_image* image, const cgltf_data* /*data*/,
                                      const std::string& basePath) {
    int w = 0, h = 0, channels = 0;
    unsigned char* pixels = nullptr;

    if (image->buffer_view) {
        // Embedded texture (in .glb)
        const uint8_t* bufData = static_cast<const uint8_t*>(image->buffer_view->buffer->data);
        const uint8_t* imgData = bufData + image->buffer_view->offset;
        cgltf_size imgSize = image->buffer_view->size;
        pixels = stbi_load_from_memory(imgData, static_cast<int>(imgSize), &w, &h, &channels, 4);
    } else if (image->uri && strncmp(image->uri, "data:", 5) != 0) {
        // External file
        std::string fullPath = basePath + "/" + image->uri;
        pixels = stbi_load(fullPath.c_str(), &w, &h, &channels, 4);
    }

    if (!pixels) {
        fprintf(stderr, "[glTF] Failed to load texture: %s\n",
                image->uri ? image->uri : "(embedded)");
        return INVALID_TEXTURE;
    }

    TextureHandle handle = Renderer_CreateTexture(
        static_cast<uint32_t>(w), static_cast<uint32_t>(h), pixels);
    stbi_image_free(pixels);

    fprintf(stdout, "[glTF] Loaded texture: %dx%d (%s)\n", w, h,
            image->uri ? image->uri : "embedded");
    return handle;
}

// Get base directory from a file path
static std::string getBaseDir(const char* path) {
    std::string s(path);
    auto pos = s.find_last_of("/\\");
    return (pos != std::string::npos) ? s.substr(0, pos) : ".";
}

bool loadGLTF(const char* path, LoadedModel& outModel) {
    cgltf_options options = {};
    cgltf_data* data = nullptr;

    cgltf_result result = cgltf_parse_file(&options, path, &data);
    if (result != cgltf_result_success) {
        fprintf(stderr, "[glTF] Failed to parse %s: error %d\n", path, (int)result);
        return false;
    }

    const char* materialReason = nullptr;
    if (!gltfMaterialContractValid(data, &materialReason)) {
        fprintf(stderr, "[glTF] Material contract rejected %s: %s\n",
                path, materialReason ? materialReason : "invalid_material");
        cgltf_free(data);
        return false;
    }

    result = cgltf_load_buffers(&options, data, path);
    if (result != cgltf_result_success) {
        fprintf(stderr, "[glTF] Failed to load buffers for %s\n", path);
        cgltf_free(data);
        return false;
    }
    std::string basePath = getBaseDir(path);

    fprintf(stdout, "[glTF] Loading %s: %zu meshes, %zu materials, %zu textures, %zu images\n",
            path, data->meshes_count, data->materials_count,
            data->textures_count, data->images_count);

    // Load all images as textures
    std::unordered_map<cgltf_size, TextureHandle> textureMap;
    for (cgltf_size i = 0; i < data->images_count; i++) {
        TextureHandle tex = loadGltfTexture(&data->images[i], data, basePath);
        if (tex != INVALID_TEXTURE) {
            textureMap[i] = tex;
            outModel.textures.push_back(tex);
        }
    }

    // Create materials
    std::unordered_map<cgltf_size, MaterialHandle> materialMap;
    std::unordered_map<cgltf_size, RenderLayer> materialRenderLayer; // P5a: track per-material render layer
    for (cgltf_size i = 0; i < data->materials_count; i++) {
        const cgltf_material& mat = data->materials[i];
        MaterialParams mp = gltfMaterialParamsFromCGLTF(mat);

        if (mat.has_pbr_metallic_roughness) {
            const auto& pbr = mat.pbr_metallic_roughness;

            // Albedo texture
            if (pbr.base_color_texture.texture && pbr.base_color_texture.texture->image) {
                cgltf_size imgIdx = static_cast<cgltf_size>(
                    pbr.base_color_texture.texture->image - data->images);
                auto it = textureMap.find(imgIdx);
                if (it != textureMap.end()) mp.albedoTexture = it->second;
            }

            // Metallic-roughness texture
            if (!mat.unlit && pbr.metallic_roughness_texture.texture && pbr.metallic_roughness_texture.texture->image) {
                cgltf_size imgIdx = static_cast<cgltf_size>(
                    pbr.metallic_roughness_texture.texture->image - data->images);
                auto it = textureMap.find(imgIdx);
                if (it != textureMap.end()) mp.metallicRoughnessTexture = it->second;
            }

        }

        // Normal texture
        if (!mat.unlit && mat.normal_texture.texture && mat.normal_texture.texture->image) {
            cgltf_size imgIdx = static_cast<cgltf_size>(
                mat.normal_texture.texture->image - data->images);
            auto it = textureMap.find(imgIdx);
            if (it != textureMap.end()) mp.normalTexture = it->second;
        }

        // Emissive (M7f)
        if (!mat.unlit && mat.emissive_texture.texture && mat.emissive_texture.texture->image) {
            cgltf_size imgIdx = static_cast<cgltf_size>(
                mat.emissive_texture.texture->image - data->images);
            auto it = textureMap.find(imgIdx);
            if (it != textureMap.end()) mp.emissiveTexture = it->second;
        }

        if (mat.has_clearcoat) {
            const cgltf_texture_view* views[3] = {
                &mat.clearcoat.clearcoat_texture,
                &mat.clearcoat.clearcoat_roughness_texture,
                &mat.clearcoat.clearcoat_normal_texture
            };
            TextureHandle* handles[3] = {
                &mp.clearcoatTexture,
                &mp.clearcoatRoughnessTexture,
                &mp.clearcoatNormalTexture
            };
            for (int slot = 0; slot < 3; ++slot) {
                if (!views[slot]->texture || !views[slot]->texture->image) continue;
                const cgltf_size imgIdx = static_cast<cgltf_size>(
                    views[slot]->texture->image - data->images);
                const auto it = textureMap.find(imgIdx);
                if (it != textureMap.end()) *handles[slot] = it->second;
            }
        }

        if (mat.has_transmission && mat.transmission.transmission_texture.texture
            && mat.transmission.transmission_texture.texture->image) {
            const cgltf_size imgIdx = static_cast<cgltf_size>(
                mat.transmission.transmission_texture.texture->image - data->images);
            const auto it = textureMap.find(imgIdx);
            if (it != textureMap.end()) mp.transmissionTexture = it->second;
        }
        if (mat.has_volume && mat.volume.thickness_texture.texture
            && mat.volume.thickness_texture.texture->image) {
            const cgltf_size imgIdx = static_cast<cgltf_size>(
                mat.volume.thickness_texture.texture->image - data->images);
            const auto it = textureMap.find(imgIdx);
            if (it != textureMap.end()) mp.thicknessTexture = it->second;
        }

        // P5a: Determine render layer from alpha mode
        RenderLayer rl = (mp.alphaMode == AlphaMode::Blend
                          || (mp.transmission && mp.transmissionFactor > 0.0f))
            ? RenderLayer::Transparent : RenderLayer::Opaque;
        materialRenderLayer[i] = rl;

        MaterialHandle mh = Renderer_CreateMaterial(mp);
        materialMap[i] = mh;
        outModel.materials.push_back(mh);

        const char* alphaModeStr = (mp.alphaMode == AlphaMode::Mask) ? "MASK" :
                                   (mp.alphaMode == AlphaMode::Blend) ? "BLEND" : "OPAQUE";
        fprintf(stdout, "[glTF] Material %zu: %s (baseColor=[%.2f,%.2f,%.2f], metal=%.2f, rough=%.2f, alpha=%s)\n",
                i, mat.name ? mat.name : "(unnamed)",
                mp.baseColor[0], mp.baseColor[1], mp.baseColor[2],
                mp.metallic, mp.roughness, alphaModeStr);
    }

    // Default material for primitives without one
    MaterialHandle defaultMat = INVALID_MATERIAL;

    // Process nodes to get world transforms, then extract meshes
    // First, build node world transforms via recursive traversal
    std::vector<float> nodeTransforms(data->nodes_count * 16);
    for (cgltf_size i = 0; i < data->nodes_count; i++) {
        mat4Identity(&nodeTransforms[i * 16]);
    }

    // Compute world transform for each node
    // Simple approach: iterate scenes → nodes, accumulate transforms
    for (cgltf_size s = 0; s < data->scenes_count; s++) {
        const cgltf_scene& scene = data->scenes[s];
        // Use a stack-based DFS with parent transform
        struct NodeEntry {
            const cgltf_node* node;
            float parentTransform[16];
        };
        std::vector<NodeEntry> stack;
        for (cgltf_size n = 0; n < scene.nodes_count; n++) {
            NodeEntry entry;
            entry.node = scene.nodes[n];
            mat4Identity(entry.parentTransform);
            stack.push_back(entry);
        }

        while (!stack.empty()) {
            NodeEntry entry = stack.back();
            stack.pop_back();

            const cgltf_node* node = entry.node;
            cgltf_size nodeIdx = static_cast<cgltf_size>(node - data->nodes);

            float localTransform[16];
            mat4FromCgltf(localTransform, node);

            float worldTransform[16];
            mat4Multiply(worldTransform, entry.parentTransform, localTransform);
            memcpy(&nodeTransforms[nodeIdx * 16], worldTransform, sizeof(float) * 16);

            // Push children
            for (cgltf_size c = 0; c < node->children_count; c++) {
                NodeEntry child;
                child.node = node->children[c];
                memcpy(child.parentTransform, worldTransform, sizeof(float) * 16);
                stack.push_back(child);
            }
        }
    }

    // Extract mesh primitives
    for (cgltf_size n = 0; n < data->nodes_count; n++) {
        const cgltf_node& node = data->nodes[n];
        if (!node.mesh) continue;

        const cgltf_mesh& mesh = *node.mesh;
        for (cgltf_size p = 0; p < mesh.primitives_count; p++) {
            const cgltf_primitive& prim = mesh.primitives[p];

            if (prim.type != cgltf_primitive_type_triangles) continue;
            if (!prim.indices) continue;

            // Find attributes
            const cgltf_accessor* posAccessor = nullptr;
            const cgltf_accessor* normAccessor = nullptr;
            const cgltf_accessor* uvAccessor = nullptr;
            const cgltf_accessor* tanAccessor = nullptr;

            for (cgltf_size a = 0; a < prim.attributes_count; a++) {
                if (prim.attributes[a].type == cgltf_attribute_type_position)
                    posAccessor = prim.attributes[a].data;
                else if (prim.attributes[a].type == cgltf_attribute_type_normal)
                    normAccessor = prim.attributes[a].data;
                else if (prim.attributes[a].type == cgltf_attribute_type_texcoord)
                    uvAccessor = prim.attributes[a].data;
                else if (prim.attributes[a].type == cgltf_attribute_type_tangent)
                    tanAccessor = prim.attributes[a].data;
            }

            if (!posAccessor) continue;

            cgltf_size vertCount = posAccessor->count;
            cgltf_size idxCount = prim.indices->count;

            // Read vertex data
            std::vector<float> positions(vertCount * 3);
            readAccessorFloats(posAccessor, positions.data(), vertCount * 3);

            std::vector<float> normals(vertCount * 3, 0.0f);
            if (normAccessor) {
                readAccessorFloats(normAccessor, normals.data(), vertCount * 3);
            } else {
                // Default up normals
                for (cgltf_size v = 0; v < vertCount; v++) {
                    normals[v * 3 + 1] = 1.0f;
                }
            }

            std::vector<float> uvs(vertCount * 2, 0.0f);
            if (uvAccessor) {
                readAccessorFloats(uvAccessor, uvs.data(), vertCount * 2);
            }

            // Tangents: xyzw where w is handedness
            std::vector<float> tangents(vertCount * 4, 0.0f);
            if (tanAccessor) {
                readAccessorFloats(tanAccessor, tangents.data(), vertCount * 4);
            } else {
                // Default tangent (+X, handedness +1)
                for (cgltf_size v = 0; v < vertCount; v++) {
                    tangents[v * 4 + 0] = 1.0f;
                    tangents[v * 4 + 3] = 1.0f;
                }
            }

            // Interleave into PBRVertex
            std::vector<PBRVertex> vertices(vertCount);
            for (cgltf_size v = 0; v < vertCount; v++) {
                vertices[v].pos[0] = positions[v * 3 + 0];
                vertices[v].pos[1] = positions[v * 3 + 1];
                vertices[v].pos[2] = positions[v * 3 + 2];
                vertices[v].normal[0] = normals[v * 3 + 0];
                vertices[v].normal[1] = normals[v * 3 + 1];
                vertices[v].normal[2] = normals[v * 3 + 2];
                vertices[v].texCoord[0] = uvs[v * 2 + 0];
                vertices[v].texCoord[1] = uvs[v * 2 + 1];
                vertices[v].tangent[0] = tangents[v * 4 + 0];
                vertices[v].tangent[1] = tangents[v * 4 + 1];
                vertices[v].tangent[2] = tangents[v * 4 + 2];
                vertices[v].tangent[3] = tangents[v * 4 + 3];
            }

            // Read indices
            std::vector<uint16_t> indices;
            readAccessorIndices(prim.indices, indices);

            // Create GPU buffers
            BufferHandle vb = Renderer_CreateBuffer(BufferType::Vertex,
                static_cast<uint32_t>(vertices.size() * sizeof(PBRVertex)),
                vertices.data());
            BufferHandle ib = Renderer_CreateBuffer(BufferType::Index,
                static_cast<uint32_t>(indices.size() * sizeof(uint16_t)),
                indices.data());

            outModel.buffers.push_back(vb);
            outModel.buffers.push_back(ib);

            // Resolve material
            MaterialHandle matHandle = INVALID_MATERIAL;
            RenderLayer meshRenderLayer = RenderLayer::Opaque;
            if (prim.material) {
                cgltf_size matIdx = static_cast<cgltf_size>(prim.material - data->materials);
                auto it = materialMap.find(matIdx);
                if (it != materialMap.end()) matHandle = it->second;
                // P5a: Get render layer from material's alpha mode
                auto rlIt = materialRenderLayer.find(matIdx);
                if (rlIt != materialRenderLayer.end()) meshRenderLayer = rlIt->second;
            }
            if (matHandle == INVALID_MATERIAL) {
                if (defaultMat == INVALID_MATERIAL) {
                    MaterialParams defParams = gltfDefaultMaterialParams();
                    defaultMat = Renderer_CreateMaterial(defParams);
                    outModel.materials.push_back(defaultMat);
                }
                matHandle = defaultMat;
            }

            LoadedMesh lm;
            lm.vertexBuffer = vb;
            lm.indexBuffer = ib;
            lm.indexCount = static_cast<uint32_t>(idxCount);
            lm.material = matHandle;
            memcpy(lm.modelMatrix, &nodeTransforms[n * 16], sizeof(float) * 16);
            lm.renderLayer = meshRenderLayer;
            outModel.meshes.push_back(lm);

            fprintf(stdout, "[glTF] Mesh '%s' prim %zu: %zu verts, %zu indices\n",
                    mesh.name ? mesh.name : "(unnamed)", p, vertCount, idxCount);
        }
    }

    outModel.name = path;
    cgltf_free(data);

    fprintf(stdout, "[glTF] Loaded: %zu meshes, %zu materials, %zu textures\n",
            outModel.meshes.size(), outModel.materials.size(), outModel.textures.size());
    return !outModel.meshes.empty();
}

void unloadModel(LoadedModel& model) {
    for (auto mh : model.materials) {
        Renderer_DestroyMaterial(mh);
    }
    for (auto th : model.textures) {
        Renderer_DestroyTexture(th);
    }
    for (auto bh : model.buffers) {
        Renderer_DestroyBuffer(bh);
    }
    model.meshes.clear();
    model.materials.clear();
    model.textures.clear();
    model.buffers.clear();
}
