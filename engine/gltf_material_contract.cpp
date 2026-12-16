#include "gltf_material_contract.h"
#include "khr_texture_transform.h"
#include "pbr_sampler_policy.h"

#include <cmath>
#include <cstring>
#include <cfloat>

namespace {

bool finite(float value) noexcept {
    return std::isfinite(value);
}

bool unit(float value) noexcept {
    return finite(value) && value >= 0.0f && value <= 1.0f;
}

bool requiredExtensionSupported(const char* name) noexcept {
    return name != nullptr
        && (std::strcmp(name, "KHR_texture_transform") == 0
            || std::strcmp(name, "KHR_materials_emissive_strength") == 0
            || std::strcmp(name, "KHR_materials_unlit") == 0
            || std::strcmp(name, "KHR_materials_clearcoat") == 0
            || std::strcmp(name, "KHR_materials_transmission") == 0
            || std::strcmp(name, "KHR_materials_volume") == 0
            || std::strcmp(name, "KHR_materials_ior") == 0);
}

bool extensionDeclared(const cgltf_data* data, const char* name) noexcept {
    if (!data || !name) return false;
    for (cgltf_size i = 0; i < data->extensions_used_count; ++i) {
        if (data->extensions_used[i]
            && std::strcmp(data->extensions_used[i], name) == 0) return true;
    }
    return false;
}

bool fail(const char** reason, const char* label) noexcept {
    if (reason) *reason = label;
    return false;
}

bool transformFinite(const cgltf_texture_view& view) noexcept {
    if (!view.has_transform) return true;
    return finite(view.transform.offset[0])
        && finite(view.transform.offset[1])
        && finite(view.transform.rotation)
        && finite(view.transform.scale[0])
        && finite(view.transform.scale[1])
        && (!view.transform.has_texcoord || view.transform.texcoord >= 0);
}

void effectiveTransform(const cgltf_texture_view& view,
                        float out[5]) noexcept {
    out[0] = view.has_transform ? view.transform.offset[0] : 0.0f;
    out[1] = view.has_transform ? view.transform.offset[1] : 0.0f;
    out[2] = view.has_transform ? view.transform.rotation : 0.0f;
    out[3] = view.has_transform ? view.transform.scale[0] : 1.0f;
    out[4] = view.has_transform ? view.transform.scale[1] : 1.0f;
}

bool transformIdentity(const cgltf_texture_view& view) noexcept {
    float value[5];
    effectiveTransform(view, value);
    return value[0] == 0.0f && value[1] == 0.0f && value[2] == 0.0f
        && value[3] == 1.0f && value[4] == 1.0f;
}

bool effectiveSampler(const cgltf_texture_view& view,
                      PbrSamplerState& state) noexcept {
    state = PBR_SAMPLER_DEFAULT;
    if (!view.texture || !view.texture->sampler) return true;
    const cgltf_sampler& sampler = *view.texture->sampler;
    if (sampler.mag_filter != cgltf_filter_type_undefined)
        state.magFilter = static_cast<uint32_t>(sampler.mag_filter);
    if (sampler.min_filter != cgltf_filter_type_undefined)
        state.minFilter = static_cast<uint32_t>(sampler.min_filter);
    state.wrapS = static_cast<uint32_t>(sampler.wrap_s);
    state.wrapT = static_cast<uint32_t>(sampler.wrap_t);
    uint8_t ignored = 0;
    return pbrSamplerEncode(state, ignored);
}

bool textureStatesCoherent(const cgltf_texture_view& a,
                           const cgltf_texture_view& b) noexcept {
    if (!b.is_present) return true;
    if (!a.is_present || a.texture != b.texture) return false;
    float ax[5], bx[5];
    effectiveTransform(a, ax);
    effectiveTransform(b, bx);
    for (int i = 0; i < 5; ++i)
        if (ax[i] != bx[i]) return false;
    PbrSamplerState as{}, bs{};
    return effectiveSampler(a, as) && effectiveSampler(b, bs)
        && pbrSamplerStateEqual(as, bs);
}

void mapTextureState(const cgltf_texture_view& view, int slot,
                     MaterialParams& params) noexcept {
    PbrSamplerState sampler{};
    uint8_t code = 0;
    if (effectiveSampler(view, sampler))
        pbrSamplerEncode(sampler, code);
    params.samplerCodes[slot] = code;
    if (!view.has_transform || transformIdentity(view)) return;
    float raw[5], centered[5];
    effectiveTransform(view, raw);
    khrToCenterOrderedXform(raw, centered, KhrTextureUVBasis::DirectGltf);
    params.uvTransform[slot].offset[0] = centered[0];
    params.uvTransform[slot].offset[1] = centered[1];
    params.uvTransform[slot].scale[0] = centered[2];
    params.uvTransform[slot].scale[1] = centered[3];
    params.uvTransform[slot].rotation = centered[4];
    params.uvTransformIsKHR[slot] = true;
}

void mapClearcoatTextureState(const cgltf_texture_view& view, int slot,
                              MaterialParams& params) noexcept {
    PbrSamplerState sampler{};
    uint8_t code = 0;
    if (effectiveSampler(view, sampler)) pbrSamplerEncode(sampler, code);
    params.clearcoatSamplerCodes[slot] = code;
    if (!view.has_transform || transformIdentity(view)) return;
    float raw[5], centered[5];
    effectiveTransform(view, raw);
    khrToCenterOrderedXform(raw, centered, KhrTextureUVBasis::DirectGltf);
    params.clearcoatUvTransform[slot].offset[0] = centered[0];
    params.clearcoatUvTransform[slot].offset[1] = centered[1];
    params.clearcoatUvTransform[slot].scale[0] = centered[2];
    params.clearcoatUvTransform[slot].scale[1] = centered[3];
    params.clearcoatUvTransform[slot].rotation = centered[4];
    params.clearcoatUvTransformIsKHR[slot] = true;
}

void mapTransmissionTextureState(const cgltf_texture_view& view, bool thickness,
                                 MaterialParams& params) noexcept {
    PbrSamplerState sampler{};
    uint8_t code = 0;
    if (effectiveSampler(view, sampler)) pbrSamplerEncode(sampler, code);
    TextureTransform& target = thickness ? params.thicknessUvTransform
                                         : params.transmissionUvTransform;
    (thickness ? params.thicknessSamplerCode
               : params.transmissionSamplerCode) = code;
    if (!view.has_transform || transformIdentity(view)) return;
    float raw[5], centered[5];
    effectiveTransform(view, raw);
    khrToCenterOrderedXform(raw, centered, KhrTextureUVBasis::DirectGltf);
    target.offset[0] = centered[0]; target.offset[1] = centered[1];
    target.scale[0] = centered[2]; target.scale[1] = centered[3];
    target.rotation = centered[4];
    (thickness ? params.thicknessUvTransformIsKHR
               : params.transmissionUvTransformIsKHR) = true;
}

bool textureViewValid(const cgltf_texture_view& view,
                      const char** reason) noexcept {
    if (!view.is_present) return true;
    if (!view.has_index || !view.texture)
        return fail(reason, "texture_index");
    PbrSamplerState sampler{};
    if (!effectiveSampler(view, sampler))
        return fail(reason, "texture_sampler");
    const int effectiveTexcoord = view.has_transform
        && view.transform.has_texcoord
        ? view.transform.texcoord
        : (view.has_texcoord ? view.texcoord : 0);
    if (effectiveTexcoord != 0)
        return fail(reason, "unsupported_texcoord");
    return true;
}

} // namespace

bool gltfMaterialContractValid(const cgltf_data* data,
                               const char** reason) noexcept {
    if (reason) *reason = nullptr;
    if (!data) return fail(reason, "null_document");

    for (cgltf_size i = 0; i < data->extensions_required_count; ++i) {
        if (!requiredExtensionSupported(data->extensions_required[i]))
            return fail(reason, "unsupported_required_extension");
        if (!extensionDeclared(data, data->extensions_required[i]))
            return fail(reason, "required_extension_not_used");
    }

    for (cgltf_size i = 0; i < data->materials_count; ++i) {
        const cgltf_material& material = data->materials[i];
        if (material.unlit
            && !extensionDeclared(data, "KHR_materials_unlit")) {
            return fail(reason, "unlit_not_declared");
        }
        if (material.has_clearcoat
            && !extensionDeclared(data, "KHR_materials_clearcoat")) {
            return fail(reason, "clearcoat_not_declared");
        }
        if (material.has_clearcoat
            && (material.unlit || material.has_pbr_specular_glossiness)) {
            return fail(reason, "clearcoat_incompatible_extension");
        }
        if (material.has_transmission
            && !extensionDeclared(data, "KHR_materials_transmission"))
            return fail(reason, "transmission_not_declared");
        if (material.has_volume
            && !extensionDeclared(data, "KHR_materials_volume"))
            return fail(reason, "volume_not_declared");
        if (material.has_ior
            && !extensionDeclared(data, "KHR_materials_ior"))
            return fail(reason, "ior_not_declared");
        if (material.has_volume && !material.has_transmission)
            return fail(reason, "volume_requires_transmission");
        if (material.has_ior
            && (material.unlit || material.has_pbr_specular_glossiness))
            return fail(reason, "ior_incompatible_extension");
        if (material.has_transmission
            && (material.unlit || material.has_pbr_specular_glossiness))
            return fail(reason, "transmission_incompatible_extension");
        const cgltf_pbr_metallic_roughness& pbr =
            material.pbr_metallic_roughness;
        for (float value : pbr.base_color_factor) {
            if (!unit(value)) return fail(reason, "base_color_factor");
        }
        if (!unit(pbr.metallic_factor))
            return fail(reason, "metallic_factor");
        if (!unit(pbr.roughness_factor))
            return fail(reason, "roughness_factor");
        const float emissiveStrength = material.has_emissive_strength
            ? material.emissive_strength.emissive_strength : 1.0f;
        if (!finite(emissiveStrength) || emissiveStrength < 0.0f) {
            return fail(reason, "emissive_strength");
        }
        for (float value : material.emissive_factor) {
            if (!unit(value)) return fail(reason, "emissive_factor");
            if (!finite(value * emissiveStrength))
                return fail(reason, "emissive_product");
        }
        if (material.has_alpha_cutoff && !material.has_alpha_mode)
            return fail(reason, "orphan_alpha_cutoff");
        if (material.alpha_mode >= cgltf_alpha_mode_max_enum)
            return fail(reason, "alpha_mode");
        if (!finite(material.alpha_cutoff) || material.alpha_cutoff < 0.0f)
            return fail(reason, "alpha_cutoff");
        if (!finite(material.normal_texture.scale))
            return fail(reason, "normal_scale");
        if (!unit(material.occlusion_texture.scale))
            return fail(reason, "occlusion_strength");
        if (material.has_clearcoat) {
            if (!unit(material.clearcoat.clearcoat_factor))
                return fail(reason, "clearcoat_factor");
            if (!unit(material.clearcoat.clearcoat_roughness_factor))
                return fail(reason, "clearcoat_roughness_factor");
            if (!finite(material.clearcoat.clearcoat_normal_texture.scale))
                return fail(reason, "clearcoat_normal_scale");
        }
        if (material.has_transmission
            && !unit(material.transmission.transmission_factor))
            return fail(reason, "transmission_factor");
        if (material.has_volume) {
            if (!finite(material.volume.thickness_factor)
                || material.volume.thickness_factor < 0.0f)
                return fail(reason, "thickness_factor");
            if (!finite(material.volume.attenuation_distance)
                || material.volume.attenuation_distance <= 0.0f)
                return fail(reason, "attenuation_distance");
            for (float value : material.volume.attenuation_color)
                if (!unit(value)) return fail(reason, "attenuation_color");
        }
        if (material.has_ior
            && (!finite(material.ior.ior)
                || (material.ior.ior != 0.0f && material.ior.ior < 1.0f)))
            return fail(reason, "ior");
        if (!textureViewValid(pbr.base_color_texture, reason)
            || !textureViewValid(pbr.metallic_roughness_texture, reason)
            || !textureViewValid(material.normal_texture, reason)
            || !textureViewValid(material.occlusion_texture, reason)
            || !textureViewValid(material.emissive_texture, reason)
            || !textureViewValid(material.clearcoat.clearcoat_texture, reason)
            || !textureViewValid(material.clearcoat.clearcoat_roughness_texture, reason)
            || !textureViewValid(material.clearcoat.clearcoat_normal_texture, reason)) {
            return false;
        }
        if (!textureViewValid(material.transmission.transmission_texture, reason)
            || !textureViewValid(material.volume.thickness_texture, reason)) return false;
        if (!transformFinite(pbr.base_color_texture)
            || !transformFinite(pbr.metallic_roughness_texture)
            || !transformFinite(material.normal_texture)
            || !transformFinite(material.occlusion_texture)
            || !transformFinite(material.emissive_texture)
            || !transformFinite(material.clearcoat.clearcoat_texture)
            || !transformFinite(material.clearcoat.clearcoat_roughness_texture)
            || !transformFinite(material.clearcoat.clearcoat_normal_texture)) {
            return fail(reason, "texture_transform");
        }
        if (!transformFinite(material.transmission.transmission_texture)
            || !transformFinite(material.volume.thickness_texture))
            return fail(reason, "texture_transform");
        if (!textureStatesCoherent(pbr.metallic_roughness_texture,
                                   material.occlusion_texture)) {
            return fail(reason, "metallic_occlusion_state");
        }
    }
    return true;
}

MaterialParams gltfMaterialParamsFromCGLTF(
        const cgltf_material& material) noexcept {
    const cgltf_pbr_metallic_roughness& pbr =
        material.pbr_metallic_roughness;
    MaterialParams params;
    for (int i = 0; i < 4; ++i)
        params.baseColor[i] = pbr.base_color_factor[i];
    params.metallic = pbr.metallic_factor;
    params.roughness = pbr.roughness_factor;
    const float emissiveStrength = material.has_emissive_strength
        ? material.emissive_strength.emissive_strength : 1.0f;
    for (int i = 0; i < 3; ++i)
        params.emissiveFactor[i] = material.emissive_factor[i]
            * emissiveStrength;
    params.alphaMode =
        material.alpha_mode == cgltf_alpha_mode_mask ? AlphaMode::Mask :
        material.alpha_mode == cgltf_alpha_mode_blend ? AlphaMode::Blend :
        AlphaMode::Opaque;
    params.alphaCutoff = material.alpha_cutoff;
    params.doubleSided = material.double_sided != 0;
    params.isPBR = true;
    if (material.unlit) {
        params.fullbright = true;
        params.metallic = 0.0f;
        params.roughness = 1.0f;
        params.normalScale = 1.0f;
        params.occlusionStrength = 1.0f;
        params.hasOcclusionTexture = false;
        for (int i = 0; i < 3; ++i) params.emissiveFactor[i] = 1.0f;
        mapTextureState(pbr.base_color_texture, 0, params);
        return params;
    }
    params.clearcoat = material.has_clearcoat != 0;
    if (params.clearcoat) {
        params.clearcoatFactor = material.clearcoat.clearcoat_factor;
        params.clearcoatRoughness = material.clearcoat.clearcoat_roughness_factor;
        params.clearcoatNormalScale = material.clearcoat.clearcoat_normal_texture.texture
            ? material.clearcoat.clearcoat_normal_texture.scale : 1.0f;
        params.hasClearcoatTexture =
            material.clearcoat.clearcoat_texture.texture != nullptr;
        params.hasClearcoatRoughnessTexture =
            material.clearcoat.clearcoat_roughness_texture.texture != nullptr;
        params.hasClearcoatNormalTexture =
            material.clearcoat.clearcoat_normal_texture.texture != nullptr;
        mapClearcoatTextureState(material.clearcoat.clearcoat_texture, 0, params);
        mapClearcoatTextureState(material.clearcoat.clearcoat_roughness_texture, 1, params);
        mapClearcoatTextureState(material.clearcoat.clearcoat_normal_texture, 2, params);
    }
    params.transmission = material.has_transmission != 0;
    params.transmissionFactor = params.transmission
        ? material.transmission.transmission_factor : 0.0f;
    params.hasTransmissionTexture = params.transmission
        && material.transmission.transmission_texture.texture != nullptr;
    params.transmissionTexture = INVALID_TEXTURE;
    if (params.transmission)
        mapTransmissionTextureState(material.transmission.transmission_texture,
                                    false, params);
    params.volume = material.has_volume != 0;
    params.thicknessFactor = params.volume ? material.volume.thickness_factor : 0.0f;
    params.attenuationDistance = params.volume
        && material.volume.attenuation_distance < FLT_MAX
        ? material.volume.attenuation_distance : INFINITY;
    for (int i = 0; i < 3; ++i)
        params.attenuationColor[i] = params.volume
            ? material.volume.attenuation_color[i] : 1.0f;
    params.ior = material.has_ior ? material.ior.ior : 1.5f;
    params.hasThicknessTexture = params.volume
        && material.volume.thickness_texture.texture != nullptr;
    params.thicknessTexture = INVALID_TEXTURE;
    if (params.volume)
        mapTransmissionTextureState(material.volume.thickness_texture, true, params);
    params.normalScale = material.normal_texture.texture
        ? material.normal_texture.scale : 1.0f;
    params.occlusionStrength = material.occlusion_texture.texture
        ? material.occlusion_texture.scale : 1.0f;
    params.hasOcclusionTexture = material.occlusion_texture.texture != nullptr;
    mapTextureState(pbr.base_color_texture, 0, params);
    mapTextureState(material.normal_texture, 1, params);
    mapTextureState(pbr.metallic_roughness_texture, 2, params);
    mapTextureState(material.emissive_texture, 3, params);
    return params;
}

MaterialParams gltfDefaultMaterialParams() noexcept {
    MaterialParams params;
    params.metallic = 1.0f;
    params.roughness = 1.0f;
    params.isPBR = true;
    return params;
}
