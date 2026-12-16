#include "../pbr_material_core.h"
#include "../pbr_sampler_policy.h"
#include "../khr_texture_transform.h"
#include "../renderer_c_api.h"
#include "../renderer_types.h"
#include "../uv_transform_matrix.h"

#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <string>

static int gChecks = 0;
static int gFails = 0;

static void check(bool condition, const char* name) {
    ++gChecks;
    if (!condition) {
        ++gFails;
        std::fprintf(stderr, "[FAIL] %s\n", name);
    }
}

static bool close(float a, float b, float epsilon = 1.0e-6f) {
    return std::fabs(a - b) <= epsilon;
}

static std::string readFile(const char* path) {
    std::ifstream in(path, std::ios::binary);
    std::string text{std::istreambuf_iterator<char>(in),
                     std::istreambuf_iterator<char>()};
    // Source-pattern assertions are line-ending agnostic.  Windows worktrees
    // may contain CRLF even when the committed blob and CI checkout use LF.
    std::string normalized;
    normalized.reserve(text.size());
    for (char ch : text) {
        if (ch != '\r') normalized.push_back(ch);
    }
    return normalized;
}

static bool contains(const std::string& text, const char* needle) {
    return text.find(needle) != std::string::npos;
}

static void fillUuid(uint8_t uuid[16], uint8_t first) {
    for (int i = 0; i < 16; ++i) uuid[i] = static_cast<uint8_t>(first + i);
}

int main() {
    check(sizeof(MaterialParams) == sizeof(MaterialParams_C)
          && sizeof(MaterialParams) == 392,
          "MaterialParams C/Haskell ABI size is 392 after clearcoat/transmission append");
    check(offsetof(MaterialParams, normalScale) == 164
          && offsetof(MaterialParams, occlusionStrength) == 168
          && offsetof(MaterialParams, hasOcclusionTexture) == 172
          && offsetof(MaterialParams, uvTransformIsKHR) == 173
          && offsetof(MaterialParams, samplerCodes) == 177,
          "appended PBR scalar offsets are stable");
    check(sizeof(PbrCoreMaterial) == 460
          && offsetof(PbrCoreMaterial, alphaCutoff) == 216
          && offsetof(PbrCoreMaterial, doubleSided) == 220
          && offsetof(PbrCoreMaterial, samplerCodes) == 221
          && offsetof(PbrCoreMaterial, clearcoatTex) == 227
          && offsetof(PbrCoreMaterial, transmissionTextureTransformMask) == 456,
          "core sampler prefix and clearcoat/transmission append layout are stable");
    MaterialParams cullMaterial{};
    cullMaterial.isPBR = true;
    cullMaterial.doubleSided = false;
    check(materialUsesPbrBackfaceCull(cullMaterial, true)
          && !materialUsesPbrBackfaceCull(cullMaterial, false),
          "PBR single-sided cull requires explicit arm");
    cullMaterial.doubleSided = true;
    check(!materialUsesPbrBackfaceCull(cullMaterial, true),
          "PBR double-sided stays no-cull");
    cullMaterial.isPBR = false;
    cullMaterial.doubleSided = false;
    check(!materialUsesPbrBackfaceCull(cullMaterial, true),
          "legacy stays no-cull under PBR arm");

    PbrCoreMaterial material{};
    fillUuid(material.normalTex, 0x10);
    fillUuid(material.metallicRoughnessTex, 0x30);
    std::memcpy(material.occlusionTex, material.metallicRoughnessTex, 16);
    fillUuid(material.emissiveTex, 0x50);
    material.baseColorFactor[0] = 0.2f;
    material.baseColorFactor[1] = 0.4f;
    material.baseColorFactor[2] = 0.6f;
    material.baseColorFactor[3] = 0.8f;
    material.metallicFactor = 0.25f;
    material.roughnessFactor = 0.75f;
    material.normalScale = 0.5f;
    material.occlusionStrength = 0.5f;
    material.emissiveFactor[0] = 0.8f;
    material.emissiveFactor[1] = 0.4f;
    material.emissiveFactor[2] = 0.2f;
    material.alphaMode = 0;
    material.alphaCutoff = 0.37f;
    material.doubleSided = 1;
    for (int slot = 0; slot < 5; ++slot) {
        material.textureTransforms[slot][3] = 1.0f;
        material.textureTransforms[slot][4] = 1.0f;
    }
    const float combinedXform[5] = {0.17f, -0.23f, 0.37f, 1.7f, 0.6f};
    std::memcpy(material.textureTransforms[PBR_TEX_BASE], combinedXform,
                sizeof(combinedXform));
    const float packedXform[5] = {0.0f, 0.0f, 0.0f, 2.0f, 0.5f};
    std::memcpy(material.textureTransforms[PBR_TEX_METALLIC_ROUGHNESS],
                packedXform, sizeof(packedXform));
    std::memcpy(material.textureTransforms[PBR_TEX_OCCLUSION],
                packedXform, sizeof(packedXform));
    material.textureTransformMask =
        (1u << PBR_TEX_BASE) | (1u << PBR_TEX_METALLIC_ROUGHNESS)
        | (1u << PBR_TEX_OCCLUSION);
    material.samplerCodes[PBR_TEX_BASE] = 1;
    material.samplerCodes[PBR_TEX_NORMAL] = 2;
    material.samplerCodes[PBR_TEX_METALLIC_ROUGHNESS] = 3;
    material.samplerCodes[PBR_TEX_OCCLUSION] = 3;
    material.samplerCodes[PBR_TEX_EMISSIVE] = 4;

    check(pbrCoreShaderSamplerCode(material, 0) == 1
          && pbrCoreShaderSamplerCode(material, 1) == 2
          && pbrCoreShaderSamplerCode(material, 2) == 3
          && pbrCoreShaderSamplerCode(material, 3) == 4,
          "five semantic sampler slots map to four shader slots exactly");

    check(pbrCoreReferencesCoherent(material), "packed MR/occlusion coherent");
    check(pbrCoreEligible(&material, true, false, true, true, true, true),
          "eligible resident opaque channel set");
    check(!pbrCoreEligible(nullptr, true, false, true, true, true, true),
          "table miss rejects");
    check(!pbrCoreEligible(&material, false, false, true, true, true, true),
          "override/TE rejects");
    check(!pbrCoreEligible(&material, true, true, true, true, true, true),
          "soft alpha rejects");
    check(!pbrCoreEligible(&material, true, false, false, true, true, true),
          "missing base rejects");
    check(!pbrCoreEligible(&material, true, false, true, false, true, true),
          "missing normal rejects");
    check(!pbrCoreEligible(&material, true, false, true, true, false, true),
          "missing packed MR/occlusion rejects");
    check(!pbrCoreEligible(&material, true, false, true, true, true, false),
          "missing emissive rejects");
    material.alphaMode = 1;
    check(pbrCoreEligible(&material, true, false, true, true, true, true)
          && pbrCoreRenderLayer(material) == 1,
          "BLEND eligible and routes transparent");
    material.alphaMode = 2;
    check(pbrCoreEligible(&material, true, false, true, true, true, true)
          && pbrCoreRenderLayer(material) == 0,
          "MASK eligible and routes opaque-discard");
    check(!pbrCoreAlphaSurvives(material, 0.36f)
          && pbrCoreAlphaSurvives(material, 0.37f)
          && pbrCoreAlphaSurvives(material, 0.38f),
          "MASK strict cutoff: below discards, equal and above survive");
    check(pbrCoreRenderLayer(material) != 1,
          "NEGCTL MASK-as-BLEND layer swap breaks oracle");
    check(pbrCoreAlphaSurvives(material, material.alphaCutoff),
          "NEGCTL inclusive cutoff discard breaks equality oracle");
    material.alphaMode = 3;
    check(!pbrCoreEligible(&material, true, false, true, true, true, true),
          "invalid alpha mode rejects");
    material.alphaMode = 0;
    material.alphaCutoff = -0.01f;
    check(!pbrCoreEligible(&material, true, false, true, true, true, true),
          "out-of-range alpha cutoff rejects");
    material.alphaCutoff = 0.37f;
    material.doubleSided = 2;
    check(!pbrCoreEligible(&material, true, false, true, true, true, true),
          "non-boolean double-sided flag rejects");
    material.doubleSided = 1;

    PbrCoreMaterial distinctOcclusion = material;
    distinctOcclusion.occlusionTex[0] ^= 0x7f;
    check(!pbrCoreReferencesCoherent(distinctOcclusion),
          "distinct occlusion reference rejects instead of aliasing");
    check(!pbrCoreEligible(&distinctOcclusion, true, false, true, true, true, true),
          "distinct occlusion cannot become eligible");
    PbrCoreMaterial distinctOcclusionXform = material;
    distinctOcclusionXform.textureTransforms[PBR_TEX_OCCLUSION][0] = 0.25f;
    check(!pbrCoreReferencesCoherent(distinctOcclusionXform),
          "distinct packed occlusion transform rejects instead of aliasing");
    PbrCoreMaterial distinctOcclusionSampler = material;
    distinctOcclusionSampler.samplerCodes[PBR_TEX_OCCLUSION] = 5;
    check(!pbrCoreReferencesCoherent(distinctOcclusionSampler),
          "distinct packed occlusion sampler rejects instead of aliasing");
    check(!pbrCoreEligible(&distinctOcclusionSampler, true, false,
                           true, true, true, true),
          "packed sampler mismatch cannot become eligible");

    float centered[5];
    khrToCenterOrderedXform(combinedXform, centered,
                            KhrTextureUVBasis::ReflectedV);
    const float uv[2] = {0.23f, 0.71f};
    const float d[2] = {uv[0] - 0.5f, uv[1] - 0.5f};
    const float sr = std::sin(centered[4]), cr = std::cos(centered[4]);
    const float scaled[2] = {d[0] * centered[2], d[1] * centered[3]};
    const float exactShader[2] = {
        cr * scaled[0] - sr * scaled[1] + 0.5f + centered[0],
        sr * scaled[0] + cr * scaled[1] + 0.5f + centered[1]
    };
    const float theta = combinedXform[2];
    const float st = std::sin(theta), ct = std::cos(theta);
    const float gltfUv[2] = {uv[0], 1.0f - uv[1]};
    const float expectedUv[2] = {
        combinedXform[0] + ct * combinedXform[3] * gltfUv[0]
            - st * combinedXform[4] * gltfUv[1],
        1.0f - (combinedXform[1] + st * combinedXform[3] * gltfUv[0]
            + ct * combinedXform[4] * gltfUv[1])
    };
    check(close(exactShader[0], expectedUv[0])
          && close(exactShader[1], expectedUv[1]),
          "combined rotated non-uniform KHR transform is exact");
    const float wrongOrder[2] = {
        centered[2] * (cr * d[0] - sr * d[1]) + 0.5f + centered[0],
        centered[3] * (sr * d[0] + cr * d[1]) + 0.5f + centered[1]
    };
    check(!close(wrongOrder[0], expectedUv[0], 1.0e-4f)
          || !close(wrongOrder[1], expectedUv[1], 1.0e-4f),
          "NEGCTL rotate-before-scale breaks asymmetric KHR oracle");

    float khrMatrix[4];
    float legacyMatrix[4];
    packUvTransformMatrix(centered[2], centered[3], centered[4], true,
                          khrMatrix);
    packUvTransformMatrix(centered[2], centered[3], centered[4], false,
                          legacyMatrix);
    const float packedExact[2] = {
        khrMatrix[0] * d[0] + khrMatrix[1] * d[1] + 0.5f + centered[0],
        khrMatrix[2] * d[0] + khrMatrix[3] * d[1] + 0.5f + centered[1]
    };
    const float packedLegacy[2] = {
        legacyMatrix[0] * d[0] + legacyMatrix[1] * d[1] + 0.5f + centered[0],
        legacyMatrix[2] * d[0] + legacyMatrix[3] * d[1] + 0.5f + centered[1]
    };
    check(close(packedExact[0], exactShader[0])
          && close(packedExact[1], exactShader[1]),
          "production KHR matrix pack matches exact asymmetric oracle");
    check(close(packedLegacy[0], wrongOrder[0])
          && close(packedLegacy[1], wrongOrder[1]),
          "production legacy matrix pack preserves historical order");

    const PbrCoreResolvedChannels resolved =
        pbrCoreResolveChannels(material, 71, 72, 73);
    check(resolved.normalHandle == 71
          && resolved.metallicRoughnessHandle == 72
          && resolved.emissiveHandle == 73
          && resolved.hasNormalTexture
          && resolved.hasMetallicRoughnessTexture
          && resolved.hasOcclusionTexture
          && resolved.hasEmissiveTexture,
          "resident handles and semantic-presence flags bind exactly");
    check(close(resolved.normalScale, 0.5f)
          && close(resolved.occlusionStrength, 0.5f)
          && close(resolved.emissiveFactor[0], 0.8f)
          && close(resolved.emissiveFactor[1], 0.4f)
          && close(resolved.emissiveFactor[2], 0.2f),
          "normal/occlusion/emissive uniforms bind exactly");

    const float baseSample[4] = {0.5f, 0.25f, 1.0f, 0.5f};
    const float mrSample[4] = {0.3f, 0.4f, 0.8f, 1.0f};
    const float normalSample[3] = {0.75f, 0.25f, 1.0f};
    const float emissiveLinear[3] = {0.25f, 0.5f, 0.75f};
    const PbrCoreShaderResult got = pbrCoreCompose(
        material, baseSample, mrSample, normalSample, emissiveLinear,
        true, true, true, true);
    check(close(got.baseColor[0], 0.1f) && close(got.baseColor[1], 0.1f)
          && close(got.baseColor[2], 0.6f) && close(got.baseColor[3], 0.4f),
          "base sample multiplied once by factor");
    check(close(got.metallic, 0.2f), "MR B is metallic");
    check(close(got.roughness, 0.3f), "MR G is roughness");
    check(close(got.tangentNormal[0], 0.23570226f)
          && close(got.tangentNormal[1], -0.23570226f)
          && close(got.tangentNormal[2], 0.94280904f),
          "normal XY scale then normalization");
    const float flatNormal[3] = {0.5f, 0.5f, 1.0f};
    const float flatScales[4] = {0.0f, 0.5f, 1.0f, 2.0f};
    bool flatScalesPass = true;
    for (float scale : flatScales) {
        PbrCoreMaterial scaled = material;
        scaled.normalScale = scale;
        const PbrCoreShaderResult flat = pbrCoreCompose(
            scaled, baseSample, mrSample, flatNormal, emissiveLinear,
            true, true, true, true);
        flatScalesPass = flatScalesPass
            && close(flat.tangentNormal[0], 0.0f)
            && close(flat.tangentNormal[1], 0.0f)
            && close(flat.tangentNormal[2], 1.0f);
    }
    check(flatScalesPass, "flat normal remains flat at scales 0/0.5/1/2");
    check(close(got.occlusion, 0.65f), "occlusion strength formula");
    check(close(got.emissive[0], 0.2f) && close(got.emissive[1], 0.2f)
          && close(got.emissive[2], 0.15f),
          "linear emissive sample multiplied by factor");
    check(close(got.materialFlag, 0.5f), "PBR lighting flag selected");

    PbrCoreMaterial noOptional = material;
    std::memset(noOptional.normalTex, 0, 16);
    std::memset(noOptional.metallicRoughnessTex, 0, 16);
    std::memset(noOptional.occlusionTex, 0, 16);
    std::memset(noOptional.emissiveTex, 0, 16);
    check(pbrCoreEligible(&noOptional, true, false, true, false, false, false),
          "absent optional textures need no residency");
    const PbrCoreResolvedChannels resolvedDefaults =
        pbrCoreResolveChannels(noOptional, 0, 0, 0);
    check(!resolvedDefaults.hasNormalTexture
          && !resolvedDefaults.hasMetallicRoughnessTexture
          && !resolvedDefaults.hasOcclusionTexture
          && !resolvedDefaults.hasEmissiveTexture,
          "absent channel flags remain absent at shader binding");
    const PbrCoreShaderResult defaults = pbrCoreCompose(
        noOptional, baseSample, mrSample, normalSample, emissiveLinear,
        false, false, false, false);
    check(close(defaults.metallic, 0.25f) && close(defaults.roughness, 0.75f),
          "absent MR uses neutral sample");
    check(close(defaults.tangentNormal[0], 0.0f)
          && close(defaults.tangentNormal[1], 0.0f)
          && close(defaults.tangentNormal[2], 1.0f),
          "absent normal uses geometric tangent normal");
    check(close(defaults.occlusion, 1.0f),
          "MR R cannot leak when occlusion is absent");
    check(close(defaults.emissive[0], material.emissiveFactor[0])
          && close(defaults.emissive[1], material.emissiveFactor[1])
          && close(defaults.emissive[2], material.emissiveFactor[2]),
          "absent emissive texture uses white sample");

    const PbrCoreShaderResult swapped = pbrCoreCompose(
        material, baseSample, mrSample, normalSample, emissiveLinear,
        true, true, true, true, true, false);
    check(!close(swapped.metallic, got.metallic)
          && !close(swapped.roughness, got.roughness),
          "NEGCTL swapped G/B breaks oracle");
    const PbrCoreShaderResult legacy = pbrCoreCompose(
        material, baseSample, mrSample, normalSample, emissiveLinear,
        true, true, true, true, false, true);
    check(!close(legacy.materialFlag, got.materialFlag),
          "NEGCTL forced legacy flag breaks oracle");
    check(!close(-got.tangentNormal[1], got.tangentNormal[1]),
          "NEGCTL normal-Y flip breaks asymmetric oracle");
    check(!close(mrSample[0], defaults.occlusion),
          "NEGCTL absent-occlusion MR.R leakage breaks oracle");
    check(!close(0.5370987f * material.emissiveFactor[0], got.emissive[0]),
          "NEGCTL direct emissive sRGB bytes break linear oracle");

    check(close(pbrCoreSrgbDecode(0.5370987f), 0.25f, 2.0e-5f)
          && close(pbrCoreSrgbDecode(0.7353570f), 0.5f, 2.0e-5f)
          && close(pbrCoreSrgbDecode(0.8808250f), 0.75f, 2.0e-5f),
          "emissive sRGB texels decode once");

    const uint64_t seed = 14695981039346656037ULL;
    const uint64_t key = pbrCoreMaterialKey(seed, material, 71, 72, 73);
    PbrCoreMaterial changed = material;
    changed.normalScale = 2.0f;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "normal scale changes key");
    changed = material;
    changed.occlusionStrength = 0.25f;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "occlusion strength changes key");
    changed = material;
    changed.emissiveFactor[1] = 0.9f;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "emissive factor changes key");
    check(key != pbrCoreMaterialKey(seed, material, 81, 72, 73),
          "normal handle changes key");
    check(key != pbrCoreMaterialKey(seed, material, 71, 82, 73),
          "MR handle changes key");
    check(key != pbrCoreMaterialKey(seed, material, 71, 72, 83),
          "emissive handle changes key");
    changed = material;
    changed.textureTransforms[PBR_TEX_BASE][0] += 0.125f;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "texture transform changes key");
    changed = material;
    changed.alphaCutoff = 0.5f;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "alpha cutoff changes key");
    changed = material;
    changed.doubleSided = 0;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "double-sided changes key");
    changed = material;
    changed.samplerCodes[PBR_TEX_NORMAL] = 9;
    check(key != pbrCoreMaterialKey(seed, changed, 71, 72, 73),
          "sampler code changes key");

#ifdef PBR_SHADER_SOURCE_DIR
    const std::string gbuffer = readFile(PBR_SHADER_SOURCE_DIR "/gbuffer.frag");
    const std::string xmatDyn = readFile(PBR_SHADER_SOURCE_DIR "/gbuffer_xmat_dyn.frag");
    const std::string xmatNu = readFile(PBR_SHADER_SOURCE_DIR "/gbuffer_xmat_nu.frag");
    const std::string forward = readFile(PBR_SHADER_SOURCE_DIR "/forward.frag");
    const std::string lighting = readFile(PBR_SHADER_SOURCE_DIR "/lighting.frag");
    const std::string drawBuilder = readFile(PBR_SHADER_SOURCE_DIR "/../draw_builder.cpp");
    const std::string vkEngine = readFile(PBR_SHADER_SOURCE_DIR "/../vk_engine.cpp");
    const std::string transparentOrder = readFile(
        PBR_SHADER_SOURCE_DIR "/../transparent_order.h");
    const std::string tangentFrame = readFile(
        PBR_SHADER_SOURCE_DIR "/pbr_tangent_frame.glsl");
    const std::string pbrEmissive = readFile(
        PBR_SHADER_SOURCE_DIR "/pbr_emissive.glsl");
    const std::string meshDecode = readFile(
        PBR_SHADER_SOURCE_DIR "/../mesh_decode.cpp");
    const std::string tangentGenerate = readFile(
        PBR_SHADER_SOURCE_DIR "/../pbr_tangent_generate.h");
    const std::string haskellMaterialCache = readFile(
        PBR_SHADER_SOURCE_DIR "/../../src/Viewer/GLTFMaterialCache.hs");
    const std::string haskellRendererFfi = readFile(
        PBR_SHADER_SOURCE_DIR "/../../src/Renderer/FFI.hs");
    const std::string resourceManager = readFile(
        PBR_SHADER_SOURCE_DIR "/../resource_manager.cpp");
    const std::string deferred = readFile(PBR_SHADER_SOURCE_DIR "/../deferred_renderer.cpp");
    check(!gbuffer.empty() && !xmatDyn.empty() && !xmatNu.empty()
          && !forward.empty()
          && !lighting.empty() && !drawBuilder.empty()
          && !transparentOrder.empty() && !tangentFrame.empty()
          && !pbrEmissive.empty()
          && !meshDecode.empty() && !tangentGenerate.empty()
          && !haskellMaterialCache.empty()
          && !haskellRendererFfi.empty()
          && !resourceManager.empty()
          && !vkEngine.empty() && !deferred.empty(),
          "shader and resolver sources readable");
    check(contains(meshDecode, "pbrTriangleTangents(")
          && contains(meshDecode, "pbrFinalizeGeneratedTangent("),
          "production mesh decoder uses extracted tangent-generator seam");
    check(contains(tangentGenerate, "std::fabs(determinant) > 1.0e-10f")
          && contains(tangentGenerate, "normalDotTangent")
          && contains(tangentGenerate, "< 0.0f ? -1.0f : 1.0f"),
          "extracted tangent generator locks derivative, orthogonalization, and handedness");
    check(contains(haskellMaterialCache, "parseGLTFJSONDetailed")
          && contains(haskellMaterialCache, "Right entry -> markReady")
          && contains(haskellMaterialCache, "Left reason -> markFailed"),
          "material cache publishes only detailed-parser successes");
    check(contains(haskellMaterialCache, "unsupported_required_extension")
          && contains(haskellMaterialCache, "unsupported_texcoord")
          && contains(haskellMaterialCache, "unsupported_sampler")
          && contains(haskellMaterialCache, "GLTFMalformed = \"malformed\""),
          "fallback reason labels are bounded non-sensitive constants");
    check(contains(resourceManager,
                   "for (uint8_t code = 1; code < PBR_SAMPLER_CODE_COUNT; ++code)")
          && contains(resourceManager,
                      "pbrSampler(mat->params.samplerCodes[0])"),
          "sampler objects are init-owned and direct descriptors use slot codes");
    check(contains(haskellRendererFfi,
                   "[baseSampler,normalSampler,mrSampler,occlusionSampler,emissiveSampler,\n"
                   "              ccSampler,ccRoughnessSampler,ccNormalSampler,\n"
                   "              transmissionSampler,thicknessSampler]")
          && contains(drawBuilder,
                      "memcpy(e.core.samplerCodes, samplerCodes")
          && contains(drawBuilder,
                      "params.samplerCodes[slot] = pbrCoreShaderSamplerCode"),
          "ten sampler codes retain exact FFI and material-binding order");
    check(contains(vkEngine, "XmatTexKey key{h, samplerCode}")
          && contains(vkEngine, "pbrSampler(key.samplerCode)"),
          "cross-material descriptors key texture and sampler together");
    check(contains(gbuffer, "material.params.x * mrLinear.b")
          && contains(gbuffer, "material.params.y * mrLinear.g"),
          "gbuffer MR channel contract");
    check(contains(xmatDyn, ".params.x * mrLinear.b")
          && contains(xmatDyn, ".params.y * mrLinear.g")
          && contains(xmatNu, ".params.x * mrLinear.b")
          && contains(xmatNu, ".params.y * mrLinear.g"),
          "xmat MR channel contract");
    check(contains(gbuffer, "tangentNormal.xy *= material.pbrScalars.x")
          && contains(xmatDyn, "tangentNormal.xy *= matTable.recs[vsMatIdx].pbrScalars.x")
          && contains(xmatNu, "tangentNormal.xy *= matTable.recs[vsMatIdx].pbrScalars.x")
          && contains(forward, "tangentNormal.xy *= material.pbrScalars.x")
          && contains(forward, "material.pbrScalars.z > 0.5"),
          "normal-scale shader contract");
    check(contains(gbuffer, "mix(1.0, mrLinear.r, material.pbrScalars.y)")
          && contains(xmatDyn, "mix(1.0, mrLinear.r, matTable.recs[vsMatIdx].pbrScalars.y)")
          && contains(xmatNu, "mix(1.0, mrLinear.r, matTable.recs[vsMatIdx].pbrScalars.y)")
          && contains(forward, "mix(1.0, mrLinear.r, material.pbrScalars.y)")
          && contains(forward, "material.pbrScalars.w > 0.5"),
          "occlusion-presence/strength shader contract");
    check(contains(gbuffer, "material.emissiveFactor.rgb * emissiveSample")
          && contains(xmatDyn, ".emissiveFactor.rgb * emissiveSample")
          && contains(xmatNu, ".emissiveFactor.rgb * emissiveSample")
          && contains(forward, "material.emissiveFactor.rgb * emissiveSample"),
          "emissive-factor shader contract");
    check(contains(forward, "} else if (normalSample.b >= 0.9)")
          && contains(forward, ": mrLinear.r;"),
          "legacy forward normal and occlusion branches remain explicit");
    check(contains(gbuffer, "pbrOrthonormalizeFrame(N, T, B);")
          && contains(xmatDyn, "pbrOrthonormalizeFrame(N, T, B);")
          && contains(xmatNu, "pbrOrthonormalizeFrame(N, T, B);")
          && contains(forward, "pbrOrthonormalizeFrame(N, T, B);"),
          "all deferred and forward PBR lanes share tangent-frame consumption");
    check(contains(gbuffer,
                   "if (pbrMaterial && material.pbrScalars.z > 0.5) {")
          && contains(xmatDyn,
                      "if (pbrMaterial && matTable.recs[vsMatIdx].pbrScalars.z > 0.5) {")
          && contains(xmatNu,
                      "if (pbrMaterial && matTable.recs[vsMatIdx].pbrScalars.z > 0.5) {")
          && contains(forward,
                      "if (fwdPbrFaceRule && material.pbrScalars.z > 0.5) {")
          && contains(gbuffer, "T = normalize(T);")
          && contains(forward, "B = normalize(B);"),
          "tangent-frame helper is PBR-gated while legacy normalization remains");
    check(contains(tangentFrame, "T -= N * dot(N, T)")
          && contains(tangentFrame, "dot(crossNT, B) < 0.0")
          && contains(tangentFrame, "B = crossNT * handedness")
          && contains(tangentFrame, "abs(N.z) < 0.999"),
          "shared GLSL frame locks orthogonalization, handedness, and fallback");
    check(contains(lighting, "if (isPBR > 0.5)")
          && contains(lighting,
                      "pbrComposeLitEmission(Lo, ambient, coatedEmissive)")
          && contains(forward, "if (fwdPbrFaceRule)")
          && contains(forward,
                      "pbrComposeLitEmission(Lo, ambient, coatedEmissive)"),
          "deferred and forward PBR lanes share emissive composition");
    check(contains(pbrEmissive,
                   "directLight + ambientLight + pbrApplyEmissiveKnee(emissiveLinear)")
          && contains(pbrEmissive, "const float threshold = 0.75")
          && contains(pbrEmissive, "const float cap = 1.35"),
          "shared PBR emissive helper locks light-independent knee composition");
    check(contains(lighting, "Preserve the local legacy/fullbright knee")
          && contains(forward, "Preserve the local legacy knee")
          && contains(forward, "EMISSIVE_KNEE(emissive)"),
          "legacy and fullbright emissive composition remains explicit");
    check(contains(gbuffer, "albedoFactor.rgb * albedoSample.rgb")
          && contains(gbuffer, "alphaMode < 0.5) alpha = 1.0"),
          "base factor and OPAQUE-alpha contract");
    check(contains(gbuffer, "alpha < alphaCutoff")
          && contains(xmatDyn, "alpha < alphaCutoff")
          && contains(xmatNu, "alpha < alphaCutoff")
          && contains(forward, "alpha < alphaCutoff")
          && !contains(gbuffer, "alpha <= alphaCutoff")
          && !contains(xmatDyn, "alpha <= alphaCutoff")
          && !contains(xmatNu, "alpha <= alphaCutoff")
          && !contains(forward, "alpha <= alphaCutoff"),
          "MASK shaders use strict below-cutoff discard in every material lane");
    check(contains(gbuffer, "dot(xform.xy, d)")
          && contains(gbuffer, "material.uvOffsetX")
          && !contains(gbuffer, "sin(xform.z)"),
          "fragment shader consumes precomputed affine transforms without trig");
    check(contains(lighting, "isPBR > 0.5 ? (kD * albedo / PI) : albedo")
          && contains(lighting, "specularIBL *= isPBR"),
          "PBR lighting branch contract");
    check(contains(drawBuilder,
                   "pbrReadinessRequired = outPbrCore")
          && contains(drawBuilder,
                      "obj.parentId == 0 && !g_a1Capture")
          && contains(drawBuilder,
                      "!pbrReadinessRequired"),
          "optional-channel readiness cannot perturb excluded legacy paths");
    check(contains(drawBuilder, "!pbrCore && softAlphaEnabled()")
          && contains(drawBuilder, "pbrCoreRenderLayer(pbrCore->core)"),
          "PBR alpha classification supersedes only its legacy soft-alpha input");
    check(contains(drawBuilder,
                   "params.alphaMode = static_cast<AlphaMode_C>(pbr->core.alphaMode)")
          && contains(drawBuilder, "params.alphaCutoff = pbr->core.alphaCutoff")
          && contains(drawBuilder, "params.doubleSided = pbr->core.doubleSided"),
          "PBR alpha and cull record binds atomically to MaterialParams");
    check(contains(forward,
                   "fwdPbrFaceRule ? !gl_FrontFacing : dot(N, Vw) < 0.0")
          && contains(forward, "float fwdIsPBR = fwdPbrFaceRule ? 1.0 : 0.0"),
          "forward PBR uses face orientation while legacy keeps view-vector rule");
    check(contains(vkEngine, "OPENGIRL_PBR_CULL")
          && contains(vkEngine,
                      "materialUsesPbrBackfaceCull(\n                bm->params")
          && contains(vkEngine,
                      "materialUsesPbrBackfaceCull(\n                gm->params")
          && contains(vkEngine, "_deferred.gbufCullPipeline()")
          && contains(vkEngine, "_deferred.forwardCullPipeline()"),
          "direct and MDI static passes wire the default-off cull selector");
    check(contains(deferred, "rast.cullMode = VK_CULL_MODE_BACK_BIT")
          && contains(deferred, "&_gbufCullPipeline")
          && contains(deferred, "&_forwardCullPipeline"),
          "state-identical back-cull variants exist for both visible static passes");
    check(contains(vkEngine, "transparentOrderLess(")
          && contains(vkEngine,
                      "transparentOrderLess(distA, a, distB, b, _trnOrderMode)")
          && contains(vkEngine, "sortAndBatchDrawList(_transparentDrawList")
          && contains(vkEngine, "false, nullptr, false, &_transparentDrawHashes)")
          && contains(vkEngine, "if (allowInstancing) {")
          && contains(vkEngine, "if (allowInstancing && !outBatches.empty())"),
          "production transparent sort shares comparator and preserves non-instanced batching");
    check(!contains(transparentOrder, "isPBR")
          && !contains(transparentOrder, "alphaMode")
          && contains(transparentOrder, "distanceSquaredA > distanceSquaredB")
          && contains(transparentOrder, "a.firstIndex > b.firstIndex"),
          "transparent order has no PBR term and retains far/descending polarity");
#else
    check(false, "PBR_SHADER_SOURCE_DIR missing");
#endif

    std::printf("[PBR-P2] checks=%d fails=%d\n", gChecks, gFails);
    return gFails == 0 ? 0 : 1;
}
