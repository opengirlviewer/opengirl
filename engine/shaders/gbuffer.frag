#version 450
#extension GL_GOOGLE_include_directive : require

#include "pbr_tangent_frame.glsl"
#include "legacy_specular.glsl"

// [PBR-FACE-SIDE] true in the rigged pipelines (deferred_renderer.cpp). They call counter-clockwise front, as Second Life
// does, so there gl_FrontFacing tells the back of a PBR face; for the rest see pbr_tangent_frame.glsl.
layout(constant_id = 35) const bool RIGGED = false;

// Scene UBO — declared exactly as gbuffer.vert / skinned_gbuffer.vert declare it
// (same truncated prefix, same block name, same std140 offsets) so the two stages
// present an identical type at set 0, binding 0. The binding already carries
// VK_SHADER_STAGE_FRAGMENT_BIT (resource_manager.cpp:814), so reading it here
// needs no C++ change. Only cameraPos is used, for the view-orient face rule.
layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
} scene;

// P5a: Expanded MaterialUBO with alphaCutoff, alphaMode, UV transforms (cite: INT-MAT-001)
layout(set = 1, binding = 0) uniform MaterialUBO {
    vec4 albedoFactor;    // rgb = base color, a = alpha
    vec4 params;          // x = metallic, y = roughness, z = alphaCutoff, w = alphaMode (0/1/2)
    vec4 emissiveFactor;  // rgb = emissive color
    vec4 uvXform0;        // baseColor 2x2 matrix: m00,m01,m10,m11
    vec4 uvXform1;        // normal 2x2 matrix
    vec4 uvXform2;        // metallic-roughness 2x2 matrix
    vec4 uvXform3;        // emissive 2x2 matrix
    vec4 uvOffsetX;       // offsetX for each channel [0-3]
    vec4 uvOffsetY;       // offsetY for each channel [0-3]
    vec4 pbrScalars;      // x=normalScale y=occlusionStrength z=hasNormal w=hasOcclusion
    vec4 clearcoatFactors;
    vec4 clearcoatTextureFlags;
    vec4 clearcoatUvXform0;
    vec4 clearcoatUvXform1;
    vec4 clearcoatUvXform2;
    vec4 clearcoatUvOffsetX;
    vec4 clearcoatUvOffsetY;
    // [LEGACY-FACE-SIGN-DEFERRED] (lane-SIGNS2 2026-11-06): the declared prefix now runs to
    // transmissionTextureFlags (.w = the legacy face sign s, byte 316; resource_manager.cpp
    // packMaterialGpuRecord). Same std140 order as forward.frag; the descriptor range is the
    // whole 368-byte MaterialUBOData, so the longer prefix reads bytes that are already bound.
    vec4 transmissionFactors;
    vec4 attenuationColor;
    vec4 transmissionTextureFlags;
} material;

layout(set = 1, binding = 1) uniform sampler2D albedoMap;
layout(set = 1, binding = 2) uniform sampler2D normalMap;
layout(set = 1, binding = 3) uniform sampler2D metalRoughMap;
layout(set = 1, binding = 4) uniform sampler2D emissiveMap;
layout(set = 1, binding = 5) uniform sampler2D clearcoatMap;
layout(set = 1, binding = 6) uniform sampler2D clearcoatRoughnessMap;
layout(set = 1, binding = 7) uniform sampler2D clearcoatNormalMap;

layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) in vec3 fragNormal;
layout(location = 2) in vec2 fragTexCoord;
layout(location = 3) in vec3 fragTangent;
layout(location = 4) in vec3 fragBitangent;
layout(location = 5) in vec4 fragVertexColor;  // S28: per-vertex color tint
layout(location = 6) flat in uint vsMeshHash;  // v2 Phase 2A.2: per-draw UUID hash

// MRT outputs
layout(location = 0) out vec4 outAlbedoMetallic;   // RGB=albedo, A=metallic
layout(location = 1) out vec4 outNormalRoughness;   // RGB=world normal, A=roughness
layout(location = 2) out vec4 outPosition;          // RGB=world position, A=occlusion (P5a)
layout(location = 3) out vec4 outEmissive;          // RGB=emissive, A=unused
layout(location = 4) out vec4 outClearcoat;         // oct-normal.xy, factor, roughness
layout(location = 5) out uint outMeshHash;          // v2 Phase 2A.2: per-pixel UUID hash for hover-pick

// P5a: Apply UV transform — LL llface xform parity (2026-06-11 45deg fix):
// LL rotates about center THEN scales; xform.z carries RAW teRotation and
// this matrix is the V-flip conjugate of LL's clockwise rotation, so a
// builder's theta renders as theta. Offsets arrive as (+offS, -offT).
vec2 transformUV(vec2 uv, vec4 xform, float offsetX, float offsetY) {
    vec2 d = uv - 0.5;
    vec2 transformed = vec2(dot(xform.xy, d), dot(xform.zw, d));
    return transformed + 0.5 + vec2(offsetX, offsetY);
}

vec2 octEncode(vec3 n) {
    n /= abs(n.x) + abs(n.y) + abs(n.z);
    return n.z >= 0.0 ? n.xy
        : (1.0 - abs(n.yx)) * vec2(n.x >= 0.0 ? 1.0 : -1.0,
                                   n.y >= 0.0 ? 1.0 : -1.0);
}

void main() {
    // UV DEBUG: uncomment to visualize UVs as fullbright color
    // outAlbedoMetallic  = vec4(0.0);
    // outNormalRoughness = vec4(normalize(fragNormal), 1.0);
    // outPosition        = vec4(fragWorldPos, 1.0);
    // outEmissive        = vec4(fragTexCoord.x, fragTexCoord.y, 0.0, 1.0);
    // return;

    // P5a: Per-channel UV transforms
    vec2 uvBase     = transformUV(fragTexCoord, material.uvXform0, material.uvOffsetX.x, material.uvOffsetY.x);
    vec2 uvNormal   = transformUV(fragTexCoord, material.uvXform1, material.uvOffsetX.y, material.uvOffsetY.y);
    vec2 uvMR       = transformUV(fragTexCoord, material.uvXform2, material.uvOffsetX.z, material.uvOffsetY.z);
    vec2 uvEmissive = transformUV(fragTexCoord, material.uvXform3, material.uvOffsetX.w, material.uvOffsetY.w);
    vec2 uvClearcoat = transformUV(fragTexCoord, material.clearcoatUvXform0,
                                    material.clearcoatUvOffsetX.x, material.clearcoatUvOffsetY.x);
    vec2 uvClearcoatRoughness = transformUV(fragTexCoord, material.clearcoatUvXform1,
                                    material.clearcoatUvOffsetX.y, material.clearcoatUvOffsetY.y);
    vec2 uvClearcoatNormal = transformUV(fragTexCoord, material.clearcoatUvXform2,
                                    material.clearcoatUvOffsetX.z, material.clearcoatUvOffsetY.z);

    vec4 albedoSample = texture(albedoMap, uvBase);
    // S54: sRGB→linear decode now handled by hardware (VK_FORMAT_R8G8B8A8_SRGB)
    // S28: vertex color modulates albedo (face color tint from SL viewer)
    vec3 albedo = material.albedoFactor.rgb * albedoSample.rgb * fragVertexColor.rgb;
    float alpha = material.albedoFactor.a * albedoSample.a * fragVertexColor.a;
    float alphaMode = material.params.w;
    // glTF OPAQUE ignores base-color alpha. Restrict the override to the PBR
    // coverage identity so legacy alpha behavior remains unchanged.
    float matFlag = material.emissiveFactor.a;
    bool pbrMaterial = matFlag > 0.25 && matFlag < 0.75;
    // Coverage includes unlit PBR; the emissive flag also encodes legacy fullbright.
    bool pbrCoverage = material.clearcoatTextureFlags.w > 0.5;
    // RICH1 authored legacy coverage/normal tags reuse the existing scalar tail.
    bool legacyNormal = material.pbrScalars.z > 1.5;
    bool legacyS1b = legacySpecularMaterial(matFlag);
    bool legacyCoverage = !pbrCoverage && material.pbrScalars.w > 1.5;
    if (legacyCoverage && (material.pbrScalars.w < 2.5 || material.pbrScalars.w > 4.5))
        alpha = material.albedoFactor.a * fragVertexColor.a;
    if (pbrCoverage && alphaMode < 0.5) alpha = 1.0;

    // [LEGACY-FACE-SIGN-DEFERRED] (lane-SIGNS2 2026-11-06): forward.frag's [LEGACY-FACE-SIGN] test, on the
    // deferred lane. A single-sided legacy prim face whose authored material is MASK / NONE / EMISSIVE
    // is routed here (legacy_material.h legacyAlphaRoute: only an effective BLEND goes forward), and this
    // pipeline is cull NONE, so without the test the face's back side draws through the front side's
    // masked-out texels (Nightfall S3: the figure plus its mirror). s = transmissionTextureFlags.w (+-1 only
    // for the frozen s-table cells, 0 otherwise = no-op). Ng = the screen-derivative face normal turned
    // toward the camera; s * dot(N, Ng) < 0 = the camera sees the back = discard; degenerate Ng = kept.
    // Derivatives are taken unconditionally, before any discard (uniform control flow by construction).
    vec3 faceNg = cross(dFdx(fragWorldPos), dFdy(fragWorldPos));
    float legacyFaceSign = material.transmissionTextureFlags.w;
    if (!pbrMaterial && legacyFaceSign != 0.0) {
        if (dot(faceNg, scene.cameraPos.xyz - fragWorldPos) < 0.0) faceNg = -faceNg;
        if (legacyFaceSign * dot(fragNormal, faceNg) < 0.0) discard;
    }

    // Preserve the legacy invisible-texture fast reject, but core glTF MASK
    // owns its exact cutoff semantics. In particular alpha=0 at cutoff=0 must
    // survive; a blanket minimum-alpha discard violated that boundary.
    // [REVIEW-FIX-1 R1-2] Legacy MASK at cutoff 0 keeps the reject: UNCHANGED FROM MASTER,
    // which discarded these texels (without it an alpha-0 mask texel draws solid).
    bool legacyMaskCut0 = legacyCoverage && alphaMode > 1.5 && material.params.z < 0.001;
    if (!pbrCoverage && (!legacyCoverage || legacyMaskCut0) && alpha < 0.01) {
        discard;
    }

    // P5a: Alpha-mask discard (alphaMode == 2.0 = MASK)
    float alphaCutoff = material.params.z;
    if (alphaMode > 1.5 && alpha < alphaCutoff) {
        discard;
    }

    vec4 mrSample = texture(metalRoughMap, uvMR);
    // S54: MR texture is SRGB but contains linear data — undo hardware decode
    vec3 mrLinear = pbrMaterial ? mrSample.rgb : pow(mrSample.rgb, vec3(1.0/2.2));
    float metallic  = material.params.x * mrLinear.b;
    float roughness = max(material.params.y * mrLinear.g, 0.04);
    // Only declared PBR occlusion consumes R. Legacy retains its historical
    // behavior; an MR-only PBR material gets neutral occlusion.
    float occlusion = pbrMaterial
        ? (material.pbrScalars.w > 0.5
            ? mix(1.0, mrLinear.r, material.pbrScalars.y) : 1.0)
        : mrLinear.r;

    // ── TWO-SIDED ORIENTATION WITHOUT TRUSTING WINDING (2026-09-20) ─────────────────
    // This used to read `if (!gl_FrontFacing) N = -N;`, which is only correct when a
    // surface's winding is CONSISTENT. It is not: the G-buffer pipeline keeps
    // cullMode = VK_CULL_MODE_NONE precisely because SL content has inconsistent
    // winding — backface culling kills floors/walls. So a triangle the rasterizer
    // calls "front" can carry a normal pointing AWAY from the camera, and the old
    // rule left it that way: N·L <= 0 for every light, and the surface renders black
    // no matter how many lights reach it. That is the TestVenue dance floor (object 4535),
    // measured 2026-09-20 with DOWNWARD G-buffer normals over 370,162 pixels while the
    // avatars standing on it took the same eight lights normally.
    //
    // forward.frag retired the same flip on 2026-08-17 for the same reason. This is
    // that rule ported to the deferred lane: legacy orients against the VIEW VECTOR,
    // which is winding-independent and therefore immune to the inconsistency. On a closed
    // opaque object the geometric normal already faces the viewer wherever it is visible,
    // so the legacy arm never fires there and the change is inert for that case.
    //
    // PBR keeps glTF's rule: a rendered back face reverses its shading normal. Until
    // 2026-12-24 it asked gl_FrontFacing for that, but the pipelines for unrigged things
    // call CLOCKWISE front (deferred_renderer.cpp) while Second Life's meshes and the caps
    // of cut prims run counter-clockwise: the OUTSIDE of every unrigged PBR mesh had its
    // normal turned inward, so neither sun nor sky light reached it. Now the face itself
    // is asked: N and the eye on two sides of the face's plane = the back is seen. The
    // sign of faceNg cancels out, so no winding enters. Rigged things keep gl_FrontFacing,
    // like the merged ones (gbuffer_xmat_*.frag): their pipelines have Second Life's winding.
    //
    // Costs a few dot products. It is NOT a culling change.
    vec3 N = normalize(fragNormal);
    vec3 Vw = normalize(scene.cameraPos.xyz - fragWorldPos);
    bool flipFace = !pbrMaterial ? dot(N, Vw) < 0.0 : RIGGED ? !gl_FrontFacing : pbrBackSeen(N, faceNg, Vw, fragWorldPos);
    if (flipFace) N = -N;

    // Normal mapping via TBN matrix. Flipping N and B together preserves the basis
    // handedness (two sign flips cancel in det(T, -B, -N)), so tangent-space maps stay
    // correct on the flipped side.
    vec3 T = fragTangent;
    vec3 B = fragBitangent;
    if (flipFace) B = -B;
    if ((pbrMaterial && material.pbrScalars.z > 0.5) || (legacyS1b && material.pbrScalars.z > 2.5)) {
        pbrOrthonormalizeFrame(N, T, B);
    } else {
        T = normalize(T);
        B = normalize(B);
    }
    // [FRAMEFIX] the normal map's own rotation / mirrored repeat (uvXform1) turns its frame with it.
    mat3 TBN = pbrMapTangentFrame(T, B, N, material.uvXform1);

    vec4 normalRGBA = texture(normalMap, uvNormal);
    vec3 normalSample = normalRGBA.rgb;
    // S54: Normal map is SRGB but contains linear data — undo hardware decode
    if (!pbrMaterial && !legacyNormal) normalSample = pow(normalSample, vec3(1.0/2.2));
    if (pbrMaterial || legacyNormal) {
        if (legacyNormal ? material.pbrScalars.z > 2.5 : material.pbrScalars.z > 0.5) {
            vec3 tangentNormal = normalSample * 2.0 - 1.0;
            tangentNormal.xy *= material.pbrScalars.x;
            N = normalize(TBN * tangentNormal);
        }
    } else {
        // Preserve the legacy white-default heuristic outside PBR mode.
        if (normalSample.b >= 0.9) {
            vec3 tangentNormal = normalSample * 2.0 - 1.0;
            N = normalize(TBN * tangentNormal);
        }
    }

    LegacySpecular legacySpec = legacySpecularInputs(material.clearcoatFactors,
        material.clearcoatUvOffsetX.x,material.clearcoatTextureFlags.xyz,normalRGBA,mrSample);
    if(legacyS1b) {
        metallic=0.0;roughness=max(material.params.y,0.04);occlusion=1.0;
        // Keep the old generic RT roughness carrier. S1b lighting derives its
        // own footprint from tagged gloss; generic RT has no authored env mask.
    }

    vec3 clearcoatN = N;
    float clearcoatFactor = 0.0;
    float clearcoatRoughness = 0.0;
    if (pbrMaterial && material.clearcoatFactors.w > 0.5) {
        clearcoatFactor = material.clearcoatFactors.x;
        if (material.clearcoatTextureFlags.x > 0.5)
            clearcoatFactor *= texture(clearcoatMap, uvClearcoat).r;
        clearcoatRoughness = material.clearcoatFactors.y;
        if (material.clearcoatTextureFlags.y > 0.5)
            clearcoatRoughness *= texture(clearcoatRoughnessMap, uvClearcoatRoughness).g;
        clearcoatRoughness = max(clearcoatRoughness, 0.04);
        if (material.clearcoatTextureFlags.z > 0.5) {
            vec3 ccTangentNormal = texture(clearcoatNormalMap, uvClearcoatNormal).rgb * 2.0 - 1.0;
            ccTangentNormal.xy *= material.clearcoatFactors.z;
            // [FRAMEFIX] the clearcoat normal map follows its OWN transform (TBN[2] = the geometric N).
            clearcoatN = normalize(pbrMapTangentFrame(T, B, TBN[2], material.clearcoatUvXform2) * ccTangentNormal);
        }
    }

    // P10E-S17: emissiveFactor.a encodes material type:
    // 0.0 = Legacy (no /PI), 0.5 = PBR (full Cook-Torrance), 1.0 = fullbright
    // PIN_ENGINE: production fragment node. Legacy TE emission is scalar
    // energy applied to the complete tinted surface; PBR emission remains the
    // glTF emissiveFactor * emissiveTexture product below. (matFlag is hoisted
    // above for the alpha/pbrMaterial gates — do not redeclare it here.)
    if (matFlag > 0.75) {
        // Fullbright: emissiveFactor.rgb carries the scalar glow boost from
        // the material bridge; albedo carries TE tint * texture * vertex tint.
        // S48: Removed shader-side neon bloom boost. The shim's glow multiplier
        // (1 + glow*5) already pushes glow>0 objects above the bloom threshold.
        // The old shader boost caused glow=0 fullbright objects with saturated
        // colors (flags, signs) to bloom incorrectly.
        vec3 fb = material.emissiveFactor.rgb * albedo;

        outAlbedoMetallic  = vec4(0.0, 0.0, 0.0, 0.0);
        outNormalRoughness = vec4(N, 1.0);
        outPosition        = vec4(fragWorldPos, 1.0);
        outEmissive        = vec4(fb, 1.0); // alpha=1 signals fullbright
    } else {
        vec3 emissiveSample = texture(emissiveMap, uvEmissive).rgb;
        // S54: sRGB→linear decode now handled by hardware (VK_FORMAT_R8G8B8A8_SRGB)
        vec3 emissive = (matFlag < 0.25)
            ? material.emissiveFactor.rgb * albedo
            : material.emissiveFactor.rgb * emissiveSample;

        outAlbedoMetallic  = vec4(albedo, legacyS1b ? legacySpec.gloss:metallic);
        outNormalRoughness = vec4(N, roughness);
        outPosition        = vec4(fragWorldPos, occlusion);
        float legacyTag=legacyCoverage && material.pbrScalars.w > 4.5
            ? legacyEmissionTag(matFlag,albedoSample.a):matFlag;
        outEmissive        = vec4(emissive, legacyTag); // 0.0=Legacy, 0.5=PBR
    }

    outClearcoat = vec4(octEncode(clearcoatN), clearcoatFactor, clearcoatRoughness);
    if(legacyS1b)outClearcoat=vec4(legacySpec.color,legacySpec.environment);

    // v2 Phase 2A.2: emit per-draw mesh-UUID hash after the clearcoat MRT.
    outMeshHash = vsMeshHash;
}
