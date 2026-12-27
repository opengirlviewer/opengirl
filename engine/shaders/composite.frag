#version 450

// M9: Final composition — combine HDR scene with bloom, then PBR Neutral tone map.
// v2 Phase 2A.3: composites a gold mesh-shape outline on top of the LDR scene when
// annotation-mode is active and a hover-mesh hash is provided.

layout(set = 0, binding = 0) uniform sampler2D hdrScene;
layout(set = 0, binding = 1) uniform sampler2D bloomTexture;
// v2 Phase 2A.3: per-pixel mesh-UUID hash (R32_UINT) — pre-tonemap sample for
// edge-detect against hoverHash.
layout(set = 0, binding = 2) uniform usampler2D meshHashTex;
// v2 Phase 2A.4: hover-pixel atomic counter for autonomous verification harness.
// Incremented once per gold-outline pixel actually written (gl_HelperInvocation
// excluded for cross-vendor AMD/NVIDIA atomic parity). Read back host-side via
// Renderer_GetHoverPixelCount.
layout(set = 0, binding = 3) buffer HoverPixelCounter {
    uint value;
} hoverPixelCounter;
// F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): previous-frame
// meshHashTex copy, blitted from binding=2 at end of gbuffer pass. Composite
// falls back to this when the live texture's pixel is 0 (mesh's draw was
// dropped/missing this frame). Bridges single-frame draw drops under atlas
// churn so outline persists across the bursty drawing under sustained
// annotation-mode hover.
layout(set = 0, binding = 4) uniform usampler2D meshHashTexPrev;
// 2026-09-13 (yeuph gate): WHOLE-AVATAR outline. The hover target is no longer a
// single mesh but a SET — an avatar's own hash plus every mesh it owns, however
// deeply nested. The edge test becomes a membership test, so the gold glow is drawn
// only on the OUTER silhouette of the union: where two of the avatar's own meshes
// meet, both sides are members, so there is no edge and no interior line.
//
// ALWAYS ASCENDING AND UNIQUE — the producer builds it from a Set, and the lookup
// below is a binary search. That is what lets the set be big enough to hold
// EVERYTHING a heavily attached avatar owns (yeuph, ALL TEST 5: "anything belonging
// to that avatar needs to cause the whole avi to light up") without the per-pixel
// cost growing with it: 1024 members cost the same 10-11 steps as 8 do. count == 0
// leaves the original single-hash behaviour (non-avatar objects, annotation tool)
// exactly as it was — one compare per pixel, no search at all.
layout(std430, set = 0, binding = 5) readonly buffer HoverSet {
    uint count;         // members actually present (0..1024), ascending + unique
    uint pad0;
    uint pad1;
    uint pad2;
    uint hashes[1024];
} hoverSet;

layout(push_constant) uniform PushConstants {
    float bloomIntensity;
    float exposure;
    // v2 Phase 2A.3: pad1+pad2 (16 bytes total) reinterpreted as uint pair so the
    // existing 16-byte push-constant range stays unchanged. Bit-pattern only.
    uint  hoverHash;
    uint  hoverEnable;
} pc;

layout(location = 0) in vec2 fragTexCoord;
layout(location = 0) out vec4 outColor;

// Is this pixel's mesh hash part of the hovered thing? The push-constant hash is
// always the first member, so the common single-mesh case never enters the loop.
bool inHoverSet(uint h) {
    if (h == 0u) return false;              // sky / cleared attachment
    if (h == pc.hoverHash) return true;
    uint n = min(hoverSet.count, 1024u);
    if (n == 0u) return false;
    // Binary search over the ascending set. 11 steps covers 2047 members, so the
    // loop bound is a constant the compiler can unroll and the cost per pixel does
    // not depend on how much the avatar is wearing.
    uint lo = 0u;
    uint hi = n;                            // half-open [lo, hi)
    for (uint step = 0u; step < 11u; ++step) {
        if (lo >= hi) break;
        uint mid = lo + ((hi - lo) >> 1u);
        uint v = hoverSet.hashes[mid];
        if (v == h) return true;
        if (v < h) lo = mid + 1u; else hi = mid;
    }
    return false;
}

// Interleaved gradient noise for dithering (eliminates 8-bit banding on smooth gradients)
float interleavedGradientNoise(vec2 coord) {
    return fract(52.9829189 * fract(0.06711056 * coord.x + 0.00583715 * coord.y));
}

// Khronos PBR Neutral tonemapping (from glTF sample viewer)
// Preserves colors below ~0.76 intensity, gentle S-curve above, desaturates brightest highlights.
vec3 PBRNeutralToneMapping(vec3 color) {
    const float startCompression = 0.8 - 0.04;
    const float desaturation = 0.15;
    float x = min(color.r, min(color.g, color.b));
    float offset = x < 0.08 ? x - 6.25 * x * x : 0.04;
    color -= offset;
    float peak = max(color.r, max(color.g, color.b));
    if (peak < startCompression) return color;
    const float d = 1.0 - startCompression;
    float newPeak = 1.0 - d * d / (peak + d - startCompression);
    color *= newPeak / peak;
    float g = 1.0 - 1.0 / (desaturation * (peak - newPeak) + 1.0);
    return mix(color, newPeak * vec3(1.0), g);
}

// dj-panel: ACES filmic tonemap (Narkowicz fit) — punchier + RETAINS saturation,
// replacing PBR-Neutral whose deliberate desaturation read gray/dull on screen.
vec3 ACESFilm(vec3 x) {
    const float a = 2.51, b = 0.03, c = 2.43, d = 0.59, e = 0.14;
    return clamp((x * (a * x + b)) / (x * (c * x + d) + e), 0.0, 1.0);
}

// dj-panel "richer colors" grade — applied post-tonemap (LDR ~[0,1]), pre-bloom.
// Counteracts PBR-Neutral's deliberate desaturation/flatness so opengirl's colors
// read closer to Firestorm. Constants hardcoded (shader-only, no new uniforms).
//   - Saturation boost around perceptual luma (Rec.709 weights).
//   - Gentle symmetric contrast S-curve pivoted at 0.5 (smoothstep-style lift).
// Output stays linear-vs-display in the SAME space the swapchain expects;
// hardware sRGB encode on write is unchanged.
vec3 colorGrade(vec3 c) {
    const float saturation = 1.10;  // light boost; ACES already retains saturation
    const float contrast   = 1.00;  // off — ACES provides its own contrast curve

    // Saturation: push away from luma.
    float luma = dot(c, vec3(0.2126, 0.7152, 0.0722));
    c = mix(vec3(luma), c, saturation);

    // Gentle contrast S-curve pivoted at mid-grey (0.5). Subtle, symmetric.
    c = (c - 0.5) * contrast + 0.5;

    // Keep in valid LDR range so the subsequent screen-blend bloom math is sane.
    return clamp(c, 0.0, 1.0);
}

void main() {
    vec3 hdr = texture(hdrScene, fragTexCoord).rgb;
    vec3 bloom = texture(bloomTexture, fragTexCoord).rgb;

    // S30: Tonemap HDR scene FIRST, then add bloom on top.
    // dj-panel: ACES filmic tonemap (punchy, keeps saturation) instead of PBR-Neutral
    // (the gray/dull culprit). +30% brightness (ACES is already brighter/contrastier).
    vec3 color = hdr * pc.exposure * 1.30;
    color = ACESFilm(color);

    // dj-panel: richer-color grade (saturation + gentle contrast) applied to the
    // tonemapped LDR image, before bloom screen-blend / outline / dither.
    color = colorGrade(color);

    // Screen blend bloom on top of tonemapped image
    vec3 bloomContrib = bloom * pc.bloomIntensity * pc.exposure;
    bloomContrib = clamp(bloomContrib, 0.0, 1.0);
    color = 1.0 - (1.0 - color) * (1.0 - bloomContrib);

    // v2 Phase 2A.3: gold mesh-shape outline overlay (per-pixel UUID-hash edge
    // detect against hoverHash uniform). 8-neighbor check, short-circuits on first
    // differing neighbor. When hoverEnable==0 the entire branch is skipped — zero
    // per-pixel cost when annotation mode is off.
    if (pc.hoverEnable != 0u) {
        ivec2 ic = ivec2(gl_FragCoord.xy);
        // F5: live read; fall back to previous-frame copy when current is 0.
        // Bridges single-frame draw drops without changing layout semantics —
        // sky pixels (0 in both current AND prev) still treated as sky.
        uint center = texelFetch(meshHashTex, ic, 0).r;
        if (center == 0u) center = texelFetch(meshHashTexPrev, ic, 0).r;
        if (inHoverSet(center)) {
            // Helper: read live; fall back to prev when 0. Inlined per-neighbor
            // since GLSL lacks #define helpers cleanly across multiple ivec2 args.
            // texel patterns map to the original 8-neighbor sweep.
            #define NEIGHBOR_HASH(dx, dy) \
                ((texelFetch(meshHashTex, ic + ivec2(dx, dy), 0).r != 0u) \
                    ? texelFetch(meshHashTex, ic + ivec2(dx, dy), 0).r \
                    : texelFetch(meshHashTexPrev, ic + ivec2(dx, dy), 0).r)
            bool isEdge =
                !inHoverSet(NEIGHBOR_HASH( 1,  0)) ||
                !inHoverSet(NEIGHBOR_HASH(-1,  0)) ||
                !inHoverSet(NEIGHBOR_HASH( 0,  1)) ||
                !inHoverSet(NEIGHBOR_HASH( 0, -1)) ||
                !inHoverSet(NEIGHBOR_HASH( 1,  1)) ||
                !inHoverSet(NEIGHBOR_HASH(-1,  1)) ||
                !inHoverSet(NEIGHBOR_HASH( 1, -1)) ||
                !inHoverSet(NEIGHBOR_HASH(-1, -1));
            #undef NEIGHBOR_HASH
            if (isEdge && !gl_HelperInvocation) {
                color = vec3(1.0, 0.84, 0.0);  // SL viewer "selection gold"
                // v2 Phase 2A.4: verification-harness atomic. gl_HelperInvocation
                // guard above ensures AMD-RDNA2 vs NVIDIA atomic counts match —
                // without it AMD inflates by ~5-10% from helper-lane execution at
                // primitive edges.
                atomicAdd(hoverPixelCounter.value, 1u);
            }
        }
    }

    // Dither to break 8-bit quantization banding on smooth gradients: up to half a step of the SHOWN value. The target is
    // sRGB and encodes on write, so the amount follows the slope of that curve. A fixed 1/255 of linear light was six
    // steps either way on black (grain in every dark room) and not quite half a step on white.
    vec3 linearPerShown = max(vec3(1.0 / 12.92), 2.2749 * pow(max(color, vec3(0.0)), vec3(0.583333)));
    color += (interleavedGradientNoise(gl_FragCoord.xy) - 0.5) * linearPerShown / 255.0;

    outColor = vec4(color, 1.0);
}
