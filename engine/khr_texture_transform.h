#pragma once

#include <cmath>

/* The coordinate basis presented to the shader. Legacy SL mesh decoding has
 * already reflected V; the direct cgltf path preserves glTF's top-left UVs. */
enum class KhrTextureUVBasis {
    ReflectedV,
    DirectGltf
};

/* THE C++ KHR_texture_transform -> center-pivot shader conversion. This is the
 * shared port of Materials.hs khrToCenterXform (:362-371), formerly private to
 * draw_builder.cpp. Input is raw glTF order
 * (offsetS, offsetT, rotation, scaleS, scaleT); output is
 * (offsetX, offsetY, scaleS, scaleT, shaderRotation).
 *
 * The shader applies component scale after rotation. KHR applies component
 * scale before rotation, so this five-float representation is exact only when
 * scale is uniform or rotation is zero. A full 2x2 affine matrix is required
 * for exact rotated, non-uniform transforms.
 *
 * Materials.hs converts a source whose V was reflected before the shader. The
 * direct loader does not reflect V. Conjugating the already-converted shader
 * parameters by F(u,v)=(u,1-v) gives the direct-basis result without copying
 * the pivot/order trigonometry into a second convention: offsetY and rotation
 * change sign; offsetX and scale do not. Canonicalize zero after sign changes
 * so an explicit identity KHR transform stays byte-identical to the old raw
 * identity TextureTransform. */
inline void khrToCenterXform(const float in[5], float out[5],
                             KhrTextureUVBasis basis) {
    const float oS = in[0], oT = in[1], theta = in[2];
    const float sS = in[3], sT = in[4];
    const float st = sinf(theta), ct = cosf(theta);
    const float c1x = oS - sT * st;
    const float c1y = 1.0f - oT - sT * ct;
    const float srcX = sS * (0.5f * ct + 0.5f * st);
    const float srcY = sT * (-(0.5f * st) + 0.5f * ct);
    out[0] = c1x - 0.5f + srcX;
    out[1] = c1y - 0.5f + srcY;
    out[2] = sS;
    out[3] = sT;
    out[4] = -theta;

    if (basis == KhrTextureUVBasis::DirectGltf) {
        out[1] = out[1] == 0.0f ? 0.0f : -out[1];
        out[4] = out[4] == 0.0f ? 0.0f : -out[4];
    }
}

/* Exact KHR transform for a shader that applies component scale BEFORE
 * rotation. The legacy helper above targets the historical rotate-before-scale
 * shader and cannot represent a rotated non-uniform scale exactly. This helper
 * returns the same five centered fields, but its consumer must mark KHR order.
 * That one-bit distinction preserves legacy TE behavior while making every
 * glTF offset/scale/rotation combination exact. */
inline void khrToCenterOrderedXform(const float in[5], float out[5],
                                    KhrTextureUVBasis basis) {
    const float oS = in[0], oT = in[1], theta = in[2];
    const float sS = in[3], sT = in[4];
    const float st = sinf(theta), ct = cosf(theta);
    if (basis == KhrTextureUVBasis::ReflectedV) {
        const float bX = oS - sT * st;
        const float bY = 1.0f - oT - sT * ct;
        out[0] = bX - 0.5f + 0.5f * (sS * ct + sT * st);
        out[1] = bY - 0.5f + 0.5f * (-sS * st + sT * ct);
        out[4] = theta == 0.0f ? 0.0f : -theta;
    } else {
        out[0] = oS - 0.5f + 0.5f * (sS * ct - sT * st);
        out[1] = oT - 0.5f + 0.5f * (sS * st + sT * ct);
        out[4] = theta;
    }
    out[0] = out[0] == 0.0f ? 0.0f : out[0];
    out[1] = out[1] == 0.0f ? 0.0f : out[1];
    out[2] = sS;
    out[3] = sT;
}
