#version 450
// Fast approximate anti-aliasing (OpenGirl, written 2026-12-13 from the published algorithm description only).
// Source: T. Lottes, "FXAA", NVIDIA white paper (2009, rev. 2011): (1) skip pixels whose local luma contrast is
// below max(absolute floor, relative threshold x local max); (2) sub-pixel amount from the 4-neighbour low-pass
// luma vs the centre, relative to the local contrast, scaled and capped, used to blend toward the 3x3
// box-filtered colour; (3) classify the edge as horizontal or vertical from 3x3 second differences; (4) pick the
// side of the edge with the larger luma step; (5) walk along the edge in both directions on the boundary between
// the two pixel rows (one bilinear tap = their average) until the averaged luma leaves the edge's mid luma;
// (6) if the nearer end shows this pixel is on the stepped side, re-sample across the edge by
// 0.5 - nearest / span pixels.
//
// Interface (unchanged): fullscreen pass; set 0 binding 0 = LDR colour, linear filtering; push block =
// (1/width, 1/height), sub-pixel cap (~0.75), relative edge threshold (~0.125); location 0 in = texture
// coordinate; location 0 out = RGBA (alpha passed through from the centre pixel).

layout(set = 0, binding = 0) uniform sampler2D inputImage;

layout(push_constant) uniform Params {
    vec2  texelSize;     // (1/width, 1/height)
    float subpixelCap;   // upper bound of the sub-pixel blend (white paper default 3/4)
    float relContrast;   // edge threshold relative to the local max luma
} u;

layout(location = 0) in vec2 vUv;
layout(location = 0) out vec4 fragOut;

const float kAbsContrastFloor = 1.0 / 32.0;  // white paper: 1/32 = the visible limit for dark regions
// Sub-pixel scale with no trim: the white paper's trim (1/4) left 1-px lines almost unfiltered; 1.5 with no trim was
// chosen 2026-12-13 by measuring the previous build's output on an FXAA test pattern (behaviour only, no code).
const float kSubpixScale = 1.5;
const int   kWalkSteps = 10;
const float kWalkStride[10] = float[10](1.0, 1.0, 1.0, 1.0, 1.5, 2.0, 2.0, 3.0, 4.0, 8.0);

float lumaOf(vec3 c) {
    return dot(c, vec3(0.299, 0.587, 0.114));
}

vec4 tap(vec2 uv) {
    return textureLod(inputImage, uv, 0.0);
}

void main() {
    vec2 px = u.texelSize;
    vec4 centre = tap(vUv);
    vec3 cN = tap(vUv + vec2(0.0, -px.y)).rgb;
    vec3 cS = tap(vUv + vec2(0.0, px.y)).rgb;
    vec3 cW = tap(vUv + vec2(-px.x, 0.0)).rgb;
    vec3 cE = tap(vUv + vec2(px.x, 0.0)).rgb;
    float m = lumaOf(centre.rgb);
    float n = lumaOf(cN);
    float s = lumaOf(cS);
    float w = lumaOf(cW);
    float e = lumaOf(cE);

    // (1) Local contrast test.
    float hi = max(m, max(max(n, s), max(w, e)));
    float lo = min(m, min(min(n, s), min(w, e)));
    float contrast = hi - lo;
    if (contrast < max(kAbsContrastFloor, hi * u.relContrast)) {
        fragOut = centre;
        return;
    }

    vec3 cNW = tap(vUv + vec2(-px.x, -px.y)).rgb;
    vec3 cNE = tap(vUv + vec2(px.x, -px.y)).rgb;
    vec3 cSW = tap(vUv + vec2(-px.x, px.y)).rgb;
    vec3 cSE = tap(vUv + vec2(px.x, px.y)).rgb;
    float nw = lumaOf(cNW);
    float ne = lumaOf(cNE);
    float sw = lumaOf(cSW);
    float se = lumaOf(cSE);

    // (2) Sub-pixel blend amount and the 3x3 box colour.
    float ringLuma = 0.25 * (n + s + w + e);
    float subpixelBlend = kSubpixScale * abs(ringLuma - m) / contrast;
    subpixelBlend = min(subpixelBlend, u.subpixelCap);
    vec3 boxColour = (centre.rgb + cN + cS + cW + cE + cNW + cNE + cSW + cSE) * (1.0 / 9.0);

    // (3) Orientation: luma varying across y (down the columns) = a horizontal edge.
    float acrossY = 2.0 * abs(n - 2.0 * m + s) + abs(nw - 2.0 * w + sw) + abs(ne - 2.0 * e + se);
    float acrossX = 2.0 * abs(w - 2.0 * m + e) + abs(nw - 2.0 * n + ne) + abs(sw - 2.0 * s + se);
    bool horizontalEdge = acrossY >= acrossX;

    // (4) Side of the edge with the larger luma step.
    float lumaA = horizontalEdge ? n : w;   // up / left
    float lumaB = horizontalEdge ? s : e;   // down / right
    float stepA = abs(lumaA - m);
    float stepB = abs(lumaB - m);
    bool towardA = stepA >= stepB;
    float across = horizontalEdge ? px.y : px.x;
    if (towardA) {
        across = -across;
    }
    float edgeLuma = 0.5 * (m + (towardA ? lumaA : lumaB));
    float stopStep = 0.25 * max(stepA, stepB);

    // (5) Walk along the edge on the pixel boundary.
    vec2 boundary = vUv;
    vec2 along;
    if (horizontalEdge) {
        boundary.y += 0.5 * across;
        along = vec2(px.x, 0.0);
    } else {
        boundary.x += 0.5 * across;
        along = vec2(0.0, px.y);
    }
    vec2 pNeg = boundary - along;
    vec2 pPos = boundary + along;
    float dNeg = lumaOf(tap(pNeg).rgb) - edgeLuma;
    float dPos = lumaOf(tap(pPos).rgb) - edgeLuma;
    bool endNeg = abs(dNeg) >= stopStep;
    bool endPos = abs(dPos) >= stopStep;
    for (int i = 0; i < kWalkSteps; ++i) {
        if (endNeg && endPos) {
            break;
        }
        if (!endNeg) {
            pNeg -= along * kWalkStride[i];
            dNeg = lumaOf(tap(pNeg).rgb) - edgeLuma;
            endNeg = abs(dNeg) >= stopStep;
        }
        if (!endPos) {
            pPos += along * kWalkStride[i];
            dPos = lumaOf(tap(pPos).rgb) - edgeLuma;
            endPos = abs(dPos) >= stopStep;
        }
    }

    // (6) Shift across the edge if the nearer end is on the far side of the mid luma from this pixel.
    float distNeg = horizontalEdge ? (vUv.x - pNeg.x) : (vUv.y - pNeg.y);
    float distPos = horizontalEdge ? (pPos.x - vUv.x) : (pPos.y - vUv.y);
    bool negCloser = distNeg < distPos;
    float nearest = min(distNeg, distPos);
    float span = distNeg + distPos;
    bool centreBelow = m < edgeLuma;
    float endDelta = negCloser ? dNeg : dPos;
    bool onSteppedSide = (endDelta < 0.0) != centreBelow;
    float edgeShift = onSteppedSide ? (0.5 - nearest / span) : 0.0;

    vec2 shifted = vUv;
    if (horizontalEdge) {
        shifted.y += edgeShift * across;
    } else {
        shifted.x += edgeShift * across;
    }
    vec3 edgeColour = tap(shifted).rgb;
    fragOut = vec4(mix(edgeColour, boxColour, subpixelBlend), centre.a);
}
