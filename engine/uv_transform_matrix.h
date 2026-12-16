#pragma once

#include <cmath>

/* Pack the centered UV transform consumed by every material fragment shader.
 * Legacy SL transforms rotate before component scale. KHR_texture_transform
 * scales before rotation; that order difference matters for rotated,
 * non-uniform scales and is selected by khrOrder. */
inline void packUvTransformMatrix(float scaleX, float scaleY,
                                  float rotation, bool khrOrder,
                                  float out[4]) {
    const float sr = std::sin(rotation);
    const float cr = std::cos(rotation);
    if (khrOrder) {
        out[0] = cr * scaleX;
        out[1] = -sr * scaleY;
        out[2] = sr * scaleX;
        out[3] = cr * scaleY;
    } else {
        out[0] = scaleX * cr;
        out[1] = -scaleX * sr;
        out[2] = scaleY * sr;
        out[3] = scaleY * cr;
    }
}
