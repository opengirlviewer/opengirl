#include "khr_texture_transform.h"

#include <cmath>
#include <cstdio>
#include <cstring>

struct UV {
    float u;
    float v;
};

static UV applyKhr(const float raw[5], UV uv) {
    const float x = raw[3] * uv.u;
    const float y = raw[4] * uv.v;
    const float st = sinf(raw[2]);
    const float ct = cosf(raw[2]);
    return UV{raw[0] + ct * x - st * y,
              raw[1] + st * x + ct * y};
}

static UV applyShader(const float xf[5], UV uv) {
    const float x = uv.u - 0.5f;
    const float y = uv.v - 0.5f;
    const float st = sinf(xf[4]);
    const float ct = cosf(xf[4]);
    return UV{(ct * x - st * y) * xf[2] + 0.5f + xf[0],
              (st * x + ct * y) * xf[3] + 0.5f + xf[1]};
}

static bool close(float a, float b, float eps = 2.0e-6f) {
    return std::fabs(a - b) <= eps;
}

static bool exactDirectCase(const char* name, const float raw[5]) {
    float centered[5];
    khrToCenterXform(raw, centered, KhrTextureUVBasis::DirectGltf);
    const UV probes[] = {{0.0f, 0.0f}, {1.0f, 0.0f},
                         {0.0f, 1.0f}, {0.23f, 0.81f}};
    for (UV uv : probes) {
        const UV want = applyKhr(raw, uv);
        const UV got = applyShader(centered, uv);
        if (!close(want.u, got.u) || !close(want.v, got.v)) {
            std::fprintf(stderr,
                "[FAIL] %s uv=(%.6f,%.6f) want=(%.6f,%.6f) got=(%.6f,%.6f)\n",
                name, uv.u, uv.v, want.u, want.v, got.u, got.v);
            return false;
        }
    }
    return true;
}

static unsigned bits(float value) {
    unsigned result;
    static_assert(sizeof(result) == sizeof(value), "float/u32 width mismatch");
    std::memcpy(&result, &value, sizeof(result));
    return result;
}

int main() {
    const float identity[5] = {0.0f, 0.0f, 0.0f, 1.0f, 1.0f};
    float identityOut[5];
    khrToCenterXform(identity, identityOut, KhrTextureUVBasis::DirectGltf);
    const float identityExpected[5] = {0.0f, 0.0f, 1.0f, 1.0f, 0.0f};
    for (int i = 0; i < 5; ++i) {
        if (bits(identityOut[i]) != bits(identityExpected[i])) {
            std::fprintf(stderr, "[FAIL] identity field %d changed bits\n", i);
            return 1;
        }
    }

    const float scaleOnly[5] = {0.0f, 0.0f, 0.0f, 0.5f, 0.5f};
    float scaleOut[5];
    khrToCenterXform(scaleOnly, scaleOut, KhrTextureUVBasis::DirectGltf);
    if (!close(scaleOut[0], -0.25f) || !close(scaleOut[1], -0.25f)
        || !exactDirectCase("scale-only pivot", scaleOnly)) return 1;

    const float uniformRotated[5] = {0.13f, -0.21f, 0.63f, 0.75f, 0.75f};
    if (!exactDirectCase("uniform rotated", uniformRotated)) return 1;

    const float nonuniformUnrotated[5] = {0.08f, 0.17f, 0.0f, 0.45f, 1.35f};
    if (!exactDirectCase("nonuniform unrotated", nonuniformUnrotated)) return 1;

    const float limited[5] = {0.08f, 0.17f, 0.63f, 0.45f, 1.35f};
    float limitedOut[5];
    khrToCenterXform(limited, limitedOut, KhrTextureUVBasis::DirectGltf);
    const UV want = applyKhr(limited, UV{0.23f, 0.81f});
    const UV got = applyShader(limitedOut, UV{0.23f, 0.81f});
    if (close(want.u, got.u, 1.0e-4f) && close(want.v, got.v, 1.0e-4f)) {
        std::fprintf(stderr, "[FAIL] rotated nonuniform limitation was not witnessed\n");
        return 1;
    }

    std::puts("[PASS] KHR direct pivot/order exact cases; rotated-nonuniform limit witnessed");
    return 0;
}
