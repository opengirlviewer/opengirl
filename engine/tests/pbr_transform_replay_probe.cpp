#include "../pbr_material_core.h"
#include "../khr_texture_transform.h"

#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int gChecks = 0;
static int gFails = 0;

static void check(bool condition, const std::string& name) {
    ++gChecks;
    if (!condition) {
        ++gFails;
        std::fprintf(stderr, "[FAIL] %s\n", name.c_str());
    }
}

static bool close(float a, float b) {
    return std::fabs(a - b) <= 3.0e-5f;
}

static std::vector<std::string> split(const std::string& line) {
    std::vector<std::string> fields;
    std::stringstream stream(line);
    std::string field;
    while (std::getline(stream, field, ',')) fields.push_back(field);
    return fields;
}

static float number(const std::vector<std::string>& row, size_t index) {
    return std::stof(row.at(index));
}

static void applyOrdered(const float centered[5], const float uv[2], float out[2]) {
    const float dx = (uv[0] - 0.5f) * centered[2];
    const float dy = (uv[1] - 0.5f) * centered[3];
    const float sr = std::sin(centered[4]), cr = std::cos(centered[4]);
    out[0] = cr * dx - sr * dy + 0.5f + centered[0];
    out[1] = sr * dx + cr * dy + 0.5f + centered[1];
}

static void applyWrongOrder(const float centered[5], const float uv[2], float out[2]) {
    const float dx = uv[0] - 0.5f, dy = uv[1] - 0.5f;
    const float sr = std::sin(centered[4]), cr = std::cos(centered[4]);
    out[0] = centered[2] * (cr * dx - sr * dy) + 0.5f + centered[0];
    out[1] = centered[3] * (sr * dx + cr * dy) + 0.5f + centered[1];
}

int main() {
#ifndef PBR_TRANSFORM_ROWS_PATH
    check(false, "PBR_TRANSFORM_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_TRANSFORM_ROWS_PATH);
    check(input.good(), "locked transform replay stream opens");
    std::string line;
    std::getline(input, line);
    int rows = 0;
    bool sawSlot[4] = {};
    bool orderNegctl = false;
    bool slotNegctl = false;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 11, "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 11) continue;
        ++rows;
        const uint8_t shaderSlot = static_cast<uint8_t>(std::stoi(row[1]));
        check(shaderSlot < 4, row[0] + ": shader slot in range");
        if (shaderSlot >= 4) continue;
        sawSlot[shaderSlot] = true;

        PbrCoreMaterial material{};
        const PbrCoreTextureSlot source = pbrCoreShaderTransformSource(shaderSlot);
        float* raw = material.textureTransforms[source];
        for (int i = 0; i < 5; ++i) raw[i] = number(row, 4 + i);
        material.textureTransformMask = static_cast<uint8_t>(1u << source);
        check(pbrCoreHasTextureTransform(material, source), row[0] + ": slot mask retained");

        float centered[5];
        khrToCenterOrderedXform(raw, centered, KhrTextureUVBasis::ReflectedV);
        const float uv[2] = {number(row, 2), number(row, 3)};
        float got[2];
        applyOrdered(centered, uv, got);
        check(close(got[0], number(row, 9)) && close(got[1], number(row, 10)),
              row[0] + ": exact reflected-V coordinate");

        if (row[0] == "combined_emissive") {
            float wrong[2];
            applyWrongOrder(centered, uv, wrong);
            orderNegctl = !close(wrong[0], number(row, 9))
                || !close(wrong[1], number(row, 10));
            const PbrCoreTextureSlot swapped = pbrCoreShaderTransformSource(0);
            slotNegctl = swapped != source
                && !pbrCoreHasTextureTransform(material, swapped);
        }
    }
    check(rows == 5, "all five locked transform rows executed");
    check(sawSlot[0] && sawSlot[1] && sawSlot[2] && sawSlot[3],
          "base/normal/MR/emissive slots independently covered");
    check(orderNegctl, "NEGCTL rotate-before-scale fires");
    check(slotNegctl, "NEGCTL slot swap fires");
    std::printf("[PBR-P3-TRANSFORM] rows=%d checks=%d fails=%d\n",
                rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
