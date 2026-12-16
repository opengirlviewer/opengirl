#include "../pbr_material_core.h"

#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int gChecks = 0;
static int gFails = 0;

static bool close(float a, float b) {
    return std::fabs(a - b) <= 3.0e-5f;
}

static void check(bool condition, const std::string& name) {
    ++gChecks;
    if (!condition) {
        ++gFails;
        std::fprintf(stderr, "[FAIL] %s\n", name.c_str());
    }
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

int main() {
#ifndef PBR_REPLAY_ROWS_PATH
    check(false, "PBR_REPLAY_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_REPLAY_ROWS_PATH);
    check(input.good(), "locked replay-row stream opens");
    std::string line;
    std::getline(input, line); // header
    int rows = 0;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 24, "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 24) continue;
        ++rows;

        PbrCoreMaterial material{};
        material.baseColorFactor[0] = material.baseColorFactor[1] =
            material.baseColorFactor[2] = material.baseColorFactor[3] = 1.0f;
        material.metallicFactor = 1.0f;
        material.roughnessFactor = 1.0f;
        material.normalScale = number(row, 4);
        material.occlusionStrength = number(row, 7);
        material.emissiveFactor[0] = number(row, 12);
        material.emissiveFactor[1] = number(row, 13);
        material.emissiveFactor[2] = number(row, 14);

        const bool hasNormal = number(row, 5) != 0.0f;
        const bool hasOcclusion = number(row, 8) != 0.0f;
        const bool hasEmissive = number(row, 15) != 0.0f;
        const bool hasMr = number(row, 23) != 0.0f;
        if (hasNormal) material.normalTex[0] = 1;
        if (hasMr) material.metallicRoughnessTex[0] = 2;
        if (hasOcclusion) std::memcpy(material.occlusionTex,
                                      material.metallicRoughnessTex, 16);
        if (hasEmissive) material.emissiveTex[0] = 3;
        const PbrCoreResolvedChannels resolved = pbrCoreResolveChannels(
            material, hasNormal ? 101 : 0, hasMr ? 102 : 0,
            hasEmissive ? 103 : 0);
        check(pbrCoreEligible(&material, true, false, true,
                              true, true, true),
              row[0] + ": coherent descriptor selected");
        check(resolved.hasNormalTexture == hasNormal
              && resolved.hasMetallicRoughnessTexture == hasMr
              && resolved.hasOcclusionTexture == hasOcclusion
              && resolved.hasEmissiveTexture == hasEmissive
              && close(resolved.normalScale, material.normalScale)
              && close(resolved.occlusionStrength, material.occlusionStrength)
              && close(resolved.emissiveFactor[0], material.emissiveFactor[0])
              && close(resolved.emissiveFactor[1], material.emissiveFactor[1])
              && close(resolved.emissiveFactor[2], material.emissiveFactor[2]),
              row[0] + ": descriptor-to-uniform binding");
        const float base[4] = {1,1,1,1};
        const float mr[4] = {number(row, 6), 1, 1, 1};
        const float normal[3] = {number(row, 1), number(row, 2), number(row, 3)};
        const float emissiveLinear[3] = {
            pbrCoreSrgbDecode(number(row, 9)),
            pbrCoreSrgbDecode(number(row, 10)),
            pbrCoreSrgbDecode(number(row, 11))
        };
        const PbrCoreShaderResult got = pbrCoreCompose(
            material, base, mr, normal, emissiveLinear,
            resolved.hasMetallicRoughnessTexture,
            resolved.hasNormalTexture, resolved.hasOcclusionTexture,
            resolved.hasEmissiveTexture);

        check(close(got.tangentNormal[0], number(row, 16))
              && close(got.tangentNormal[1], number(row, 17))
              && close(got.tangentNormal[2], number(row, 18)),
              row[0] + ": normal binding");
        check(close(got.occlusion, number(row, 19)),
              row[0] + ": occlusion binding");
        check(close(got.emissive[0], number(row, 20))
              && close(got.emissive[1], number(row, 21))
              && close(got.emissive[2], number(row, 22)),
              row[0] + ": emissive binding");

        if (row[0] == "asymmetric_half") {
            check(!close(-got.tangentNormal[1], number(row, 17)),
                  "NEGCTL normal-Y flip fires");
            PbrCoreMaterial ignoredScale = material;
            ignoredScale.normalScale = 1.0f;
            const PbrCoreShaderResult unscaled = pbrCoreCompose(
                ignoredScale, base, mr, normal, emissiveLinear,
                resolved.hasMetallicRoughnessTexture,
                resolved.hasNormalTexture, resolved.hasOcclusionTexture,
                resolved.hasEmissiveTexture);
            check(!close(unscaled.tangentNormal[0], number(row, 16)),
                  "NEGCTL ignored normal scale fires");
            check(!close(number(row, 9) * material.emissiveFactor[0], number(row, 20)),
                  "NEGCTL direct emissive sRGB bytes fires");
        }
        if (row[0] == "mr_without_occlusion") {
            check(!close(mr[0], got.occlusion),
                  "NEGCTL absent-occlusion MR.R leakage fires");
        }
    }
    check(rows == 6, "all six locked replay rows executed");

    PbrCoreMaterial distinct{};
    distinct.metallicRoughnessTex[0] = 1;
    distinct.occlusionTex[0] = 2;
    check(!pbrCoreReferencesCoherent(distinct),
          "NEGCTL distinct occlusion/MR alias fires");

    std::printf("[PBR-P2-REPLAY] rows=%d checks=%d fails=%d\n", rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
