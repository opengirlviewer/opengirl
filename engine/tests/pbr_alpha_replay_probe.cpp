#include "../pbr_material_core.h"

#include <cstdio>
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

static std::vector<std::string> split(const std::string& line) {
    std::vector<std::string> fields;
    std::stringstream stream(line);
    std::string field;
    while (std::getline(stream, field, ',')) fields.push_back(field);
    return fields;
}

int main() {
#ifndef PBR_ALPHA_ROWS_PATH
    check(false, "PBR_ALPHA_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_ALPHA_ROWS_PATH);
    check(input.good(), "locked alpha replay stream opens");
    std::string line;
    std::getline(input, line);
    int rows = 0;
    bool sawMode[3] = {};
    bool modeSwapNegctl = false;
    bool inclusiveCutoffNegctl = false;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 7,
              "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 7) continue;
        ++rows;
        PbrCoreMaterial material{};
        material.alphaMode = static_cast<uint8_t>(std::stoi(row[1]));
        material.alphaCutoff = std::stof(row[2]);
        material.doubleSided = static_cast<uint8_t>(std::stoi(row[3]));
        const float sampledAlpha = std::stof(row[4]);
        const uint8_t expectedLayer = static_cast<uint8_t>(std::stoi(row[5]));
        const bool expectedSurvives = std::stoi(row[6]) != 0;
        check(material.alphaMode <= 2, row[0] + ": mode in range");
        if (material.alphaMode <= 2) sawMode[material.alphaMode] = true;
        check(pbrCoreEligible(&material, true, false, true,
                              true, true, true),
              row[0] + ": coherent record eligible");
        check(pbrCoreRenderLayer(material) == expectedLayer,
              row[0] + ": exact draw layer");
        check(pbrCoreAlphaSurvives(material, sampledAlpha) == expectedSurvives,
              row[0] + ": exact cutoff decision");

        if (row[0] == "mask_below") {
            const uint8_t swappedLayer = 1;  // wrong MASK-as-BLEND candidate
            modeSwapNegctl = swappedLayer != expectedLayer;
        }
        if (row[0] == "mask_equal") {
            const bool wrongInclusiveSurvives = sampledAlpha > material.alphaCutoff;
            inclusiveCutoffNegctl = wrongInclusiveSurvives != expectedSurvives;
        }
    }
    check(rows == 5, "all five locked alpha rows executed");
    check(sawMode[0] && sawMode[1] && sawMode[2],
          "OPAQUE/BLEND/MASK all covered");
    check(modeSwapNegctl, "NEGCTL MASK/BLEND layer swap fires");
    check(inclusiveCutoffNegctl, "NEGCTL inclusive cutoff discard fires");
    std::printf("[PBR-G2BA] rows=%d checks=%d fails=%d\n",
                rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
