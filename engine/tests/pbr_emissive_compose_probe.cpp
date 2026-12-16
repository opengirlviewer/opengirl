#include "../pbr_emissive_compose.h"

#include <cmath>
#include <cstdio>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int gChecks = 0;
static int gFails = 0;

static bool close(float a, float b) {
    return std::fabs(a - b) <= 1.0e-6f;
}

static bool close3(const PbrEmissiveVec3& a, const PbrEmissiveVec3& b) {
    return close(a.x, b.x) && close(a.y, b.y) && close(a.z, b.z);
}

static PbrEmissiveVec3 subtract(const PbrEmissiveVec3& a,
                                const PbrEmissiveVec3& b) {
    return {a.x - b.x, a.y - b.y, a.z - b.z};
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

static PbrEmissiveVec3 vec(const std::vector<std::string>& row, size_t first) {
    return {std::stof(row.at(first)), std::stof(row.at(first + 1)),
            std::stof(row.at(first + 2))};
}

int main() {
#ifndef PBR_EMISSIVE_ROWS_PATH
    check(false, "PBR_EMISSIVE_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_EMISSIVE_ROWS_PATH);
    check(input.good(), "locked emissive stream opens");
    std::string line;
    std::getline(input, line);
    int rows = 0;
    PbrEmissiveVec3 lightADirect{}, lightAOutput{}, lightAResidual{};
    PbrEmissiveVec3 lightBDirect{}, lightBOutput{}, lightBResidual{};
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 13,
              "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 13) continue;
        ++rows;
        const PbrEmissiveVec3 direct = vec(row, 1);
        const PbrEmissiveVec3 ambient = vec(row, 4);
        const PbrEmissiveVec3 emissive = vec(row, 7);
        const PbrEmissiveVec3 expected = vec(row, 10);
        const PbrEmissiveVec3 output = pbrComposeLitEmission(
            direct, ambient, emissive);
        const PbrEmissiveVec3 knee = pbrApplyEmissiveKnee(emissive);
        const PbrEmissiveVec3 residual = subtract(subtract(output, direct), ambient);
        check(std::isfinite(output.x) && std::isfinite(output.y)
              && std::isfinite(output.z), row[0] + ": finite output");
        check(close3(output, expected), row[0] + ": locked output");
        check(close3(residual, knee), row[0] + ": emissive residual independent");

        if (row[0] == "zero_dark") {
            check(close3(residual, {0.0f, 0.0f, 0.0f}),
                  "zero emissive is dark");
        } else if (row[0] == "below_knee") {
            check(close3(knee, emissive), "below-threshold knee is identity");
        } else if (row[0] == "above_knee") {
            check(close(knee.x / knee.y, emissive.x / emissive.y)
                  && close(knee.y / knee.z, emissive.y / emissive.z),
                  "above-threshold knee preserves hue ratios");
            check(!close3(output,
                          {direct.x + ambient.x + emissive.x,
                           direct.y + ambient.y + emissive.y,
                           direct.z + ambient.z + emissive.z}),
                  "NEGCTL omitted emissive knee fires");
        } else if (row[0] == "light_a") {
            lightADirect = direct;
            lightAOutput = output;
            lightAResidual = residual;
        } else if (row[0] == "light_b") {
            lightBDirect = direct;
            lightBOutput = output;
            lightBResidual = residual;
            const PbrEmissiveVec3 modulated = {
                emissive.x * (1.0f + direct.x),
                emissive.y * (1.0f + direct.y),
                emissive.z * (1.0f + direct.z)};
            check(!close3(pbrComposeLitEmission(direct, ambient, modulated), output),
                  "NEGCTL light-modulated emissive fires");
        }
    }
    check(rows == 5, "all five emissive rows executed");
    check(close3(lightAResidual, lightBResidual),
          "light A/B retains identical emissive residual");
    check(close3(subtract(lightBOutput, lightAOutput),
                 subtract(lightBDirect, lightADirect)),
          "light A/B output delta equals direct-light delta");
    check(noexcept(pbrApplyEmissiveKnee({}))
          && noexcept(pbrComposeLitEmission({}, {}, {})),
          "pure emissive helpers are noexcept");
    std::printf("[PBR-G3ED] rows=%d checks=%d fails=%d\n",
                rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
