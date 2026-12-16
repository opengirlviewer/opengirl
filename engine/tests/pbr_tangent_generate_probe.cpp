#include "../pbr_tangent_generate.h"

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
#ifndef PBR_TANGENT_GENERATE_ROWS_PATH
    check(false, "PBR_TANGENT_GENERATE_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_TANGENT_GENERATE_ROWS_PATH);
    check(input.good(), "locked tangent-generator stream opens");
    std::string line;
    std::getline(input, line);
    int rows = 0;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 9,
              "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 9) continue;
        ++rows;
        const PbrGenVec3 p0{0.0f, 0.0f, 0.0f};
        const PbrGenVec3 p1{1.0f, 0.0f, 0.0f};
        const PbrGenVec3 p2{0.0f, 1.0f, 0.0f};
        const PbrGenVec2 uv0{0.0f, 0.0f};
        const PbrGenVec2 uv1{std::stof(row[1]), std::stof(row[2])};
        const PbrGenVec2 uv2{std::stof(row[3]), std::stof(row[4])};
        const PbrTriangleTangents derivatives = pbrTriangleTangents(
            p0, p1, p2, uv0, uv1, uv2);
        const PbrGeneratedTangent tangent = pbrFinalizeGeneratedTangent(
            {0.0f, 0.0f, 1.0f}, derivatives.tangent,
            derivatives.bitangent);
        const float expectedX = std::stof(row[5]);
        const float expectedY = std::stof(row[6]);
        const float expectedZ = std::stof(row[7]);
        const float expectedW = std::stof(row[8]);
        check(std::isfinite(tangent.x) && std::isfinite(tangent.y)
              && std::isfinite(tangent.z) && std::isfinite(tangent.w),
              row[0] + ": finite tangent");
        check(close(tangent.x, expectedX) && close(tangent.y, expectedY)
              && close(tangent.z, expectedZ) && close(tangent.w, expectedW),
              row[0] + ": exact locked tangent");
        if (row[0] == "mirrored_u") {
            check(!close(1.0f, expectedW),
                  "NEGCTL forced-positive mirrored handedness fires");
            const PbrTriangleTangents standard = pbrTriangleTangents(
                p0, p1, p2, uv0, {1.0f, 0.0f}, uv2);
            const PbrGeneratedTangent wrong = pbrFinalizeGeneratedTangent(
                {0.0f, 0.0f, 1.0f}, standard.tangent,
                standard.bitangent);
            check(!close(wrong.x, expectedX),
                  "NEGCTL non-mirrored U fires");
        }
    }
    check(rows == 3, "all three tangent-generator rows executed");
    check(noexcept(pbrTriangleTangents({}, {}, {}, {}, {}, {}))
          && noexcept(pbrFinalizeGeneratedTangent({}, {}, {})),
          "pure tangent generator helpers are noexcept");
    std::printf("[PBR-G3CG] rows=%d checks=%d fails=%d\n",
                rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
