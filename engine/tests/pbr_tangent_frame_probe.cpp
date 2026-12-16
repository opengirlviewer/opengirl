#include "../pbr_tangent_frame.h"

#include <cmath>
#include <cstdio>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int gChecks = 0;
static int gFails = 0;

static bool close(float a, float b, float epsilon = 1.0e-5f) {
    return std::fabs(a - b) <= epsilon;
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

static PbrFrameVec3 vec(const std::vector<std::string>& row, size_t first) {
    return {std::stof(row.at(first)), std::stof(row.at(first + 1)),
            std::stof(row.at(first + 2))};
}

static bool finite(const PbrFrameVec3& value) {
    return std::isfinite(value.x) && std::isfinite(value.y)
        && std::isfinite(value.z);
}

int main() {
#ifndef PBR_TANGENT_ROWS_PATH
    check(false, "PBR_TANGENT_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_TANGENT_ROWS_PATH);
    check(input.good(), "locked tangent-frame stream opens");
    std::string line;
    std::getline(input, line);
    int rows = 0;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> row = split(line);
        check(row.size() == 17,
              "row schema: " + (row.empty() ? std::string("empty") : row[0]));
        if (row.size() != 17) continue;
        ++rows;
        const PbrFrameVec3 normal = vec(row, 1);
        const PbrFrameVec3 tangent = vec(row, 4);
        const PbrFrameVec3 bitangent = vec(row, 7);
        const PbrFrameVec3 sample = vec(row, 10);
        const PbrFrameVec3 expected = vec(row, 13);
        const float expectedHandedness = std::stof(row[16]);
        const PbrTangentFrame frame = pbrBuildTangentFrame(
            normal, tangent, bitangent);
        const PbrFrameVec3 world = pbrApplyTangentNormal(frame, sample);

        check(finite(frame.normal) && finite(frame.tangent)
              && finite(frame.bitangent) && finite(world),
              row[0] + ": finite frame and world normal");
        check(close(pbrFrameDot(frame.normal, frame.normal), 1.0f)
              && close(pbrFrameDot(frame.tangent, frame.tangent), 1.0f)
              && close(pbrFrameDot(frame.bitangent, frame.bitangent), 1.0f),
              row[0] + ": unit frame");
        check(close(pbrFrameDot(frame.normal, frame.tangent), 0.0f)
              && close(pbrFrameDot(frame.normal, frame.bitangent), 0.0f)
              && close(pbrFrameDot(frame.tangent, frame.bitangent), 0.0f),
              row[0] + ": orthogonal frame");
        check(close(frame.handedness, expectedHandedness),
              row[0] + ": handedness retained");
        check(close(world.x, expected.x) && close(world.y, expected.y)
              && close(world.z, expected.z),
              row[0] + ": directional world normal");

        if (row[0] == "plus_y") {
            const PbrFrameVec3 inverted = pbrApplyTangentNormal(
                frame, {sample.x, -sample.y, sample.z});
            check(!close(inverted.y, expected.y),
                  "NEGCTL normal-Y inversion fires");
        }
        if (row[0] == "mirrored_plus_y") {
            PbrTangentFrame discarded = frame;
            const PbrFrameVec3 crossNT = pbrFrameCross(
                discarded.normal, discarded.tangent);
            discarded.bitangent = crossNT;
            discarded.handedness = 1.0f;
            const PbrFrameVec3 wrong = pbrApplyTangentNormal(discarded, sample);
            check(!close(wrong.y, expected.y),
                  "NEGCTL discarded handedness fires");
        }
    }
    check(rows == 9, "all nine tangent-frame rows executed");
    check(noexcept(pbrBuildTangentFrame({}, {}, {})),
          "pure tangent-frame helper is noexcept");
    std::printf("[PBR-G3BT] rows=%d checks=%d fails=%d\n",
                rows, gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
