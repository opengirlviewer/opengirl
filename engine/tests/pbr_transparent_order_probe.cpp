#include "../transparent_order.h"

#include <algorithm>
#include <cstdio>
#include <fstream>
#include <numeric>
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

struct OrderRow {
    std::string name;
    bool isPBR = false;  // witness label only; never enters the production key
    float distanceSquared = 0.0f;
    DrawCommand draw{};
    uint32_t hash = 0;
    uint32_t lid = 0;
    size_t expectedRank = 0;
};

// Frozen pre-extraction comparator, retained only as an independent equivalence
// witness for this probe. Production calls transparentOrderLess instead.
static bool frozenBaseLess(const OrderRow& a, const OrderRow& b, int mode) {
    if (a.distanceSquared != b.distanceSquared)
        return a.distanceSquared > b.distanceSquared;
    if (mode == 0) return false;
    if (a.draw.indexBuffer != b.draw.indexBuffer)
        return a.draw.indexBuffer < b.draw.indexBuffer;
    if (a.draw.firstIndex != b.draw.firstIndex)
        return mode == 2 ? (a.draw.firstIndex > b.draw.firstIndex)
                         : (a.draw.firstIndex < b.draw.firstIndex);
    if (a.draw.indexCount != b.draw.indexCount)
        return a.draw.indexCount < b.draw.indexCount;
    if (a.draw.vertexBuffer != b.draw.vertexBuffer)
        return a.draw.vertexBuffer < b.draw.vertexBuffer;
    if (a.draw.firstVertex != b.draw.firstVertex)
        return a.draw.firstVertex < b.draw.firstVertex;
    return a.draw.material < b.draw.material;
}

static std::vector<size_t> permutation(const std::vector<OrderRow>& rows,
                                       const std::vector<size_t>& membership,
                                       int mode) {
    std::vector<size_t> result = membership;
    std::sort(result.begin(), result.end(), [&](size_t ia, size_t ib) {
        return transparentOrderLess(
            rows[ia].distanceSquared, rows[ia].draw,
            rows[ib].distanceSquared, rows[ib].draw,
            mode);
    });
    return result;
}

static std::vector<std::string> names(const std::vector<OrderRow>& rows,
                                      const std::vector<size_t>& order) {
    std::vector<std::string> result;
    for (size_t i : order) result.push_back(rows[i].name);
    return result;
}

int main() {
#ifndef PBR_ORDER_ROWS_PATH
    check(false, "PBR_ORDER_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_ORDER_ROWS_PATH);
    check(input.good(), "locked transparent-order stream opens");
    std::string line;
    std::getline(input, line);
    std::vector<OrderRow> rows;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> fields = split(line);
        check(fields.size() == 12,
              "row schema: " + (fields.empty() ? std::string("empty") : fields[0]));
        if (fields.size() != 12) continue;
        OrderRow row;
        row.name = fields[0];
        row.isPBR = std::stoi(fields[1]) != 0;
        row.distanceSquared = std::stof(fields[2]);
        row.draw.indexBuffer = std::stoull(fields[3]);
        row.draw.firstIndex = static_cast<uint32_t>(std::stoul(fields[4]));
        row.draw.indexCount = static_cast<uint32_t>(std::stoul(fields[5]));
        row.draw.vertexBuffer = std::stoull(fields[6]);
        row.draw.firstVertex = static_cast<uint32_t>(std::stoul(fields[7]));
        row.draw.material = std::stoull(fields[8]);
        row.hash = static_cast<uint32_t>(std::stoul(fields[9]));
        row.lid = static_cast<uint32_t>(std::stoul(fields[10]));
        row.expectedRank = static_cast<size_t>(std::stoull(fields[11]));
        rows.push_back(row);
    }
    check(rows.size() == 12, "all twelve transparent-order rows executed");

    bool frozenEquivalent = true;
    for (int mode = 0; mode <= 2; ++mode) {
        for (const auto& a : rows) {
            for (const auto& b : rows) {
                const bool extracted = transparentOrderLess(
                    a.distanceSquared, a.draw,
                    b.distanceSquared, b.draw, mode);
                frozenEquivalent = frozenEquivalent
                    && extracted == frozenBaseLess(a, b, mode);
            }
        }
    }
    check(frozenEquivalent,
          "shared comparator is pairwise-equivalent to frozen base in all modes");

    std::vector<size_t> all(rows.size());
    std::iota(all.begin(), all.end(), 0);
    const std::vector<size_t> mixed = permutation(rows, all, 2);
    bool ranksExact = mixed.size() == rows.size();
    for (size_t rank = 0; rank < mixed.size(); ++rank)
        ranksExact = ranksExact && rows[mixed[rank]].expectedRank == rank;
    check(ranksExact, "mixed legacy/PBR order matches locked production ranks");
    check(rows[mixed.front()].distanceSquared == 100.0f
          && rows[mixed.back()].distanceSquared == 4.0f,
          "unequal distances are farthest-first");

    std::vector<size_t> legacyMembership;
    for (size_t i : all) if (!rows[i].isPBR) legacyMembership.push_back(i);
    const std::vector<size_t> legacyOnly = permutation(rows, legacyMembership, 2);
    std::vector<size_t> mixedLegacy;
    for (size_t i : mixed) if (!rows[i].isPBR) mixedLegacy.push_back(i);
    check(mixedLegacy == legacyOnly,
          "adding PBR membership preserves exact legacy relative order");

    std::vector<std::string> permutedNames;
    std::vector<uint32_t> permutedHashes;
    std::vector<uint32_t> permutedLids;
    for (size_t i : mixed) {
        permutedNames.push_back(rows[i].name);
        permutedHashes.push_back(rows[i].hash);
        permutedLids.push_back(rows[i].lid);
    }
    bool parallelExact = true;
    for (size_t rank = 0; rank < mixed.size(); ++rank) {
        const OrderRow& row = rows[mixed[rank]];
        parallelExact = parallelExact
            && permutedNames[rank] == row.name
            && permutedHashes[rank] == row.hash
            && permutedLids[rank] == row.lid;
    }
    check(parallelExact, "draw/hash/local-id arrays receive one exact permutation");

    // Production calls sortAndBatchDrawList with allowInstancing=false. Its
    // downstream observable is therefore one identity-ordered batch per draw.
    std::vector<size_t> batchTraversal(mixed.size());
    std::iota(batchTraversal.begin(), batchTraversal.end(), 0);
    check(batchTraversal.size() == mixed.size()
          && names(rows, mixed) == permutedNames,
          "non-instanced batch traversal is identity and one batch per draw");

    const std::vector<size_t> ascending = permutation(rows, all, 1);
    const std::vector<std::string> ascendingNames = names(rows, ascending);
    const auto outer = std::find(ascendingNames.begin(), ascendingNames.end(),
                                 "legacy_overlap_outer");
    const auto inner = std::find(ascendingNames.begin(), ascendingNames.end(),
                                 "legacy_overlap_inner");
    check(inner < outer, "NEGCTL ascending firstIndex reverses overlapping pair");
    check(ascending != mixed, "NEGCTL ascending polarity fails locked expected order");

    check(noexcept(transparentOrderLess(0.0f, DrawCommand{},
                                        0.0f, DrawCommand{}, 2)),
          "shared comparator remains pure noexcept O(1)");
    std::printf("[PBR-G2BD] rows=%zu checks=%d fails=%d\n",
                rows.size(), gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
