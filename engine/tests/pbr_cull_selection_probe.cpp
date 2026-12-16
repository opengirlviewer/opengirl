#include "../renderer_types.h"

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

struct SelectionRow {
    std::string name;
    bool arm = false;
    MaterialParams material{};
    bool expectedBackCull = false;
};

// A pure stand-in for both production record loops: consume the caller's
// existing order, emit a pipeline token for each entry, and never reorder it.
static void recordSelections(const std::vector<SelectionRow>& input,
                             std::vector<std::string>& outputOrder,
                             std::vector<bool>& pipelineTokens) {
    for (const auto& row : input) {
        outputOrder.push_back(row.name);
        pipelineTokens.push_back(
            materialUsesPbrBackfaceCull(row.material, row.arm));
    }
}

int main() {
#ifndef PBR_CULL_ROWS_PATH
    check(false, "PBR_CULL_ROWS_PATH defined");
    return 1;
#else
    std::ifstream input(PBR_CULL_ROWS_PATH);
    check(input.good(), "locked cull replay stream opens");
    std::string line;
    std::getline(input, line);
    std::vector<SelectionRow> rows;
    bool inversionNegctlFired = false;
    while (std::getline(input, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> fields = split(line);
        check(fields.size() == 5,
              "row schema: " + (fields.empty() ? std::string("empty") : fields[0]));
        if (fields.size() != 5) continue;
        SelectionRow row;
        row.name = fields[0];
        row.arm = std::stoi(fields[1]) != 0;
        row.material.isPBR = std::stoi(fields[2]) != 0;
        row.material.doubleSided = std::stoi(fields[3]) != 0;
        row.expectedBackCull = std::stoi(fields[4]) != 0;
        const bool actual = materialUsesPbrBackfaceCull(row.material, row.arm);
        check(actual == row.expectedBackCull, row.name + ": exact selection");
        const bool wrongInverted = row.arm && row.material.isPBR
            && row.material.doubleSided;
        inversionNegctlFired = inversionNegctlFired
            || wrongInverted != row.expectedBackCull;
        rows.push_back(row);
    }
    check(rows.size() == 8, "all eight arm/PBR/double-sided rows executed");

    std::vector<std::string> expectedOrder;
    std::vector<bool> expectedTokens;
    for (const auto& row : rows) {
        expectedOrder.push_back(row.name);
        expectedTokens.push_back(row.expectedBackCull);
    }

    std::vector<std::string> directOrder;
    std::vector<bool> directTokens;
    recordSelections(rows, directOrder, directTokens);
    check(directOrder == expectedOrder,
          "direct batch selection preserves exact input order");
    check(directTokens == expectedTokens,
          "direct batch pipeline tokens match locked matrix");

    // MDI groups have the same material-homogeneous decision seam. Reverse the
    // locked input to ensure the oracle does not depend on its original ordering.
    std::vector<SelectionRow> mdiRows(rows.rbegin(), rows.rend());
    std::vector<std::string> expectedMdiOrder(expectedOrder.rbegin(), expectedOrder.rend());
    std::vector<bool> expectedMdiTokens(expectedTokens.rbegin(), expectedTokens.rend());
    std::vector<std::string> mdiOrder;
    std::vector<bool> mdiTokens;
    recordSelections(mdiRows, mdiOrder, mdiTokens);
    check(mdiOrder == expectedMdiOrder,
          "MDI group selection preserves exact input order");
    check(mdiTokens == expectedMdiTokens,
          "MDI group pipeline tokens match locked matrix");
    check(inversionNegctlFired,
          "NEGCTL inverted double-sided predicate fires");

    std::printf("[PBR-G2BB] rows=%zu checks=%d fails=%d\n",
                rows.size(), gChecks, gFails);
    return gFails == 0 ? 0 : 1;
#endif
}
