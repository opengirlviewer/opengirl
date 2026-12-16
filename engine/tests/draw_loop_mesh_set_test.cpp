/* DRAWLOOP correctness fixture. Independent ordered-map reference, EPS=0.
 * No renderer, resource lifetime, timing loop, or job pool is involved.
 * --negctl deliberately fails the same byte comparator used by clean cases.
 */
#include "draw_loop_mesh_set.h"

#include <array>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <vector>

using Key = std::array<uint8_t, 16>;
static_assert(sizeof(Key) == 16, "fixture key layout");
static unsigned checks = 0;

static void require(bool ok, const char* what) {
    ++checks;
    if (!ok) {
        std::fprintf(stderr, "[DRAWLOOP-SELFTEST] FAIL: %s\n", what);
        std::exit(1);
    }
}

static bool sameBytes(const std::vector<Key>& a, const std::vector<Key>& b) {
    return a.size() == b.size()
        && (a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(Key)) == 0);
}

static std::vector<Key> checkCase(const std::vector<Key>& input) {
    const auto frozen = input;
    std::map<Key, uint32_t> reference;
    for (uint32_t i = 0; i < input.size(); ++i) reference[input[i]] = i;
    const uint32_t count = static_cast<uint32_t>(input.size());
    constexpr uint32_t guard = 0xf17eae39u;
    std::vector<uint32_t> out(input.size() + 2, guard);
    uint32_t n = guard;
    require(drawloop_mesh_set_run(reinterpret_cast<const uint8_t*>(input.data()), count,
                                  out.data() + 1, count, &n) == 1, "accepted input");
    require(n == reference.size(), "unique count");
    require(out.front() == guard && out.back() == guard, "output bounds");
    require(sameBytes(input, frozen), "frozen input unchanged");
    std::vector<Key> actual, expected;
    uint32_t k = 0;
    for (const auto& pair : reference) {
        require(out[k + 1] < count, "valid input index");
        require(out[k + 1] == pair.second, "last duplicate representative");
        actual.push_back(input[out[k + 1]]);
        expected.push_back(pair.first);
        ++k;
    }
    require(sameBytes(actual, expected), "ordered full-byte identity EPS=0");
    for (size_t i = 1; i < actual.size(); ++i)
        require(actual[i - 1] < actual[i], "strict sorted distinct output");
    if (!expected.empty()) {
        auto bad = expected;
        bad[0][15] ^= 1;
        require(!sameBytes(actual, bad), "byte perturbation detected");
        bad = expected;
        bad.pop_back();
        require(!sameBytes(actual, bad), "count perturbation detected");
        if (expected.size() > 1) {
            bad = expected;
            const auto first = bad.front();
            bad.front() = bad.back();
            bad.back() = first;
            require(!sameBytes(actual, bad), "order perturbation detected");
        }
    } else {
        require(!sameBytes(actual, std::vector<Key>(1)), "empty NEGCTL has power");
    }
    return actual;
}

int main(int argc, char** argv) {
    require(argc == 1 || (argc == 2 && std::strcmp(argv[1], "--negctl") == 0),
            "usage: drawloop-mesh-set-selftest [--negctl]");
    require(drawloop_mesh_set_abi() == 65552u, "version/key/index ABI");
    uint32_t n = 99;
    require(drawloop_mesh_set_run(nullptr, 0, nullptr, 0, &n) == 1 && n == 0,
            "null empty input");
    require(drawloop_mesh_set_run(nullptr, 0, nullptr, 0, nullptr) == 0,
            "null result-count refused");
    checkCase({});
    checkCase({Key{}});
    checkCase(std::vector<Key>(1025));
    std::vector<Key> keys;
    for (size_t byte = 0; byte < 16; ++byte) {
        for (uint8_t value : {uint8_t(1), uint8_t(127), uint8_t(128), uint8_t(255)}) {
            Key key{};
            key[byte] = value;
            keys.push_back(key);
            keys.push_back(key);
        }
    }
    checkCase(keys);
    uint32_t rng = 0x9a13b45du;
    for (size_t i = 0; i < 4097; ++i) {
        Key key{};
        for (auto& b : key) {
            rng = rng * 1664525u + 1013904223u;
            b = static_cast<uint8_t>(rng >> 24);
        }
        keys.push_back(key);
        if (i % 7 == 0) keys.push_back(keys[i / 2]);
    }
    const auto actual = checkCase(keys);
    checkCase(actual); // already sorted
    checkCase(std::vector<Key>(actual.rbegin(), actual.rend()));

    uint32_t output[3] = {0xdeadbeefu, 0xdeadbeefu, 0xdeadbeefu};
    const uint32_t original[3] = {output[0], output[1], output[2]};
    const auto* input = reinterpret_cast<const uint8_t*>(keys.data());
    n = 99;
    require(drawloop_mesh_set_run(input, 2, output, 1, &n) == 0 && n == 0,
            "short capacity refused");
    require(std::memcmp(output, original, sizeof(output)) == 0, "refusal writes no indices");
    require(drawloop_mesh_set_run(nullptr, 1, output, 3, &n) == 0 && n == 0,
            "null nonempty input refused");
    require(drawloop_mesh_set_run(input, 1, nullptr, 1, &n) == 0 && n == 0,
            "null nonempty output refused");

    if (argc == 2) {
        auto reference = actual;
        reference[0][0] ^= 1;
        const bool equal = sameBytes(actual, reference);
        std::fprintf(stderr, "[DRAWLOOP-SELFTEST] NEGCTL %s EPS=0 bytes=%zu\n",
                     equal ? "MISSED" : "DRIFT", actual.size() * sizeof(Key));
        return equal ? 0 : 1; // gate expects nonzero and DRIFT
    }
    std::printf("[DRAWLOOP-SELFTEST] PASS checks=%u EPS=0 nonemptyBytes=%zu\n",
                checks, actual.size() * sizeof(Key));
    return 0;
}
