// The ground's four pictures lie where Second Life shows them (sl_ground_mix.h). CPU only: no engine library, no Vulkan.
// --old = the mix by plain height we had before (must FAIL), --neg = north and east swapped (must FAIL).
#include "sl_ground_mix.h"
#include "ground_mix_vectors.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <vector>

using namespace slground;

static int g_checks = 0, g_fails = 0;
static void check(bool ok, const char* what, double value) {
    ++g_checks;
    if (!ok) ++g_fails;
    std::printf("%s %s (%.5f)\n", ok ? "ok  " : "FAIL", what, value);
}

// The same three lines as lowerShare / secondLifeGround in shaders/terrain_gbuffer.frag.
static float lowerShare(float u, const uint8_t e[4]) {
    const float d = u - e[0] / 255.0f;
    const float x = std::clamp(d < 0.0f ? d / (e[1] / 255.0f) : d / (e[2] / 255.0f), -1.0f, 1.0f);
    return 0.5f - 0.5f * (x * (1.5f - 0.5f * x * x));
}
static void newShares(float t, const uint8_t e[4], float w[4]) {
    const float lowPair = lowerShare(t - 1.0f, e), low = lowerShare(t, e), high = lowerShare(t - 2.0f, e);
    w[0] = lowPair * low; w[1] = lowPair * (1.0f - low); w[2] = (1.0f - lowPair) * high; w[3] = (1.0f - lowPair) * (1.0f - high);
}
static void oldShares(const Region& r, float height, float w[4]) {
    float s = 0.0f, g = 0.0f;
    for (int i = 0; i < 4; i++) { s += r.start[i] * 0.25f; g += r.range[i] * 0.25f; }
    const float t = std::clamp((height + 0.1f - s) * 3.0f / g, 0.0f, 3.0f);
    for (int i = 0; i < 4; i++) w[i] = std::max(1.0f - std::fabs(t - static_cast<float>(i)), 0.0f);
}

int main(int argc, char** argv) {
    const bool old = argc > 1 && std::strcmp(argv[1], "--old") == 0;
    const bool neg = argc > 1 && std::strcmp(argv[1], "--neg") == 0;

    // 1. Places on the grid: the metres added, the place on the scale, the soft edge, the four shares.
    double worstPlace = 0.0, worstWobble = 0.0, worstEdge = 0.0, worstShare = 0.0, sumShare = 0.0;
    int n = 0;
    std::vector<Cell> cells;
    for (const GroundVector& v : kGroundVectors) {
        Region r;
        for (int i = 0; i < 4; i++) { r.start[i] = v.start[i]; r.range[i] = v.range[i]; }
        r.globalX = neg ? v.globalY : v.globalX;
        r.globalY = neg ? v.globalX : v.globalY;
        buildCells(r.globalX, r.globalY, cells);
        const int column = kPoints - 1 - v.north, row = kPoints - 1 - v.east;   // the engine's ground grid
        float uv[2] = {};
        uint8_t colour[4] = {}, want[4] = {};
        vertexMix(r, cells, neg ? row : column, neg ? column : row, v.height, uv, colour);
        edgeBytes(v.pick, want);
        float w[4];
        if (old) oldShares(r, v.height, w); else newShares(uv[0], colour, w);
        double off = 0.0;
        for (int i = 0; i < 4; i++) off = std::max(off, static_cast<double>(std::fabs(w[i] - v.share[i])));
        worstShare = std::max(worstShare, off);
        sumShare += off;
        ++n;
        if (old) continue;
        worstWobble = std::max(worstWobble, static_cast<double>(std::fabs(cells[static_cast<size_t>(v.north) * kPoints + v.east].wobble - v.wobble)));
        worstPlace = std::max(worstPlace, static_cast<double>(std::fabs(uv[0] - v.place)));
        for (int i = 0; i < 4; i++) worstEdge = std::max(worstEdge, std::fabs(static_cast<double>(colour[i]) - want[i]));
    }
    check(n == 48, "places read", n);
    check(worstWobble < 1e-3, "metres added to the height, worst", worstWobble);
    check(worstPlace < 1e-3, "place on the scale of the four pictures, worst", worstPlace);
    check(worstEdge <= 12.0, "shape of the soft edge, worst (of 255)", worstEdge);
    check(sumShare / n < 0.06, "the four shares, average difference", sumShare / n);
    check(worstShare < 0.20, "the four shares, worst difference", worstShare);

    // 2. The pattern runs on across the border to the east and to the north.
    std::vector<Cell> here, east, north;
    buildCells(994 * 256, 998 * 256, here);
    buildCells(995 * 256, 998 * 256, east);
    buildCells(994 * 256, 999 * 256, north);
    int broken = 0;
    for (int i = 0; i < kPoints; i++) {
        const Cell &a = here[static_cast<size_t>(i) * kPoints + 256], &b = east[static_cast<size_t>(i) * kPoints];
        const Cell &c = here[static_cast<size_t>(256) * kPoints + i], &d = north[i];
        if (a.wobble != b.wobble || std::memcmp(a.edge, b.edge, 4) != 0) ++broken;
        if (c.wobble != d.wobble || std::memcmp(c.edge, d.edge, 4) != 0) ++broken;
    }
    check(broken == 0, "points on the border that differ between the two regions", broken);

    // 3. Which corner is which: 10 = east, 01 = north. Height 40, nothing added.
    Region r;
    const float start[4] = {10.0f, 20.0f, 30.0f, 40.0f};
    for (int i = 0; i < 4; i++) { r.start[i] = start[i]; r.range[i] = 80.0f; }
    check(std::fabs(placeOnScale(r, 0, 0, 40.0f, 0.0f) - 1.5f) < 1e-5f, "south-west corner", placeOnScale(r, 0, 0, 40.0f, 0.0f));
    check(std::fabs(placeOnScale(r, 0, 256, 40.0f, 0.0f) - 1.0f) < 1e-5f, "north-west corner", placeOnScale(r, 0, 256, 40.0f, 0.0f));
    check(std::fabs(placeOnScale(r, 256, 0, 40.0f, 0.0f) - 0.5f) < 1e-5f, "south-east corner", placeOnScale(r, 256, 0, 40.0f, 0.0f));
    check(std::fabs(placeOnScale(r, 256, 256, 40.0f, 0.0f)) < 1e-5f, "north-east corner", placeOnScale(r, 256, 256, 40.0f, 0.0f));

    // 4. A range of 0 or below never gives a number outside 0 .. 3.
    int bad = 0;
    for (float g : {0.0f, -5.0f, 1e-30f})
        for (float h : {-100.0f, 10.0f, 100.0f}) {
            for (int i = 0; i < 4; i++) { r.start[i] = 10.0f; r.range[i] = g; }
            const float t = placeOnScale(r, 100, 100, h, 0.0f);
            if (!(t >= 0.0f && t <= 3.0f)) ++bad;
        }
    check(bad == 0, "numbers outside 0 .. 3 with a broken range", bad);

    // 5. Where the pictures start: 994 * 256 = 254464 = 21205 pictures of 12 m + 4 m; 998 * 256 = 255488 = 21290 + 8 m.
    r.globalX = 994 * 256; r.globalY = 998 * 256;
    float o[2];
    pictureOffset(r, o);
    check(std::fabs(o[0] - 4.0f / 12.0f) < 1e-6f && std::fabs(o[1] + 8.0f / 12.0f) < 1e-6f, "where the pictures start", o[0]);

    std::printf("ground-mix-cpp-selftest%s: %s %d/%d\n", old ? " --old" : neg ? " --neg" : "", g_fails ? "FAIL" : "PASS", g_checks - g_fails, g_checks);
    return g_fails ? 1 : 0;
}
