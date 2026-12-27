// Fewer triangles, with both sides of every seam going together. The rule and its cases stand in mesh_simplify_seams.h.
//
// How it works:
//   1. Points on one spot are found, and at every edge the triangles that belong together; so each side of a triangle knows its mate.
//   2. The corners around a spot that hang together from side to side become one place. Inside a place the corners with one UV and
//      material are a chart, those with one normal a shade.
//   3. Every place gets the planes of its original triangles, every chart their UVs as a function of the position.
//   4. The cheapest edge collapses, the edges around it get new prices, and so on.
//
// Everything is calculated in a model of size 1 (its diagonal), so that no number in here depends on the units.

#include "mesh_simplify_seams.h"

#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstring>
#include <limits>
#include <queue>
#include <unordered_map>

namespace {

#ifndef SEAM_PLANT
#define SEAM_PLANT 0      // the test compiles this file again with 1 to 13: mistakes that it has to notice
#endif
constexpr int kPlant = SEAM_PLANT;

struct V3 { double x = 0, y = 0, z = 0; };
inline V3 operator+(const V3& a, const V3& b) { return {a.x + b.x, a.y + b.y, a.z + b.z}; }
inline V3 operator-(const V3& a, const V3& b) { return {a.x - b.x, a.y - b.y, a.z - b.z}; }
inline V3 operator*(const V3& a, double s) { return {a.x * s, a.y * s, a.z * s}; }
inline double dot(const V3& a, const V3& b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
inline V3 cross(const V3& a, const V3& b) { return {a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x}; }
inline double length(const V3& a) { return std::sqrt(dot(a, a)); }
inline V3 unit(const V3& a) { const double l = length(a); return l > 0 ? a * (1 / l) : V3{0, 0, 1}; }

constexpr double kNone = std::numeric_limits<double>::infinity();      // no limit
constexpr double kSameSpot = 1e-6;                     // points nearer to each other than this are on one spot
constexpr double kSameUv = 1e-5;
constexpr double kSameNormal = 0.9998476951563913;     // one degree
constexpr double kNeedle = 1e-10;                      // a height below 1 / 100,000 (this is the square) of the longest side
constexpr double kTexels = 1024.0;                     // a triangle that shows one spot of the texture: 1 / this counts like the whole model
constexpr double kShare = 0.1;                         // of the average error, added to the largest one
constexpr double kShort = kPlant == 12 ? 0 : 1e-12;                  // for each plane and triangle a place stands for: of two that cost nothing, the one with less goes
constexpr double kRim = 10.0;                          // weight of the planes along an open rim when a new spot is looked for
constexpr size_t kMany = 40;                           // a place with more triangles does not get all its edges priced again each time
constexpr size_t kStacked = 64;                        // nobody sorts more triangles than this at one edge; they stay
constexpr size_t kHub = 256;                           // two places with more triangles than this wait until their neighbours have gone

enum Mark { kUv = 1, kHard = 2, kOpen = 4 };           // what the two triangles at an edge differ in; kOpen = there is only one
enum Kind { kInner, kLine, kBorder, kHeld };           // no marked edge; two of the same mark; two open ones; anything else

using Three = std::array<int32_t, 3>;
using Quadric = std::array<double, 10>;

struct Plane { double x, y, z, d, weight; };
struct Field { double u[4], v[4], metres, area; };     // u = x y z 1 . u[], the same for v; metres for one UV; area 0 = there is none

// Of all original triangles a chart (a shade) has taken in: the sums of their fields, and what it shows now.
struct Chart { double sum[9] = {}; double u = 0, v = 0; uint32_t from = 0; std::vector<int32_t> triangles; };
struct Shade { double sum[13] = {}; V3 n; };

// How a triangle lies now, and how it lay at first. n: e1 x e2, twice as long as its area is large; first: length 1, 0 0 0 = it was a needle.
struct Look { V3 n; double length = 0; V3 first; bool needle = true, had = false; };

struct Entry { double price; int32_t u, v; uint32_t uVersion, vVersion; };
inline bool sameEntry(const Entry& a, const Entry& b) { return a.price == b.price && a.u == b.u && a.v == b.v && a.uVersion == b.uVersion && a.vVersion == b.vVersion; }
struct Later {                                         // a total order, so that equal prices always go in the same order
    bool operator()(const Entry& a, const Entry& b) const {
        if (a.price != b.price) return a.price > b.price;
        if (a.u != b.u) return a.u > b.u;
        if (a.v != b.v) return a.v > b.v;
        if (a.uVersion != b.uVersion) return a.uVersion > b.uVersion;
        return a.vVersion > b.vVersion;
    }
};

inline int32_t after(int32_t c) { return c % 3 < 2 ? c + 1 : c - 2; }     // the next corner of the same triangle

inline bool needle(const V3& e1, const V3& e2, double twiceArea) {
    const V3 e3 = e2 - e1;
    const double longest = std::max(std::max(dot(e1, e1), dot(e2, e2)), dot(e3, e3));
    return twiceArea * twiceArea <= kNeedle * (longest * longest);
}

// How far the direction (x, y) is turned from (1, 0), 0 to 4 for once around: the order of the angles. Only + - and /, so that every machine
// gets the same digits; the library behind atan2 picks its code by the processor.
inline double turnOf(double x, double y) {
    const double s = std::fabs(x) + std::fabs(y);
    if (!(s > 0)) return 0;
    const double t = 1 - x / s;
    return y >= 0 ? t : 4 - t;
}

// As the output has it: what was near the end of the range can be a little beyond it now. And there is only one zero.
inline float written(double x) {
    constexpr double most = std::numeric_limits<float>::max();
    return (float)std::min(most, std::max(-most, x)) + 0.0f;
}

int32_t rootOf(std::vector<int32_t>& up, int32_t i) {
    while (up[(size_t)i] != i) {
        up[(size_t)i] = up[(size_t)up[(size_t)i]];
        i = up[(size_t)i];
    }
    return i;
}

void unite(std::vector<int32_t>& up, int32_t i, int32_t j) {
    i = rootOf(up, i);
    j = rootOf(up, j);
    if (i != j) up[(size_t)std::max(i, j)] = std::min(i, j);
}

// Where the sum of the squares is lowest; along directions it does not care about, as near as possible to the middle.
bool lowest(const Quadric& q, const V3& middle, V3& out) {
    const double k = 1e-4 * (q[0] + q[4] + q[7]) + 1e-30;
    const double a = q[0] + k, b = q[1], c = q[2], d = q[4] + k, e = q[5], f = q[7] + k;
    const double x = k * middle.x - q[3], y = k * middle.y - q[6], z = k * middle.z - q[8];
    const double det = a * (d * f - e * e) - b * (b * f - e * c) + c * (b * e - d * c);
    if (!(det > 0)) return false;
    out.x = (x * (d * f - e * e) - b * (y * f - e * z) + c * (y * e - d * z)) / det;
    out.y = (a * (y * f - e * z) - x * (b * f - e * c) + c * (b * z - y * c)) / det;
    out.z = (a * (d * z - y * e) - b * (b * z - y * c) + x * (b * e - d * c)) / det;
    return std::isfinite(out.x) && std::isfinite(out.y) && std::isfinite(out.z);
}

} // namespace

struct SeamSimplifier::State {
    SimplifyParams params;
    SimplifyStats  stats;
    bool   good = false;
    double turn = 0.3, limit = kNone;  // of the cosine; of the price, in a model of size 1
    V3     centre;
    double size = 1;

    // The input. After findSpots() all points of one spot have the same position.
    std::vector<V3>      point, normal;
    std::vector<double>  uv;           // u v for each point
    std::vector<int32_t> spot;
    std::vector<Three>   corner;       // of each triangle its three points
    std::vector<int32_t> material;

    // Of each triangle its three places, charts and shades. A side goes by the corner it starts from: 3 * triangle + 0, 1 or 2.
    std::vector<Three>   tri, chart, shade;
    std::vector<int32_t> mate;         // of each side the one beside it, -1 = none
    std::vector<uint8_t> alive;
    std::vector<Look>    look;
    std::vector<Field>   field;
    uint32_t             left = 0;     // triangles

    // Of each place.
    std::vector<V3>                   at;
    std::vector<std::vector<int32_t>> fan, planes;     // its triangles; the original planes it stands for, sorted
    std::vector<Quadric>              quadric;
    std::vector<uint32_t>             version;
    std::vector<uint8_t>              live, kind, border, stays;
    std::vector<Plane>                plane;
    std::vector<Chart>                charts;
    std::vector<Shade>                shades;

    std::priority_queue<Entry, std::vector<Entry>, Later> heap;
    std::vector<uint8_t> touched;      // of each place: something at it has changed since its edges had their last price,
    std::vector<int32_t> changed;      // and all of these in a row
    bool pricing = false;              // these edges are getting their price; nothing goes before that is done:
    std::vector<int32_t> round;        // of these places,
    size_t nextPlace = 0;              // from here on,
    std::vector<int32_t> waiting;      // after these neighbours of the one before it
    uint32_t steps = 0;

    // For the test only: corners that a planted mistake has left behind.
    std::vector<V3>      behind;
    std::vector<int32_t> behindAt;

    // ------------------------------------------------------------------------------------------ scratch

    std::vector<uint32_t> seen;        // of each place: when it was last met
    uint32_t              now = 0;
    std::vector<int32_t>  ringA, ringB, merged;

    struct Member { int32_t id, place; };
    struct Group { int32_t root = 0; int count = 0; Member member[3]; };
    struct Groups { std::vector<Group> list; size_t count = 0; std::vector<uint32_t> met; std::vector<int32_t> where; uint32_t time = 0; };
    Groups chartGroups, shadeGroups;

    // How the charts (shades) of two places come together: at most one pair for each of the two triangles that go.
    struct Join {
        int32_t from[2] = {-1, -1}, to[2] = {-1, -1};
        int count = 0;
        int32_t operator()(int32_t c) const {
            for (bool again = true; again;) {
                again = false;
                for (int i = 0; i < count; ++i)
                    if (from[i] == c) { c = to[i]; again = true; }
            }
            return c;
        }
    };

    // ------------------------------------------------------------------------------------------ 1. what hangs together

    int32_t spotOf(int32_t c) const { return spot[(size_t)corner[(size_t)(c / 3)][(size_t)(c % 3)]]; }
    int32_t pointOf(int32_t c) const { return corner[(size_t)(c / 3)][(size_t)(c % 3)]; }

    // Exporters write the same point with different last digits: whatever lies within a millionth of the size is one spot.
    void findSpots() {
        struct Cell {
            int64_t x, y, z;
            bool operator==(const Cell& o) const { return x == o.x && y == o.y && z == o.z; }
        };
        struct Hash {
            size_t operator()(const Cell& c) const {
                uint64_t h = (uint64_t)c.x * 0x9E3779B97F4A7C15ull ^ (uint64_t)c.y * 0xC2B2AE3D27D4EB4Full ^ (uint64_t)c.z * 0x165667B19E3779F9ull;
                h ^= h >> 32;
                return (size_t)(h * 0x9FB21C651E98DF25ull);
            }
        };
        constexpr double side = 8 * kSameSpot;         // a cell has room for a few hundred spots only, whatever the model looks like
        std::unordered_map<Cell, std::vector<int32_t>, Hash> cells;
        cells.reserve(point.size());
        std::vector<int32_t> firstOf;                  // of each spot the point that found it
        spot.assign(point.size(), -1);
        for (size_t i = 0; i < point.size(); ++i) {
            const V3 p = point[i];
            int32_t found = -1;
            auto cell = [&](double v) { return (int64_t)std::floor(v / side); };
            for (int64_t x = cell(p.x - kSameSpot); x <= cell(p.x + kSameSpot); ++x)
                for (int64_t y = cell(p.y - kSameSpot); y <= cell(p.y + kSameSpot); ++y)
                    for (int64_t z = cell(p.z - kSameSpot); z <= cell(p.z + kSameSpot); ++z) {
                        const auto it = cells.find(Cell{x, y, z});
                        if (it == cells.end()) continue;
                        for (int32_t k : it->second)
                            if ((found < 0 || k < found) && length(point[(size_t)firstOf[(size_t)k]] - p) <= kSameSpot) found = k;
                    }
            if (found < 0) {
                found = (int32_t)firstOf.size();
                firstOf.push_back((int32_t)i);
                cells[Cell{cell(p.x), cell(p.y), cell(p.z)}].push_back(found);
            }
            spot[i] = found;
        }
        for (size_t i = 0; i < point.size(); ++i) point[i] = point[(size_t)firstOf[(size_t)spot[i]]];
    }

    bool nearUv(int32_t i, int32_t j) const {
        const size_t a = 2 * (size_t)pointOf(i), b = 2 * (size_t)pointOf(j);
        return std::fabs(uv[a] - uv[b]) <= kSameUv && std::fabs(uv[a + 1] - uv[b + 1]) <= kSameUv;
    }

    bool nearNormal(int32_t i, int32_t j) const { return dot(normal[(size_t)pointOf(i)], normal[(size_t)pointOf(j)]) >= kSameNormal; }

    // Which triangles belong together at one edge; the sides that start or end there come in, pairs go out. Two always belong together. Of
    // more, first those that use the same two points; the rest by a look around the edge: from a triangle turn towards its back; the first
    // one that comes the other way bounds the same solid. False: some are left over, and the points of this edge have to stay.
    bool partners(const std::vector<int32_t>& sides, std::vector<std::array<int32_t, 2>>& out) const {
        out.clear();
        if (sides.size() == 1) return true;
        if (sides.size() == 2) {
            out.push_back({sides[0], sides[1]});
            return true;
        }
        if (sides.size() > kStacked) return false;
        std::vector<int32_t> rest = sides;
        for (int32_t c : sides) {
            if (std::find(rest.begin(), rest.end(), c) == rest.end()) continue;
            const int32_t a = pointOf(c), b = pointOf(after(c));
            int back = 0, same = 0;
            int32_t other = -1;
            for (int32_t d : rest) {
                if (d == c) continue;
                if (pointOf(d) == b && pointOf(after(d)) == a) { ++back; other = d; }
                if (pointOf(d) == a && pointOf(after(d)) == b) ++same;
            }
            if (back != 1 || same != 0) continue;
            out.push_back({c, other});
            rest.erase(std::find(rest.begin(), rest.end(), c));
            rest.erase(std::find(rest.begin(), rest.end(), other));
        }
        if (rest.empty()) return true;
        if (rest.size() == 2) {
            out.push_back({rest[0], rest[1]});
            return true;
        }
        int32_t lowestSpot = spotOf(rest[0]);
        for (int32_t c : rest) lowestSpot = std::min(lowestSpot, spotOf(c));
        std::vector<int32_t> go, come;
        for (int32_t c : rest) (spotOf(c) == lowestSpot ? go : come).push_back(c);
        if (go.size() != come.size()) return false;
        struct Frame { V3 n, d; };                     // the normal, and the way into the triangle square to the edge
        auto frame = [&](int32_t c) {
            const V3 a = point[(size_t)pointOf(c)], e = point[(size_t)pointOf(after(c))] - a;
            const V3 n = unit(cross(e, point[(size_t)pointOf(after(after(c)))] - a));
            return Frame{n, unit(cross(n, e))};
        };
        std::vector<Frame> comes;
        for (int32_t e : come) comes.push_back(frame(e));
        std::vector<std::array<int32_t, 2>> found;
        std::vector<uint8_t> taken(come.size(), 0);
        for (int32_t c : go) {
            const Frame one = frame(c);
            double best = 0;
            size_t with = 0;
            int least = 0;
            for (size_t i = 0; i < come.size(); ++i) {
                double turned = turnOf(dot(one.d, comes[i].d), -dot(one.n, comes[i].d));
                if (!(turned > 1e-6)) turned += 4;
                // Several layers at one angle: nobody is taken twice, and the one of the same material comes first. Of equal ones the lowest number.
                const int odd = kPlant == 13 ? 0 : 2 * taken[i] + (material[(size_t)(c / 3)] != material[(size_t)(come[i] / 3)] ? 1 : 0);
                if (i > 0 && !(turned < best || (turned == best && odd < least))) continue;
                best = turned;
                least = odd;
                with = i;
            }
            if (taken[with]) return false;
            taken[with] = 1;
            found.push_back({c, come[with]});
        }
        out.insert(out.end(), found.begin(), found.end());
        return true;
    }

    // The same triangle a second time, with the same material, UVs and front, shows nothing. But its edges would have too many triangles.
    void dropDoubles() {
        std::vector<std::array<int32_t, 5>> all;       // material, the three spots from the lowest one on, triangle
        auto turned = [&](size_t f) {                  // the corner with the lowest spot
            const Three& t = corner[f];
            const int32_t a = spot[(size_t)t[0]], b = spot[(size_t)t[1]], c = spot[(size_t)t[2]];
            return a < b && a < c ? 0 : b < c ? 1 : 2;
        };
        for (size_t f = 0; f < corner.size(); ++f) {
            if (!alive[f]) continue;
            const int k = turned(f);
            const auto at3 = [&](int i) { return spot[(size_t)corner[f][(size_t)((k + i) % 3)]]; };
            all.push_back({material[f], at3(0), at3(1), at3(2), (int32_t)f});
        }
        std::sort(all.begin(), all.end());
        for (size_t i = 0; i < all.size();) {
            size_t end = i + 1;
            while (end < all.size() && std::equal(all[i].begin(), all[i].begin() + 4, all[end].begin())) ++end;
            for (size_t x = i + 1; x < end; ++x)
                for (size_t y = i; y < std::min(x, i + kStacked) && alive[(size_t)all[x][4]]; ++y) {
                    const int32_t f = all[x][4], g = all[y][4];
                    if (!alive[(size_t)g]) continue;
                    const int k = turned((size_t)f), j = turned((size_t)g);
                    bool same = true;
                    for (int c = 0; c < 3; ++c) same = same && nearUv(3 * f + (k + c) % 3, 3 * g + (j + c) % 3);
                    if (same) alive[(size_t)f] = 0;
                }
            i = end;
        }
    }

    void connect() {
        const size_t n = corner.size();
        alive.assign(n, 0);
        std::vector<std::pair<uint64_t, int32_t>> edges;       // the two spots of each side, and the side
        edges.reserve(3 * n);
        for (size_t f = 0; f < n; ++f) {
            const int32_t a = spot[(size_t)corner[f][0]], b = spot[(size_t)corner[f][1]], c = spot[(size_t)corner[f][2]];
            alive[f] = a != b && b != c && a != c;
        }
        dropDoubles();
        for (size_t f = 0; f < n; ++f) {
            if (!alive[f]) continue;
            const int32_t a = spot[(size_t)corner[f][0]], b = spot[(size_t)corner[f][1]], c = spot[(size_t)corner[f][2]];
            ++left;
            const int32_t s[4] = {a, b, c, a};
            for (int k = 0; k < 3; ++k)
                edges.push_back({((uint64_t)(uint32_t)std::min(s[k], s[k + 1]) << 32) | (uint32_t)std::max(s[k], s[k + 1]), (int32_t)(3 * f) + k});
        }
        std::sort(edges.begin(), edges.end());
        std::vector<int32_t> up(3 * n), chartUp, shadeUp;
        for (size_t i = 0; i < up.size(); ++i) up[i] = (int32_t)i;
        chartUp = up;
        shadeUp = up;
        mate.assign(3 * n, -1);
        std::vector<uint8_t> mustStay(3 * n, 0);
        std::vector<int32_t> sides;
        std::vector<std::array<int32_t, 2>> pairs;
        for (size_t i = 0; i < edges.size();) {
            sides.clear();
            const uint64_t key = edges[i].first;
            for (; i < edges.size() && edges[i].first == key; ++i) sides.push_back(edges[i].second);
            if (!partners(sides, pairs))
                for (int32_t c : sides) mustStay[(size_t)c] = mustStay[(size_t)after(c)] = 1;
            for (const auto& pair : pairs) {
                const int32_t c = pair[0], d = pair[1];
                mate[(size_t)c] = d;
                mate[(size_t)d] = c;
                int32_t ends[2][2] = {{c, after(d)}, {after(c), d}};
                if (spotOf(c) == spotOf(d)) {          // one of the two is turned over
                    ends[0][1] = d;
                    ends[1][1] = after(d);
                }
                const bool sameMaterial = material[(size_t)(c / 3)] == material[(size_t)(d / 3)] || kPlant == 7;
                const bool oneChart = sameMaterial && nearUv(ends[0][0], ends[0][1]) && nearUv(ends[1][0], ends[1][1]);
                const bool oneShade = nearNormal(ends[0][0], ends[0][1]) && nearNormal(ends[1][0], ends[1][1]);
                for (const auto& e : ends) {
                    unite(up, e[0], e[1]);
                    if (oneChart) unite(chartUp, e[0], e[1]);
                    if (oneShade) unite(shadeUp, e[0], e[1]);
                }
            }
        }
        // Numbers in the order in which the triangles meet them.
        tri.assign(n, Three{-1, -1, -1});
        chart = tri;
        shade = tri;
        std::vector<int32_t> place(3 * n, -1), chartNumber(3 * n, -1), shadeNumber(3 * n, -1);
        for (size_t f = 0; f < n; ++f) {
            if (!alive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                const int32_t c = (int32_t)(3 * f) + k;
                const size_t p = (size_t)corner[f][(size_t)k];
                int32_t& u = place[(size_t)rootOf(up, c)];
                if (u < 0) {
                    u = (int32_t)at.size();
                    at.push_back(point[p]);
                    fan.emplace_back();
                    stays.push_back(0);
                }
                tri[f][(size_t)k] = u;
                fan[(size_t)u].push_back((int32_t)f);
                if (mustStay[(size_t)c]) stays[(size_t)u] = 1;
                int32_t& t = chartNumber[(size_t)rootOf(chartUp, c)];
                if (t < 0) {
                    t = (int32_t)charts.size();
                    charts.emplace_back();
                    charts.back().u = uv[2 * p];
                    charts.back().v = uv[2 * p + 1];
                    charts.back().from = (uint32_t)p;
                }
                chart[f][(size_t)k] = t;
                int32_t& s = shadeNumber[(size_t)rootOf(shadeUp, c)];
                if (s < 0) {
                    s = (int32_t)shades.size();
                    shades.emplace_back();
                    shades.back().n = normal[p];
                }
                shade[f][(size_t)k] = s;
            }
        }
        version.assign(at.size(), 0);
        live.assign(at.size(), 1);
        kind.assign(at.size(), kInner);
        border.assign(at.size(), 0);
        for (size_t u = 0; u < at.size(); ++u) {
            const std::vector<int> m = marks((int32_t)u);
            for (int x : m) if (x & kOpen) border[u] = 1;
            kind[u] = stays[u] ? kHeld : m.empty() ? kInner : m.size() != 2 || m[0] != m[1] ? kHeld : m[0] & kOpen ? kBorder : kLine;
            if (kPlant == 3 && kind[u] == kHeld) kind[u] = kLine;
            if (kind[u] == kHeld) ++stats.placesHeldIn;
            if (m.size()) ++stats.seamVertsIn;
        }
        stats.placesIn = at.size();
    }

    int find(const Three& t, int32_t x) const { return t[0] == x ? 0 : t[1] == x ? 1 : t[2] == x ? 2 : -1; }

    // The side of a triangle between two of its places.
    int32_t sideOf(int32_t f, int32_t u, int32_t v) const {
        const int i = find(tri[(size_t)f], u), j = find(tri[(size_t)f], v);
        return 3 * f + (j == (i + 1) % 3 ? i : j);
    }

    int mark(int32_t c) const {
        const int32_t d = mate[(size_t)c];
        if (d < 0) return kOpen;
        const size_t f = (size_t)(c / 3), g = (size_t)(d / 3);
        const size_t i = (size_t)(c % 3), j = (size_t)(after(c) % 3);
        size_t k = (size_t)(after(d) % 3), l = (size_t)(d % 3);        // the corners of the other one beside i and j
        if (tri[f][i] == tri[g][l]) std::swap(k, l);
        int out = 0;
        if (chart[f][i] != chart[g][k] || chart[f][j] != chart[g][l]) out |= kUv;
        if (shade[f][i] != shade[g][k] || shade[f][j] != shade[g][l]) out |= kHard;
        return out;
    }

    // The marks of all edges at a place, each edge once; without those that separate nothing.
    std::vector<int> marks(int32_t u) const {
        std::vector<int> out;
        for (int32_t f : fan[(size_t)u]) {
            const int i = find(tri[(size_t)f], u);
            for (const int32_t c : {3 * f + i, 3 * f + (i + 2) % 3}) {
                if (mate[(size_t)c] >= 0 && c > mate[(size_t)c]) continue;
                const int m = mark(c);
                if (m) out.push_back(m);
            }
        }
        std::sort(out.begin(), out.end());
        return out;
    }

    // ------------------------------------------------------------------------------------------ 2. what the original looked like

    void lookAt(int32_t f) {
        const Three& t = tri[(size_t)f];
        const V3 a = at[(size_t)t[0]], e1 = at[(size_t)t[1]] - a, e2 = at[(size_t)t[2]] - a;
        Look& mine = look[(size_t)f];
        mine.n = cross(e1, e2);
        mine.length = length(mine.n);
        mine.needle = needle(e1, e2, mine.length);
    }

    void putPlane(const V3& n, double d, double weight, const int32_t* places, int count, double pull) {
        plane.push_back({n.x, n.y, n.z, d, weight});
        const double part[10] = {n.x * n.x, n.x * n.y, n.x * n.z, n.x * d, n.y * n.y, n.y * n.z, n.y * d, n.z * n.z, n.z * d, d * d};
        for (int i = 0; i < count; ++i) {
            planes[(size_t)places[i]].push_back((int32_t)plane.size() - 1);
            for (int k = 0; k < 10; ++k) quadric[(size_t)places[i]][(size_t)k] += pull * part[k];
        }
    }

    void measure() {
        const size_t n = corner.size();
        planes.assign(at.size(), {});
        quadric.assign(at.size(), Quadric{});
        look.assign(n, Look{});
        field.assign(n, Field{});
        plane.reserve(n + n / 4);
        for (size_t f = 0; f < n; ++f) {
            if (!alive[f]) continue;
            const V3 a = at[(size_t)tri[f][0]], e1 = at[(size_t)tri[f][1]] - a, e2 = at[(size_t)tri[f][2]] - a;
            lookAt((int32_t)f);
            if (look[f].needle) continue;
            const double l = look[f].length, area = l / 2;
            const V3 normalOf = look[f].n * (1 / l);
            look[f].first = normalOf;
            look[f].had = true;
            putPlane(normalOf, -dot(normalOf, a), area, tri[f].data(), 3, area);
            const double g11 = dot(e1, e1), g12 = dot(e1, e2), g22 = dot(e2, e2), det = l * l;
            auto slope = [&](double x0, double x1, double x2, double* out) {     // x as a function of the position on this triangle
                const double d1 = x1 - x0, d2 = x2 - x0;
                const V3 g = e1 * ((d1 * g22 - d2 * g12) / det) + e2 * ((d2 * g11 - d1 * g12) / det);
                out[0] = g.x;
                out[1] = g.y;
                out[2] = g.z;
                out[3] = x0 - dot(g, a);
            };
            const size_t p0 = (size_t)corner[f][0], p1 = (size_t)corner[f][1], p2 = (size_t)corner[f][2];
            Field& t = field[f];
            slope(uv[2 * p0], uv[2 * p1], uv[2 * p2], t.u);
            slope(uv[2 * p0 + 1], uv[2 * p1 + 1], uv[2 * p2 + 1], t.v);
            const double du1 = uv[2 * p1] - uv[2 * p0], dv1 = uv[2 * p1 + 1] - uv[2 * p0 + 1];
            const double du2 = uv[2 * p2] - uv[2 * p0], dv2 = uv[2 * p2 + 1] - uv[2 * p0 + 1];
            const double flat = std::fabs(du1 * dv2 - du2 * dv1) / 2;
            const double longest = std::sqrt(std::max(std::max(du1 * du1 + dv1 * dv1, du2 * du2 + dv2 * dv2), (du2 - du1) * (du2 - du1) + (dv2 - dv1) * (dv2 - dv1)));
            t.metres = std::min(kTexels, flat > 1e-14 ? std::sqrt(area / flat) : longest > 1e-7 ? std::sqrt(std::max(g11, g22)) / longest : kTexels);
            t.area = area;
            double bend[12];
            slope(normal[p0].x, normal[p1].x, normal[p2].x, bend);
            slope(normal[p0].y, normal[p1].y, normal[p2].y, bend + 4);
            slope(normal[p0].z, normal[p1].z, normal[p2].z, bend + 8);
            const double w = area * t.metres * t.metres;
            for (size_t k = 0; k < 3; ++k) {
                Chart& c = charts[(size_t)chart[f][k]];
                c.triangles.push_back((int32_t)f);
                for (int i = 0; i < 4; ++i) c.sum[i] += w * t.u[i];
                for (int i = 0; i < 4; ++i) c.sum[4 + i] += w * t.v[i];
                c.sum[8] += w;
                Shade& s = shades[(size_t)shade[f][k]];
                for (int i = 0; i < 12; ++i) s.sum[i] += area * bend[i];
                s.sum[12] += area;
            }
        }
        // A plane along each marked edge and each fold, square to the triangle: a seam or a rim that leaves its own line pays for it.
        for (size_t f = 0; f < n; ++f) {
            if (!alive[f] || field[f].area == 0) continue;
            for (int k = 0; k < 3; ++k) {
                const int32_t c = (int32_t)(3 * f) + k;
                const int m = mark(c);
                if (!m) {
                    const size_t g = (size_t)(mate[(size_t)c] / 3);
                    if (!params.foldPlanes || field[g].area == 0 || dot(look[f].first, look[g].first) >= params.foldCos) continue;
                }
                if (kPlant == 5 && m) continue;
                const int32_t ends[2] = {tri[f][(size_t)k], tri[f][(size_t)((k + 1) % 3)]};
                const V3 a = at[(size_t)ends[0]], e = at[(size_t)ends[1]] - a;
                const V3 s = unit(cross(e, look[f].first));
                const double w = dot(e, e);
                putPlane(s, -dot(s, a), w, ends, 2, m & kOpen ? kRim * w : w);
                ++stats.boundaryPlanesIn;
            }
        }
    }

    // ------------------------------------------------------------------------------------------ 3. one collapse

    void ring(int32_t u, std::vector<int32_t>& out) const {        // the places around one, sorted
        out.clear();
        for (int32_t f : fan[(size_t)u])
            for (int32_t w : tri[(size_t)f]) if (w != u) out.push_back(w);
        std::sort(out.begin(), out.end());
        out.erase(std::unique(out.begin(), out.end()), out.end());
    }

    // How many triangles go when u and v become one place (1 or 2, in `gone`), or 0 when they may not. stay: which of the two keeps its
    // position, -1 = neither has to.
    int legal(int32_t u, int32_t v, int32_t* gone, int32_t& stay) {
        if (fan[(size_t)u].size() + fan[(size_t)v].size() > kHub) return 0;     // each edge there would look at all the triangles
        int count = 0;
        for (int32_t f : fan[(size_t)u]) {
            if (find(tri[(size_t)f], v) < 0) continue;
            if (count == 2) return 0;                          // two edges between them
            gone[count++] = f;
        }
        if (count == 0) return 0;
        const int32_t c = sideOf(gone[0], u, v);
        if (mate[(size_t)c] != (count == 2 ? sideOf(gone[1], u, v) : -1)) return 0;
        if (stays[(size_t)u] && stays[(size_t)v]) return 0;
        if (count == 2 && border[(size_t)u] && border[(size_t)v]) return 0;
        const int ku = kind[(size_t)u], kv = kind[(size_t)v];
        if (params.seamJunctionsMove) {
            stay = stays[(size_t)u] ? u : stays[(size_t)v] ? v : -1;
        } else if (mark(c) == 0) {
            if (ku != kInner && kv != kInner) return 0;        // from one seam across to another one, or to another part of the same
            stay = ku == kv ? -1 : ku == kInner ? v : u;
        } else {
            if (ku == kHeld && kv == kHeld) return 0;
            stay = ku == kHeld ? u : kv == kHeld ? v : -1;
        }
        int32_t across[2] = {-1, -1};
        for (int i = 0; i < count; ++i)
            for (int32_t w : tri[(size_t)gone[i]]) if (w != u && w != v) across[i] = w;
        if (kPlant != 2) {                                     // a neighbour in common that is not across a triangle that goes?
            ++now;
            for (int32_t f : fan[(size_t)v]) for (int32_t w : tri[(size_t)f]) seen[(size_t)w] = now;
            for (int32_t f : fan[(size_t)u])
                for (int32_t w : tri[(size_t)f])
                    if (w != u && w != v && seen[(size_t)w] == now && w != across[0] && w != across[1]) return 0;
        }
        for (int i = 0; i < count; ++i) {                      // would two marked edges become one?
            const int a = mark(sideOf(gone[i], u, across[i])), b = mark(sideOf(gone[i], v, across[i]));
            if ((a & b & kOpen) || (!params.seamJunctionsMove && a && b)) return 0;
        }
        const int rest = (int)fan[(size_t)u].size() + (int)fan[(size_t)v].size() - 2 * count;
        return rest < (border[(size_t)u] || border[(size_t)v] ? 1 : 2) ? 0 : count;
    }

    // Each triangle that goes is one surface from u to v, so what it has at u and what it has at v becomes one. Everything else stays apart.
    Join joinOf(const std::vector<Three>& table, int32_t u, int32_t v, const int32_t* gone, int count) const {
        Join j;
        for (int i = 0; i < count; ++i) {
            const size_t f = (size_t)gone[i];
            const int32_t a = j(table[f][(size_t)find(tri[f], u)]), b = j(table[f][(size_t)find(tri[f], v)]);
            if (a == b) continue;
            j.from[j.count] = std::max(a, b);
            j.to[j.count] = std::min(a, b);
            ++j.count;
        }
        return j;
    }

    // Every chart (shade) that still has a triangle afterwards, with the old ones it is made of and the place each of them comes from.
    void group(const std::vector<Three>& table, const Join& join, int32_t u, int32_t v, const int32_t* gone, int count, size_t numbers, Groups& g) const {
        if (g.met.size() < numbers) {
            g.met.resize(numbers, 0);
            g.where.resize(numbers, 0);
        }
        ++g.time;
        g.count = 0;
        auto put = [&](int32_t id, int32_t place, bool mayOpen) {
            const int32_t r = join(id);
            if (g.met[(size_t)r] != g.time) {
                if (!mayOpen) return;
                g.met[(size_t)r] = g.time;
                g.where[(size_t)r] = (int32_t)g.count;
                if (g.list.size() == g.count) g.list.emplace_back();
                g.list[g.count].root = r;
                g.list[g.count].count = 0;
                ++g.count;
            }
            Group& q = g.list[(size_t)g.where[(size_t)r]];
            for (int k = 0; k < q.count; ++k) if (q.member[k].id == id) return;
            if (q.count < 3) q.member[q.count++] = {id, place};        // more cannot be: two triangles join at most three
        };
        for (const int32_t x : {u, v})
            for (int32_t f : fan[(size_t)x])
                if (f != gone[0] && (count < 2 || f != gone[1])) put(table[(size_t)f][(size_t)find(tri[(size_t)f], x)], x, true);
        // A chart that lives on takes in the one it is joined with, even if that one has only triangles that go.
        for (const int32_t x : {u, v})
            for (int i = 0; i < count; ++i) put(table[(size_t)gone[i]][(size_t)find(tri[(size_t)gone[i]], x)], x, false);
    }

    // The member that keeps its values because its place stays where it is, or -1.
    static int32_t keeper(const Group& q, int32_t stay) {
        int32_t out = -1;
        if (stay >= 0)
            for (int k = 0; k < q.count; ++k)
                if (q.member[k].place == stay && (out < 0 || q.member[k].id < out)) out = q.member[k].id;
        return out;
    }

    static int32_t lowestOf(const Group& q) {
        int32_t out = q.member[0].id;
        for (int k = 1; k < q.count; ++k) out = std::min(out, q.member[k].id);
        return out;
    }

    // The UV of a chart at p: what its original triangles say there, on the average.
    void uvAt(const Group& q, const V3& p, int32_t stay, double& u, double& v) const {
        int32_t from = keeper(q, stay);
        double t[9] = {};
        if (from < 0) {
            for (int k = 0; k < q.count; ++k)
                for (int i = 0; i < 9; ++i) t[i] += charts[(size_t)q.member[k].id].sum[i];
            if (!(t[8] > 0)) from = lowestOf(q);
        }
        if (from >= 0) {
            u = charts[(size_t)from].u;
            v = charts[(size_t)from].v;
            return;
        }
        u = (t[0] * p.x + t[1] * p.y + t[2] * p.z + t[3]) / t[8];
        v = (t[4] * p.x + t[5] * p.y + t[6] * p.z + t[7]) / t[8];
    }

    V3 normalAt(const Group& q, const V3& p, int32_t stay) const {
        int32_t from = keeper(q, stay);
        double t[13] = {};
        if (from < 0) {
            for (int k = 0; k < q.count; ++k)
                for (int i = 0; i < 13; ++i) t[i] += shades[(size_t)q.member[k].id].sum[i];
            if (!(t[12] > 0)) from = lowestOf(q);
        }
        if (from >= 0) return shades[(size_t)from].n;
        return {(t[0] * p.x + t[1] * p.y + t[2] * p.z + t[3]) / t[12], (t[4] * p.x + t[5] * p.y + t[6] * p.z + t[7]) / t[12],
                (t[8] * p.x + t[9] * p.y + t[10] * p.z + t[11]) / t[12]};
    }

    // Does a triangle that is left turn too far, or become a needle?
    bool turns(int32_t u, int32_t v, const V3& p, const int32_t* gone, int count) const {
        if (kPlant == 6) return false;
        for (const int32_t x : {u, v}) {
            for (int32_t f : fan[(size_t)x]) {
                if (f == gone[0] || (count == 2 && f == gone[1])) continue;
                const Three& t = tri[(size_t)f];
                const Look& was = look[(size_t)f];
                const V3 a = t[0] == u || t[0] == v ? p : at[(size_t)t[0]], b = t[1] == u || t[1] == v ? p : at[(size_t)t[1]];
                const V3 c = t[2] == u || t[2] == v ? p : at[(size_t)t[2]], e1 = b - a, e2 = c - a, n = cross(e1, e2);
                const double l = length(n);
                if (needle(e1, e2, l)) {
                    if (was.needle) continue;
                    return true;
                }
                if (!was.needle && dot(was.n, n) <= turn * l * was.length) return true;
                if (was.had && dot(was.first, n) <= turn * l) return true;
            }
        }
        return false;
    }

    // What it costs when u and v, with their charts in `chartGroups`, stand at p; or kNone, as soon as it is not below `best`. What both of them
    // stand for counts twice in the average: putting the two lists together first would take longer than all the rest.
    double error(int32_t u, int32_t v, const V3& p, int32_t stay, double best, double& far, double& slide) const {
        double total = 0, weight = 0;
        far = 0;
        for (const int32_t place : {u, v})
            for (int32_t i : planes[(size_t)place]) {
                const Plane& q = plane[(size_t)i];
                const double x = std::fabs(q.x * p.x + q.y * p.y + q.z * p.z + q.d);
                if (x >= best) return kNone;
                far = std::max(far, x);
                total += q.weight * x * x;
                weight += q.weight;
            }
        double average = weight > 0 ? total / weight : 0;
        slide = total = weight = 0;
        if (params.uvSlide) {
            for (size_t k = 0; k < chartGroups.count; ++k) {
                const Group& q = chartGroups.list[k];
                double s, t;
                uvAt(q, p, stay, s, t);
                for (int m = 0; m < q.count; ++m)
                    for (int32_t f : charts[(size_t)q.member[m].id].triangles) {
                        const Field& g = field[(size_t)f];
                        const double a = s - (g.u[0] * p.x + g.u[1] * p.y + g.u[2] * p.z + g.u[3]);
                        const double b = t - (g.v[0] * p.x + g.v[1] * p.y + g.v[2] * p.z + g.v[3]);
                        const double x = g.metres * std::sqrt(a * a + b * b);
                        if (x >= best) return kNone;
                        slide = std::max(slide, x);
                        total += g.area * x * x;
                        weight += g.area;
                    }
            }
        }
        if (weight > 0) average += total / weight;
        return std::max(far, slide) + kShare * std::sqrt(average);
    }

    struct Price { bool good = false; double price = 0, far = 0, slide = 0; V3 p; int32_t stay = -1; int32_t gone[2] = {-1, -1}; int count = 0; };

    // The best way to make one place of u and v (u < v).
    Price priceOf(int32_t u, int32_t v) {
        Price out;
        out.count = legal(u, v, out.gone, out.stay);
        if (!out.count) return out;
        const V3 a = at[(size_t)u], b = at[(size_t)v], middle = (a + b) * 0.5;
        V3 spots[4];
        int n = 0;
        if (out.stay >= 0) {
            spots[n++] = at[(size_t)out.stay];
        } else {
            Quadric q;
            for (size_t k = 0; k < 10; ++k) q[k] = quadric[(size_t)u][k] + quadric[(size_t)v][k];
            V3 best;
            if (lowest(q, middle, best) && length(best - middle) <= 4 * length(a - b)) spots[n++] = best;
            spots[n++] = middle;
            spots[n++] = a;
            spots[n++] = b;
        }
        group(chart, joinOf(chart, u, v, out.gone, out.count), u, v, out.gone, out.count, charts.size(), chartGroups);
        // On a flat side every step costs nothing. Without this the lowest number would win there, and one place would swallow all the others, one
        // after the other: it would stand for more and more, and each step would take longer than the one before.
        size_t many = planes[(size_t)u].size() + planes[(size_t)v].size();
        for (size_t k = 0; k < chartGroups.count; ++k)
            for (int m = 0; m < chartGroups.list[k].count; ++m) many += charts[(size_t)chartGroups.list[k].member[m].id].triangles.size();
        for (int i = 0; i < n; ++i) {
            double far, slide;
            const double price = error(u, v, spots[i], out.stay, out.good ? out.price : kNone, far, slide) + kShort * (double)many;
            if ((out.good && !(price < out.price)) || !(price < 1e30) || turns(u, v, spots[i], out.gone, out.count)) continue;
            out.good = true;
            out.price = price;
            out.far = far;
            out.slide = slide;
            out.p = spots[i];
        }
        return out;
    }

    // The original triangles of a group, each once, sorted.
    void trianglesOf(const Group& q, std::vector<int32_t>& out) {
        size_t most = 0;
        for (int k = 0; k < q.count; ++k) most += charts[(size_t)q.member[k].id].triangles.size();
        out.reserve(most);
        auto add = [&](const std::vector<int32_t>& a, int k, std::vector<int32_t>& to) {
            const std::vector<int32_t>& b = charts[(size_t)q.member[k].id].triangles;
            std::set_union(a.begin(), a.end(), b.begin(), b.end(), std::back_inserter(to));
        };
        const std::vector<int32_t>& one = charts[(size_t)q.member[0].id].triangles;
        if (q.count == 1) out.insert(out.end(), one.begin(), one.end());
        if (q.count == 2) add(one, 1, out);
        if (q.count < 3) return;
        merged.clear();
        add(one, 1, merged);
        add(merged, 2, out);
    }

    // v becomes part of u, and u goes to p.
    void collapse(int32_t u, int32_t v, const Price& how) {
        const int32_t* gone = how.gone;
        const int count = how.count;
        if (kPlant == 1) leaveBehind(u, v, how);
        const Join charted = joinOf(chart, u, v, gone, count), shaded = joinOf(shade, u, v, gone, count);
        group(chart, charted, u, v, gone, count, charts.size(), chartGroups);
        for (size_t k = 0; k < chartGroups.count; ++k) {
            const Group& q = chartGroups.list[k];
            Chart c;
            uvAt(kPlant == 4 ? chartGroups.list[0] : q, how.p, how.stay, c.u, c.v);
            c.from = charts[(size_t)lowestOf(q)].from;
            trianglesOf(q, c.triangles);
            for (int i = 0; i < q.count; ++i)
                for (int j = 0; j < 9; ++j) c.sum[j] += charts[(size_t)q.member[i].id].sum[j];
            for (int i = 0; i < q.count; ++i) std::vector<int32_t>().swap(charts[(size_t)q.member[i].id].triangles);
            charts[(size_t)q.root] = std::move(c);
        }
        group(shade, shaded, u, v, gone, count, shades.size(), shadeGroups);
        for (size_t k = 0; k < shadeGroups.count; ++k) {
            const Group& q = shadeGroups.list[k];
            Shade c;
            c.n = normalAt(q, how.p, how.stay);
            for (int i = 0; i < q.count; ++i)
                for (int j = 0; j < 13; ++j) c.sum[j] += shades[(size_t)q.member[i].id].sum[j];
            shades[(size_t)q.root] = c;
        }
        for (const int32_t x : {u, v})
            for (int32_t f : fan[(size_t)x]) {
                const size_t i = (size_t)find(tri[(size_t)f], x);
                chart[(size_t)f][i] = charted(chart[(size_t)f][i]);
                shade[(size_t)f][i] = shaded(shade[(size_t)f][i]);
            }
        for (int i = 0; i < count; ++i) {          // what lay on both sides of a triangle that goes lies side by side now
            const int32_t f = gone[i];
            int32_t w = -1;
            for (int32_t x : tri[(size_t)f]) if (x != u && x != v) w = x;
            const int32_t a = mate[(size_t)sideOf(f, u, w)], b = mate[(size_t)sideOf(f, v, w)];
            if (a >= 0) mate[(size_t)a] = b;
            if (b >= 0) mate[(size_t)b] = a;
        }
        for (int i = 0; i < count; ++i) {
            const int32_t f = gone[i];
            alive[(size_t)f] = 0;
            --left;
            for (int32_t w : tri[(size_t)f]) {
                std::vector<int32_t>& around = fan[(size_t)w];
                around.erase(std::find(around.begin(), around.end(), f));
            }
        }
        for (int32_t f : fan[(size_t)v]) {
            tri[(size_t)f][(size_t)find(tri[(size_t)f], v)] = u;
            fan[(size_t)u].push_back(f);
        }
        std::vector<int32_t>().swap(fan[(size_t)v]);
        live[(size_t)v] = 0;
        at[(size_t)u] = how.p;
        for (int32_t f : fan[(size_t)u]) lookAt(f);
        for (size_t k = 0; k < 10; ++k) quadric[(size_t)u][k] = quadric[(size_t)u][k] + quadric[(size_t)v][k];
        merged.clear();
        std::set_union(planes[(size_t)u].begin(), planes[(size_t)u].end(), planes[(size_t)v].begin(), planes[(size_t)v].end(), std::back_inserter(merged));
        planes[(size_t)u].assign(merged.begin(), merged.end());
        std::vector<int32_t>().swap(planes[(size_t)v]);
        kind[(size_t)u] = std::max(kind[(size_t)u], kind[(size_t)v]);
        border[(size_t)u] = border[(size_t)u] | border[(size_t)v];
        stays[(size_t)u] = stays[(size_t)u] | stays[(size_t)v];
        ++version[(size_t)u];
    }

    // The planted mistake "one side only": the triangles on one side of a seam stay where they were.
    void leaveBehind(int32_t u, int32_t v, const Price& how) {
        if (how.count != 2 || !mark(sideOf(how.gone[0], u, v))) return;
        if (behindAt.empty()) behindAt.assign(3 * tri.size(), -1);
        for (const int32_t x : {u, v}) {
            const int32_t other = chart[(size_t)how.gone[1]][(size_t)find(tri[(size_t)how.gone[1]], x)];
            for (int32_t f : fan[(size_t)x]) {
                const int i = find(tri[(size_t)f], x);
                if (chart[(size_t)f][(size_t)i] != other) continue;
                behindAt[(size_t)(3 * f + i)] = (int32_t)behind.size();
                behind.push_back(at[(size_t)x]);
            }
        }
    }

    // ------------------------------------------------------------------------------------------ 4. all of them

    double limitOf(double largestError) const { return largestError > 0 ? largestError / size : kNone; }

    void push(int32_t u, int32_t v) {
        if (u > v) std::swap(u, v);
        const Price p = priceOf(u, v);
        if (p.good) heap.push({p.price, u, v, version[(size_t)u], version[(size_t)v]});
    }

    void touch(int32_t u) {
        if (touched[(size_t)u]) return;
        touched[(size_t)u] = 1;
        changed.push_back(u);
    }

    // Every edge needs a price: at the start, and when the test asks for it.
    void allAgain() {
        heap = decltype(heap)();
        waiting.clear();
        round.clear();
        changed.clear();
        pricing = false;
        touched.assign(at.size(), 0);
        for (size_t u = 0; u < at.size(); ++u) if (live[u]) touch((int32_t)u);
    }

    // Nothing in the row may go. Some edges that were too dear, or could not go, may be better now: those beside a collapse. The price of an edge
    // comes from the triangles around its two ends, and a collapse changes none but those of its new place and of the places beside it.
    void startRound() {
        round.clear();
        round.swap(changed);
        nextPlace = 0;
        pricing = true;
    }

    // The next edge gets its price, each one once: when both ends have changed, from the lower one. After the last one the row is complete.
    void priceNext() {
        while (waiting.empty()) {
            if (nextPlace == round.size()) {
                for (int32_t u : round) touched[(size_t)u] = 0;
                pricing = false;
                return;
            }
            const int32_t u = round[nextPlace++];
            if (!live[(size_t)u]) continue;
            ring(u, waiting);
            waiting.erase(std::remove_if(waiting.begin(), waiting.end(), [&](int32_t w) { return w < u && touched[(size_t)w]; }), waiting.end());
        }
        const int32_t w = waiting.back();
        waiting.pop_back();
        push(round[nextPlace - 1], w);
    }

    // The first one of the row goes. Or it gets its new price, or it was about something that is not there any more.
    void takeFirst() {
        const Entry e = heap.top();
        heap.pop();
        while (!heap.empty() && sameEntry(heap.top(), e)) heap.pop();       // a round prices an edge that waits already: often it gets the same price
        const int32_t u = e.u, v = e.v;
        if (!live[(size_t)u] || !live[(size_t)v]) return;
        if (e.uVersion != version[(size_t)u] || e.vVersion != version[(size_t)v]) {
            if (fan[(size_t)u].size() > kMany || fan[(size_t)v].size() > kMany) push(u, v);
            return;
        }
        const Price p = priceOf(u, v);
        if (!p.good) return;
        if (p.price > limit || p.price > e.price * (1 + 1e-9) + 1e-15) {       // something beside it has changed: back into the row with the new price
            heap.push({p.price, u, v, e.uVersion, e.vVersion});
            ++stats.recostPushBack;
            return;
        }
        if (fan[(size_t)u].size() + fan[(size_t)v].size() > kMany) ring(v, ringB);
        collapse(u, v, p);
        ++stats.collapsesAccepted;
        stats.maxGeoErrAccepted = std::max(stats.maxGeoErrAccepted, p.far * size);
        stats.maxUvSlideAccepted = std::max(stats.maxUvSlideAccepted, p.slide * size);
        stats.maxErrAccepted = std::max(stats.maxErrAccepted, p.price * size);
        ring(u, ringA);
        touch(u);
        if (kPlant != 10) for (int32_t w : ringA) touch(w);
        const bool all = fan[(size_t)u].size() <= kMany;
        for (int32_t w : ringA)
            if (all || std::binary_search(ringB.begin(), ringB.end(), w)) push(u, w);
    }

    // Goes on step by step, and after each step asks `enough` whether it is to come back for now. What the steps are never depends on the
    // answers, so any slices give the same mesh. True: it came back before it was finished.
    template <class Enough> bool go(uint32_t target, Enough enough) {
        bool back = false;
        while (left > target && !stats.cancelled && !back) {
            if (!pricing && (heap.empty() || heap.top().price > limit)) {
                if (changed.empty()) break;
                startRound();
            }
            if (pricing) priceNext();
            else takeFirst();
            if ((++steps & 255) == 0 && simplify_cancel_poll()) stats.cancelled = 1;
            else back = enough();
        }
        back = back && left > target;
        stats.targetTris = target;
        stats.trisOut = left;
        stats.stoppedOnTarget = left <= target;
        stats.stoppedOnError = !stats.stoppedOnTarget && !stats.cancelled && !back && limit < kNone;
        return back;
    }

    SeamOutput result() const {
        SeamOutput out;
        struct Key {                               // what makes a point of its own; row: UV and normal as they are written
            int32_t place, material;
            float row[5];
            bool operator==(const Key& o) const { return place == o.place && material == o.material && std::equal(row, row + 5, o.row); }
        };
        struct Hash {
            size_t operator()(const Key& k) const {
                uint64_t h = ((uint64_t)(uint32_t)k.place << 32 | (uint32_t)k.material) * 0x9E3779B97F4A7C15ull;
                for (float x : k.row) {
                    uint32_t bits;
                    std::memcpy(&bits, &x, sizeof bits);
                    h = (h ^ (h >> 29) ^ bits) * 0xBF58476D1CE4E5B9ull;
                }
                return (size_t)(h ^ (h >> 32));
            }
        };
        std::unordered_map<Key, uint32_t, Hash> made;
        made.reserve(left);
        out.indices.reserve(3 * (size_t)left);
        for (size_t f = 0; f < tri.size(); ++f) {
            if (!alive[f]) continue;
            for (size_t k = 0; k < 3; ++k) {
                const size_t u = (size_t)tri[f][k];
                const Chart& c = charts[(size_t)chart[f][k]];
                const V3 n = unit(shades[(size_t)shade[f][k]].n);
                const Key key = {(int32_t)u, material[f], {written(c.u), written(c.v), written(n.x), written(n.y), written(n.z)}};
                const bool stuck = !behindAt.empty() && behindAt[3 * f + k] >= 0;
                uint32_t number = (uint32_t)out.source.size();
                if (!stuck) number = made.emplace(key, number).first->second;
                if (number == out.source.size()) {
                    const V3 p = (stuck ? behind[(size_t)behindAt[3 * f + k]] : at[u]) * size + centre;
                    out.positions.insert(out.positions.end(), {written(p.x), written(p.y), written(p.z)});
                    out.normals.insert(out.normals.end(), key.row + 2, key.row + 5);
                    out.uvs.insert(out.uvs.end(), key.row, key.row + 2);
                    out.source.push_back(c.from);
                }
                out.indices.push_back(number);
            }
            out.materials.push_back(material[f]);
        }
        return out;
    }

    std::string audit() const {
        std::vector<int32_t> met(tri.size(), -1);
        std::vector<int32_t> todo;
        for (size_t u = 0; u < at.size(); ++u) {
            const std::string where = "place " + std::to_string(u) + ": ";
            if (!live[u]) {
                if (!fan[u].empty()) return where + "it is gone and has triangles";
                continue;
            }
            if (fan[u].empty()) return where + "no triangle left";
            size_t reached = 1, open = 0;
            for (int32_t f : fan[u]) {
                const Three& t = tri[(size_t)f];
                if (!alive[(size_t)f] || find(t, (int32_t)u) < 0 || t[0] == t[1] || t[1] == t[2] || t[0] == t[2])
                    return where + "triangle " + std::to_string(f) + " does not belong there";
            }
            todo.assign(1, fan[u][0]);
            met[(size_t)fan[u][0]] = (int32_t)u;
            while (!todo.empty()) {
                const int32_t f = todo.back();
                todo.pop_back();
                const int i = find(tri[(size_t)f], (int32_t)u);
                for (const int32_t c : {3 * f + i, 3 * f + (i + 2) % 3}) {
                    const int32_t d = mate[(size_t)c];
                    if (d < 0) {
                        ++open;
                        continue;
                    }
                    const Three &a = tri[(size_t)(c / 3)], &b = tri[(size_t)(d / 3)];
                    const int32_t a0 = a[(size_t)(c % 3)], a1 = a[(size_t)(after(c) % 3)], b0 = b[(size_t)(d % 3)], b1 = b[(size_t)(after(d) % 3)];
                    if (mate[(size_t)d] != c || c / 3 == d / 3 || !alive[(size_t)(d / 3)] || !((a0 == b0 && a1 == b1) || (a0 == b1 && a1 == b0)))
                        return where + "side " + std::to_string(c) + " and its mate " + std::to_string(d) + " do not lie side by side";
                    if (met[(size_t)(d / 3)] == (int32_t)u) continue;
                    met[(size_t)(d / 3)] = (int32_t)u;
                    ++reached;
                    todo.push_back(d / 3);
                }
            }
            if (reached != fan[u].size()) return where + "its triangles do not hang together";
            if (open != (border[u] ? 2u : 0u)) return where + std::to_string(open) + " open edges";
            if (params.seamJunctionsMove) continue;
            const std::vector<int> m = marks((int32_t)u);
            const bool two = m.size() == 2 && m[0] == m[1];
            if ((kind[u] == kInner && !m.empty()) || (kind[u] == kLine && (!two || (m[0] & kOpen))) || (kind[u] == kBorder && (!two || m[0] != kOpen)))
                return where + "its marked edges are not those of its kind";
        }
        return "";
    }
};

SeamSimplifier::SeamSimplifier(const SeamInput& in, const SimplifyParams& params) : state(new State) {
    State& t = *state;
    t.params = params;
    t.turn = std::max(0.0, params.flipCosMin);
    t.stats.trisIn = in.triangleCount;
    if (!in.positions || !in.normals || !in.indices || in.triangleCount == 0 || in.triangleCount > 0x7FFFFFFFu / 3) return;
    auto row = [](const float* table, size_t stride, uint32_t i) { return reinterpret_cast<const float*>(reinterpret_cast<const char*>(table) + stride * i); };
    // Only points that a triangle uses count, for the box and for the check of the numbers.
    std::vector<uint8_t> used(in.pointCount, 0);
    for (size_t i = 0; i < 3 * (size_t)in.triangleCount; ++i) {
        if (in.indices[i] >= in.pointCount) return;
        used[in.indices[i]] = 1;
    }
    double low[3] = {1e300, 1e300, 1e300}, high[3] = {-1e300, -1e300, -1e300};
    for (uint32_t i = 0; i < in.pointCount; ++i) {
        if (!used[i]) continue;
        const float *p = row(in.positions, in.positionStride, i), *n = row(in.normals, in.normalStride, i), *q = in.uvs ? row(in.uvs, in.uvStride, i) : nullptr;
        bool fine = !q || (std::isfinite(q[0]) && std::isfinite(q[1]));
        for (int k = 0; k < 3; ++k) {
            fine = fine && std::isfinite(p[k]) && std::isfinite(n[k]);
            low[k] = std::min(low[k], (double)p[k]);
            high[k] = std::max(high[k], (double)p[k]);
        }
        if (!fine) ++t.stats.nonFiniteInput;
    }
    if (t.stats.nonFiniteInput) return;
    t.centre = {(low[0] + high[0]) / 2, (low[1] + high[1]) / 2, (low[2] + high[2]) / 2};
    t.size = length(V3{high[0] - low[0], high[1] - low[1], high[2] - low[2]});
    if (!(t.size > 0)) return;
    t.limit = t.limitOf(params.maxErrWorld);
    t.point.resize(in.pointCount);
    t.normal.resize(in.pointCount);
    t.uv.assign(2 * (size_t)in.pointCount, 0);
    for (uint32_t i = 0; i < in.pointCount; ++i) {
        if (!used[i]) continue;                    // it stays at 0 0 0, where nothing looks for it
        const float *p = row(in.positions, in.positionStride, i), *n = row(in.normals, in.normalStride, i);
        t.point[i] = {((double)p[0] - t.centre.x) / t.size, ((double)p[1] - t.centre.y) / t.size, ((double)p[2] - t.centre.z) / t.size};
        t.normal[i] = unit({n[0], n[1], n[2]});    // not every file has them at length 1
        if (!in.uvs) continue;
        const float* q = row(in.uvs, in.uvStride, i);
        t.uv[2 * (size_t)i] = q[0];
        t.uv[2 * (size_t)i + 1] = q[1];
    }
    t.corner.resize(in.triangleCount);
    t.material.assign(in.triangleCount, 0);
    for (size_t f = 0; f < in.triangleCount; ++f) {
        t.corner[f] = {(int32_t)in.indices[3 * f], (int32_t)in.indices[3 * f + 1], (int32_t)in.indices[3 * f + 2]};
        if (in.materials) t.material[f] = in.materials[f];
    }
    t.findSpots();
    if (kPlant == 11) t.stats.placesIn += (uint64_t)t.spot[t.spot.size()];
    t.connect();
    t.measure();
    t.seen.assign(t.at.size(), 0);
    t.allAgain();
    t.stats.trisOut = t.left;
    t.good = t.left > 0;
}

SeamSimplifier::~SeamSimplifier() = default;
bool SeamSimplifier::good() const { return state->good; }
uint32_t SeamSimplifier::triangles() const { return state->left; }
uint32_t SeamSimplifier::run(uint32_t targetTriangles) {
    if (state->good) state->go(std::max(1u, targetTriangles), [] { return false; });
    return state->left;
}
bool SeamSimplifier::work(uint32_t targetTriangles, double largestError, int milliseconds) {
    using Clock = std::chrono::steady_clock;
    if (!state->good) return false;
    if (kPlant == 9) state->waiting.clear();
    state->limit = state->limitOf(largestError);
    const Clock::time_point until = Clock::now() + std::chrono::milliseconds(std::max(0, milliseconds));
    return state->go(std::max(1u, targetTriangles), [until] { return Clock::now() >= until; });
}
SeamOutput SeamSimplifier::result() const { return state->result(); }
const SimplifyStats& SeamSimplifier::stats() const { return state->stats; }
std::string SeamSimplifier::audit() const { return state->audit(); }
void SeamSimplifier::priceAgain() { if (state->good) state->allAgain(); }

// ---------------------------------------------------------------------------------------------- fewer digits

namespace {

// How many of the 16 bits may go: the largest power of two whose step is not above `step`. At least 64 steps are left.
int bitsFor(double reach, double step) {
    int bits = 0;
    while (bits < 10 && reach * (double)(1 << (bits + 1)) / 65535 <= step) ++bits;
    return bits;
}

// A number between low and high, on every 2^bits-th of the 65,536 numbers the asset has there. The two ends stay.
float snapped(double x, double low, double high, int bits) {
    const double reach = high - low;
    if (bits == 0 || !(reach > 0) || x <= low || x >= high) return (float)x;
    const double k = std::floor((x - low) / reach * 65535 / (double)(1 << bits) + 0.5) * (double)(1 << bits);
    return (float)(k >= 65535 ? high : low + k * reach / 65535);         // low + reach is not always the end itself: beside -1 an end of 4e-17 is lost
}

} // namespace

void roundLevel(SeamOutput& level, double step, int partsOfNormal) {
    const size_t points = level.source.size(), triangles = level.materials.size();
    if (points == 0 || triangles == 0 || !(step > 0) || partsOfNormal < 1) return;
    const std::vector<float> before = level.positions;
    auto was = [&](size_t i) { return V3{before[3 * i], before[3 * i + 1], before[3 * i + 2]}; };
    // Positions. Points at the same place share a number.
    double low[3], high[3];
    int bits[3];
    for (size_t k = 0; k < 3; ++k) {
        low[k] = high[k] = before[k];
        for (size_t i = k; i < before.size(); i += 3) {
            low[k] = std::min(low[k], (double)before[i]);
            high[k] = std::max(high[k], (double)before[i]);
        }
        bits[k] = bitsFor(high[k] - low[k], step);
    }
    std::vector<uint32_t> order(points), spot(points);
    for (size_t i = 0; i < points; ++i) order[i] = (uint32_t)i;
    auto comparePlaces = [&](uint32_t a, uint32_t b) {
        for (size_t k = 0; k < 3; ++k) if (before[3 * a + k] != before[3 * b + k]) return before[3 * a + k] < before[3 * b + k] ? -1 : 1;
        return 0;
    };
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) { const int c = comparePlaces(a, b); return c ? c < 0 : a < b; });
    uint32_t spots = 0;
    for (size_t i = 0; i < points; ++i) {
        if (i > 0 && comparePlaces(order[i - 1], order[i]) != 0) ++spots;
        spot[order[i]] = spots;
    }
    if (kPlant == 8) for (size_t i = 0; i < points; ++i) spot[i] = (uint32_t)i;
    std::vector<V3> normalBefore(triangles);
    for (size_t f = 0; f < triangles; ++f) {
        const V3 a = was(level.indices[3 * f]);
        normalBefore[f] = cross(was(level.indices[3 * f + 1]) - a, was(level.indices[3 * f + 2]) - a);
    }
    // Everything goes to the grid. A triangle that turns or vanishes there keeps its exact corners, and then those around it are looked at
    // again. Each spot becomes exact once at most.
    std::vector<uint32_t> firstOf(points + 1, 0), around(3 * triangles);       // the triangles at each spot, side by side
    for (uint32_t i : level.indices) ++firstOf[spot[i] + 1];
    for (size_t i = 0; i < points; ++i) firstOf[i + 1] += firstOf[i];
    {
        std::vector<uint32_t> next(firstOf.begin(), firstOf.end() - 1);
        for (size_t i = 0; i < 3 * triangles; ++i) around[next[spot[level.indices[i]]]++] = (uint32_t)(i / 3);
    }
    for (size_t i = 0; i < points; ++i)
        for (size_t k = 0; k < 3; ++k) level.positions[3 * i + k] = snapped(before[3 * i + k], low[k], high[k], bits[k]);
    std::vector<uint8_t> exact(points, 0);
    std::vector<uint32_t> todo(triangles), fresh, met(triangles, 0);
    for (size_t f = 0; f < triangles; ++f) todo[f] = (uint32_t)f;
    for (uint32_t round = 1; !todo.empty(); ++round) {
        fresh.clear();
        for (uint32_t f : todo) {
            const uint32_t* t = &level.indices[3 * (size_t)f];
            auto is = [&](size_t i) { return exact[spot[i]] ? was(i) : V3{level.positions[3 * i], level.positions[3 * i + 1], level.positions[3 * i + 2]}; };
            const V3 a = is(t[0]), n = cross(is(t[1]) - a, is(t[2]) - a);
            const double lb = length(normalBefore[f]), ln = length(n);
            if (lb > 0 && !(ln > 0 && dot(normalBefore[f], n) > 0.5 * lb * ln)) fresh.insert(fresh.end(), {spot[t[0]], spot[t[1]], spot[t[2]]});
        }
        todo.clear();
        for (uint32_t s : fresh) {
            if (exact[s]) continue;
            exact[s] = 1;
            for (size_t i = firstOf[s]; i < firstOf[s + 1]; ++i)
                if (met[around[i]] != round) { met[around[i]] = round; todo.push_back(around[i]); }
        }
    }
    for (size_t i = 0; i < points; ++i)
        if (exact[spot[i]]) std::copy(&before[3 * i], &before[3 * i] + 3, &level.positions[3 * i]);
    // UVs, on each material as fine as the positions: how many metres one UV is there comes from the areas.
    std::unordered_map<int32_t, int32_t> kinds;        // the materials get numbers in the order in which they come
    std::vector<int32_t> kindOf(points, -1);
    for (size_t f = 0; f < triangles; ++f) {
        const int32_t k = kinds.emplace(level.materials[f], (int32_t)kinds.size()).first->second;
        for (size_t c = 0; c < 3; ++c) kindOf[level.indices[3 * f + c]] = k;
    }
    struct Range { double area = 0, flat = 0, low[2] = {1e300, 1e300}, high[2] = {-1e300, -1e300}; int bits[2] = {0, 0}; };
    std::vector<Range> ranges(kinds.size());
    for (size_t f = 0; f < triangles; ++f) {
        const uint32_t* t = &level.indices[3 * f];
        Range& r = ranges[(size_t)kindOf[t[0]]];
        const float *a = &level.uvs[2 * t[0]], *b = &level.uvs[2 * t[1]], *c = &level.uvs[2 * t[2]];
        r.area += length(normalBefore[f]) / 2;
        r.flat += std::fabs(((double)b[0] - a[0]) * ((double)c[1] - a[1]) - ((double)c[0] - a[0]) * ((double)b[1] - a[1])) / 2;
    }
    for (size_t i = 0; i < points; ++i) {
        if (kindOf[i] < 0) continue;
        Range& r = ranges[(size_t)kindOf[i]];
        for (size_t k = 0; k < 2; ++k) {
            r.low[k] = std::min(r.low[k], (double)level.uvs[2 * i + k]);
            r.high[k] = std::max(r.high[k], (double)level.uvs[2 * i + k]);
        }
    }
    for (Range& r : ranges)
        for (size_t k = 0; k < 2; ++k)
            if (r.flat > 0 && r.area > 0) r.bits[k] = bitsFor(r.high[k] - r.low[k], step / std::sqrt(r.area / r.flat));
    for (size_t i = 0; i < points; ++i) {
        if (kindOf[i] < 0) continue;
        const Range& r = ranges[(size_t)kindOf[i]];
        for (size_t k = 0; k < 2; ++k) level.uvs[2 * i + k] = snapped(level.uvs[2 * i + k], r.low[k], r.high[k], r.bits[k]);
        V3 n;
        n.x = std::floor((double)level.normals[3 * i] * partsOfNormal + 0.5) / partsOfNormal;
        n.y = std::floor((double)level.normals[3 * i + 1] * partsOfNormal + 0.5) / partsOfNormal;
        n.z = std::floor((double)level.normals[3 * i + 2] * partsOfNormal + 0.5) / partsOfNormal;
        if (!(length(n) > 0)) continue;
        n = unit(n);
        level.normals[3 * i] = (float)n.x;
        level.normals[3 * i + 1] = (float)n.y;
        level.normals[3 * i + 2] = (float)n.z;
    }
    // Equal points become one, in the order of material, height, y, x, normal, UV. A point that no triangle uses goes.
    auto compare = [&](uint32_t a, uint32_t b) {
        if (kindOf[a] != kindOf[b]) return kindOf[a] < kindOf[b] ? -1 : 1;
        const float x[8] = {level.positions[3 * a + 2], level.positions[3 * a + 1], level.positions[3 * a], level.normals[3 * a], level.normals[3 * a + 1], level.normals[3 * a + 2], level.uvs[2 * a], level.uvs[2 * a + 1]};
        const float y[8] = {level.positions[3 * b + 2], level.positions[3 * b + 1], level.positions[3 * b], level.normals[3 * b], level.normals[3 * b + 1], level.normals[3 * b + 2], level.uvs[2 * b], level.uvs[2 * b + 1]};
        for (int k = 0; k < 8; ++k) if (x[k] != y[k]) return x[k] < y[k] ? -1 : 1;
        return 0;
    };
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) { const int c = compare(a, b); return c ? c < 0 : a < b; });
    SeamOutput out;
    std::vector<uint32_t> number(points, 0);
    for (size_t i = 0; i < points; ++i) {
        const uint32_t p = order[i];
        if (kindOf[p] < 0) continue;
        if (out.source.empty() || compare(order[i - 1], p) != 0) {
            out.positions.insert(out.positions.end(), &level.positions[3 * p], &level.positions[3 * p] + 3);
            out.normals.insert(out.normals.end(), &level.normals[3 * p], &level.normals[3 * p] + 3);
            out.uvs.insert(out.uvs.end(), &level.uvs[2 * p], &level.uvs[2 * p] + 2);
            out.source.push_back(level.source[p]);
        }
        number[p] = (uint32_t)out.source.size() - 1;
    }
    out.materials = level.materials;
    out.indices.reserve(level.indices.size());
    for (size_t f = 0; f < triangles; ++f) {
        const uint32_t t[3] = {number[level.indices[3 * f]], number[level.indices[3 * f + 1]], number[level.indices[3 * f + 2]]};
        const size_t k = t[0] <= t[1] && t[0] <= t[2] ? 0 : t[1] <= t[2] ? 1 : 2;
        out.indices.insert(out.indices.end(), {t[k], t[(k + 1) % 3], t[(k + 2) % 3]});
    }
    level = std::move(out);
}

// ---------------------------------------------------------------------------------------------- as simplify_qem_to_tri_target()

uint32_t simplify_seams_to_tri_target(const std::vector<SkinnedPBRVertex>& inVerts, const std::vector<uint16_t>& inIdx, const int32_t* rangeStarts,
                                      const int32_t* rangeCounts, uint32_t rangeCount, uint32_t targetTris, std::vector<SkinnedPBRVertex>& outVerts,
                                      std::vector<uint16_t>& outIdx, std::vector<int32_t>& outRangeStarts, std::vector<int32_t>& outRangeCounts,
                                      const SimplifyParams& params, SimplifyStats& stats) {
    outVerts.clear();
    outIdx.clear();
    outRangeStarts.clear();
    outRangeCounts.clear();
    stats = SimplifyStats();
    stats.targetTris = targetTris;
    stats.trisIn = inIdx.size() / 3;
    if (inVerts.empty() || inIdx.size() < 3) return 0;
    // Something that hangs on bones keeps its triangles: nobody has checked what bends well.
    for (uint16_t i : inIdx)
        if (i < inVerts.size())
            for (float w : inVerts[i].jointWeights) if (w > 0) { stats.refusedWorn = 1; return 0; }
    // A material for each triangle, out of the ranges; triangles outside of every range are left out, as the other operator does.
    const bool cut = rangeCount > 0 && rangeStarts && rangeCounts;
    const uint32_t ranges = cut ? rangeCount : 1u;
    std::vector<uint32_t> indices;
    std::vector<int32_t> materials;
    for (uint32_t r = 0; r < ranges; ++r) {
        size_t from = 0, to = inIdx.size();
        if (cut) {
            from = (size_t)std::max(0, rangeStarts[r]);
            to = std::min(inIdx.size(), from + (size_t)std::max(0, rangeCounts[r]));
        }
        for (size_t k = from; k + 2 < to; k += 3) {
            if (inIdx[k] >= inVerts.size() || inIdx[k + 1] >= inVerts.size() || inIdx[k + 2] >= inVerts.size()) continue;
            indices.insert(indices.end(), {inIdx[k], inIdx[k + 1], inIdx[k + 2]});
            materials.push_back((int32_t)r);
        }
    }
    if (materials.empty()) return 0;
    SeamInput in;
    in.positions = inVerts[0].pos;
    in.normals = inVerts[0].normal;
    in.uvs = inVerts[0].texCoord;
    in.positionStride = in.normalStride = in.uvStride = sizeof(SkinnedPBRVertex);
    in.pointCount = (uint32_t)inVerts.size();
    in.indices = indices.data();
    in.materials = materials.data();
    in.triangleCount = (uint32_t)materials.size();
    SeamSimplifier work(in, params);
    if (work.good()) work.run(targetTris);
    stats = work.stats();
    if (!work.good() || stats.cancelled) return 0;
    const SeamOutput out = work.result();
    if (out.source.size() < 3 || out.source.size() > 65535) return 0;
    outVerts.reserve(out.source.size());
    for (size_t i = 0; i < out.source.size(); ++i) {
        SkinnedPBRVertex p = inVerts[out.source[i]];
        std::memcpy(p.pos, &out.positions[3 * i], sizeof p.pos);
        std::memcpy(p.normal, &out.normals[3 * i], sizeof p.normal);
        std::memcpy(p.texCoord, &out.uvs[2 * i], sizeof p.texCoord);
        // The tangent of the point it comes from, square to the new normal again.
        const V3 n{p.normal[0], p.normal[1], p.normal[2]}, t{p.tangent[0], p.tangent[1], p.tangent[2]}, square = t - n * dot(n, t);
        if (length(square) > 1e-6) {
            const V3 q = unit(square);
            p.tangent[0] = (float)q.x;
            p.tangent[1] = (float)q.y;
            p.tangent[2] = (float)q.z;
        }
        outVerts.push_back(p);
    }
    outRangeStarts.assign(ranges, 0);
    outRangeCounts.assign(ranges, 0);
    size_t f = 0;
    for (uint32_t r = 0; r < ranges; ++r) {
        outRangeStarts[r] = (int32_t)outIdx.size();
        for (; f < out.materials.size() && out.materials[f] == (int32_t)r; ++f)
            for (size_t k = 0; k < 3; ++k) outIdx.push_back((uint16_t)out.indices[3 * f + k]);
        outRangeCounts[r] = (int32_t)outIdx.size() - outRangeStarts[r];
    }
    return (uint32_t)outVerts.size();
}
