// The seam rule of mesh_simplify_seams.h: its cases one by one, and random meshes.
//
//   seam_test [how many random meshes] [first seed]
//   seam_test hostile [all | part of a name] [seconds for each]      what strangers send: it has to end, and what comes out has to be in order
//
// The numbers in brackets are the cases in the header. What must hold for every mesh:
//   closed stays closed    no edge is open that was not open before; open edges stay on the line of the old ones
//   nothing else           no edge has more than two triangles if none had before, no triangle looks inwards, no material appears
//   it says what it did    no corner is farther away than twice the distance it reports
//   the same again         the same mesh gives the same bytes, also when it stops on the way and goes on
//   slices                 work() gives the same bytes in slices of 0 and of 1 ms as in one call, also when the limit goes up and down
//   its own books          audit(): the triangles around every place hang together from side to side
//   nothing forgotten      where it stops because nothing may go any more, a second look at every edge finds nothing either
//   rounding               roundLevel() opens nothing, turns nothing over, and moves no point farther than it may
//
// mesh_simplify_seams.cpp is also built with a mistake in it (-DSEAM_PLANT=1 to 13); then this test has to fail:
//   1 one side of a seam stays behind   2 neighbours in common are not looked at   3 held points may go   4 a chart gets the UV of another one
//   5 seams and rims cost nothing when they leave their line   6 turned triangles are not looked at   7 materials are not looked at
//   8 rounding looks at every point alone, not at all points of a spot together   9 a slice that starts among the edges of a point leaves out
//     the rest of them                                 10 after a collapse only its own place is looked at again, not those beside it
//   11 a read outside of a table (only for the build that checks every index)
//   12 of two steps that cost nothing it does not take the one with less to look at (only for "hostile": a flat sheet is not ready in time)
//   13 of several layers at one edge two take the same partner
//
// Exit 0 = all is well, 1 = something is wrong.
#include "judge.h"
#include "level_file.h"

#include "../../mesh_simplify.h"
#include "../../mesh_simplify_seams.h"

#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <csignal>
#include <cstdlib>
#include <functional>
#include <limits>
#include <map>
#include <set>
#include <string>

#ifdef _WIN32
#include <windows.h>
#include <psapi.h>
#undef near                                  // it takes these two words for itself
#undef far
#endif

namespace {

using P3 = std::array<double, 3>;
struct Corner { P3 at, normal; std::array<double, 2> uv; };

struct Dice {
    uint64_t state;
    uint64_t next() {
        uint64_t z = (state += 0x9E3779B97F4A7C15ull);
        z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ull;
        z = (z ^ (z >> 27)) * 0x94D049BB133111EBull;
        return z ^ (z >> 31);
    }
    double real() { return (double)(next() >> 11) * (1.0 / 9007199254740992.0); }
    int from(int low, int high) { return low + (int)(next() % (uint64_t)(high - low + 1)); }       // both ends belong to it
    bool one(double chance) { return real() < chance; }
};

// ---------------------------------------------------------------------------------------------- meshes

// Collects triangles. Equal points of one material are one point.
class Maker {
public:
    void triangle(int32_t material, const Corner& a, const Corner& b, const Corner& c) {
        One& one = parts[material];
        one.part.material = material;
        for (const Corner* q : {&a, &b, &c}) {
            const std::array<float, 8> row = {(float)q->at[0], (float)q->at[1], (float)q->at[2], (float)q->normal[0], (float)q->normal[1], (float)q->normal[2], (float)q->uv[0], (float)q->uv[1]};
            const auto it = one.number.emplace(row, one.part.points()).first;
            if (it->second == one.part.points()) {
                one.part.positions.insert(one.part.positions.end(), row.begin(), row.begin() + 3);
                one.part.normals.insert(one.part.normals.end(), row.begin() + 3, row.begin() + 6);
                one.part.uvs.insert(one.part.uvs.end(), row.begin() + 6, row.end());
            }
            one.part.indices.push_back(it->second);
        }
    }
    void square(int32_t material, const Corner& a, const Corner& b, const Corner& c, const Corner& d) {
        triangle(material, a, b, c);
        triangle(material, a, c, d);
    }
    Level done() const {
        Level out;
        for (const auto& p : parts) out.push_back(p.second.part);
        return out;
    }

private:
    struct One { LevelPart part; std::map<std::array<float, 8>, uint32_t> number; };
    std::map<int32_t, One> parts;
};

constexpr double kTurn = 6.283185307179586;
double length(const P3& a) { return std::sqrt(a[0] * a[0] + a[1] * a[1] + a[2] * a[2]); }

// k x k squares on each side, hard edges, a chart for each side.
void box(Maker& m, int k, P3 size = {1, 1, 1}, P3 at = {0, 0, 0}, bool smooth = false) {
    for (int side = 0; side < 6; ++side) {
        const size_t axis = (size_t)(side / 2);
        const double way = side % 2 ? 1 : -1;
        size_t u = (axis + 1) % 3, v = (axis + 2) % 3;
        if (way < 0) std::swap(u, v);
        auto corner = [&](int i, int j) {
            P3 p{}, n{};
            p[axis] = way * 0.5;
            p[u] = (double)i / k - 0.5;
            p[v] = (double)j / k - 0.5;
            n[axis] = way;
            if (smooth) for (size_t a = 0; a < 3; ++a) n[a] = p[a] / length(p);
            for (size_t a = 0; a < 3; ++a) p[a] = p[a] * size[a] + at[a];
            return Corner{p, n, {((double)i / k + side % 3) / 3, ((double)j / k + side / 3) / 2}};
        };
        for (int i = 0; i < k; ++i)
            for (int j = 0; j < k; ++j) m.square(0, corner(i, j), corner(i + 1, j), corner(i + 1, j + 1), corner(i, j + 1));
    }
}

// A cylinder of 2 m, smooth around; its texture is cut along one side; caps with hard edges. two: another material above the middle.
void tube(Maker& m, int k, int rings, bool cut = true, bool caps = true, bool two = false) {
    auto side = [&](int i, int j) {
        const double a = kTurn * (i % k) / k;
        return Corner{{0.5 * std::cos(a), 0.5 * std::sin(a), 2.0 * j / rings}, {std::cos(a), std::sin(a), 0}, {(double)(cut ? i : i % k) / k, (double)j / rings}};
    };
    for (int j = 0; j < rings; ++j)
        for (int i = 0; i < k; ++i) m.square(two && 2 * j >= rings ? 1 : 0, side(i, j), side(i + 1, j), side(i + 1, j + 1), side(i, j + 1));
    for (int j = 0; caps && j <= rings; j += rings) {
        auto rim = [&](int i) {
            const double a = kTurn * (i % k) / k;
            return Corner{{0.5 * std::cos(a), 0.5 * std::sin(a), 2.0 * j / rings}, {0, 0, j ? 1.0 : -1.0}, {2 + std::cos(a), std::sin(a)}};
        };
        for (int i = 1; i < k - 1; ++i) {
            if (j) m.triangle(two ? 1 : 0, rim(0), rim(i), rim(i + 1));
            else m.triangle(0, rim(i + 1), rim(i), rim(0));
        }
    }
}

using Pick = std::function<int(int, int)>;
int none(int, int) { return 0; }

// An open sheet of 1 m; back = a second layer at the same points that looks the other way.
void sheet(Maker& m, int k, int l, double bump = 0, bool back = false, const Pick& chart = none, const Pick& material = none) {
    auto corner = [&](int i, int j, double way, int c) {
        const double x = (double)i / k, y = (double)j / l;
        return Corner{{x, y, bump * std::sin(5 * x) * std::cos(4 * y)}, {0, 0, way}, {x + 3 * c, y}};
    };
    for (int i = 0; i < k; ++i)
        for (int j = 0; j < l; ++j) {
            const int c = chart(i, j);
            m.square(material(i, j), corner(i, j, 1, c), corner(i + 1, j, 1, c), corner(i + 1, j + 1, 1, c), corner(i, j + 1, 1, c));
            if (back) m.square(material(i, j), corner(i, j + 1, -1, c), corner(i + 1, j + 1, -1, c), corner(i + 1, j, -1, c), corner(i, j, -1, c));
        }
}

// A flat sheet with a cut in its texture from the rim to the middle. Below the middle the two sides of the cut move apart, there they meet.
void slit(Maker& m) {
    auto corner = [](int i, int j, bool right) {
        const double x = i / 8.0, y = j / 8.0;
        return Corner{{x, y, 0}, {0, 0, 1}, {x + (right && y < 0.5 ? 0.5 * (0.5 - y) : 0), y}};
    };
    for (int i = 0; i < 8; ++i)
        for (int j = 0; j < 8; ++j) m.square(0, corner(i, j, i >= 4), corner(i + 1, j, i >= 4), corner(i + 1, j + 1, i >= 4), corner(i, j + 1, i >= 4));
}

// A ball, or a ring, with the texture of a globe: cut along one side, and at each pole a UV for every triangle. flat: no smoothing.
void ball(Maker& m, int k, int l, bool ring = false, bool flat = false, double wild = 0, Dice* dice = nullptr) {
    std::map<std::array<int, 3>, double> move;
    auto key = [](const P3& p) { return std::array<int, 3>{(int)std::lround(p[0] * 1e6), (int)std::lround(p[1] * 1e6), (int)std::lround(p[2] * 1e6)}; };
    auto corner = [&](int i, int j) {
        const double a = kTurn * (i % k) / k, b = (ring ? kTurn * (j % l) : kTurn / 2 * j) / l, r = 1 + 0.4 * std::sin(b);
        const P3 n = {std::sin(b) * std::cos(a), std::sin(b) * std::sin(a), -std::cos(b)};
        P3 p = ring ? P3{r * std::cos(a), r * std::sin(a), -0.4 * std::cos(b)} : n;
        if (wild > 0) {
            const auto it = move.emplace(key(p), 0).first;
            if (it->second == 0) it->second = 1 + wild * (dice->real() - 0.5);
            const double f = it->second;
            for (double& x : p) x *= f;
        }
        return Corner{p, n, {(double)i / k, (double)j / l}};
    };
    for (int i = 0; i < k; ++i)
        for (int j = 0; j < l; ++j) {
            const Corner q[4] = {corner(i, j), corner(i + 1, j), corner(i + 1, j + 1), corner(i, j + 1)};
            for (int half = 0; half < 2; ++half) {
                Corner c[3] = {q[0], q[half + 1], q[half + 2]};
                if (key(c[0].at) == key(c[1].at) || key(c[1].at) == key(c[2].at) || key(c[0].at) == key(c[2].at)) continue;
                if (flat) {
                    P3 e{}, f{};
                    for (size_t x = 0; x < 3; ++x) { e[x] = c[1].at[x] - c[0].at[x]; f[x] = c[2].at[x] - c[0].at[x]; }
                    P3 n = {e[1] * f[2] - e[2] * f[1], e[2] * f[0] - e[0] * f[2], e[0] * f[1] - e[1] * f[0]};
                    const double s = length(n);
                    for (Corner& x : c) x.normal = {n[0] / s, n[1] / s, n[2] / s};
                }
                m.triangle(0, c[0], c[1], c[2]);
            }
        }
}

template <class F, class... A> Level make(F f, A... a) {
    Maker m;
    f(m, a...);
    return m.done();
}

// Cuts a mesh into random charts and materials: patches that grow over their neighbours, each with a place of its own in the texture.
Level patchy(const Level& level, Dice& dice, int charts, int materials) {
    std::vector<std::array<Corner, 3>> all;
    std::map<std::array<float, 3>, int> spots;
    std::map<std::array<int, 2>, std::vector<size_t>> beside;
    std::vector<std::array<int, 3>> spot;
    for (const LevelPart& p : level)
        for (size_t i = 0; i < p.indices.size(); i += 3) {
            std::array<Corner, 3> t;
            std::array<int, 3> w{};
            for (size_t k = 0; k < 3; ++k) {
                const size_t x = p.indices[i + k];
                t[k] = {{p.positions[3 * x], p.positions[3 * x + 1], p.positions[3 * x + 2]}, {p.normals[3 * x], p.normals[3 * x + 1], p.normals[3 * x + 2]}, {p.uvs[2 * x], p.uvs[2 * x + 1]}};
                w[k] = spots.emplace(std::array<float, 3>{p.positions[3 * x], p.positions[3 * x + 1], p.positions[3 * x + 2]}, (int)spots.size()).first->second;
            }
            for (size_t k = 0; k < 3; ++k) beside[{std::min(w[k], w[(k + 1) % 3]), std::max(w[k], w[(k + 1) % 3])}].push_back(all.size());
            all.push_back(t);
            spot.push_back(w);
        }
    auto patches = [&](int count) {
        std::vector<int> own(all.size(), -1);
        std::vector<std::pair<size_t, int>> todo;
        for (int k = 0; k < count; ++k) todo.push_back({(size_t)dice.from(0, (int)all.size() - 1), k});
        while (!todo.empty()) {
            const size_t at = (size_t)dice.from(0, (int)todo.size() - 1);
            const auto one = todo[at];
            todo[at] = todo.back();
            todo.pop_back();
            if (own[one.first] >= 0) continue;
            own[one.first] = one.second;
            for (size_t k = 0; k < 3; ++k) {
                const auto& w = spot[one.first];
                for (size_t g : beside[{std::min(w[k], w[(k + 1) % 3]), std::max(w[k], w[(k + 1) % 3])}]) if (own[g] < 0) todo.push_back({g, one.second});
            }
        }
        for (int& x : own) x = std::max(x, 0);
        return own;
    };
    const std::vector<int> c = patches(charts), m = patches(materials);
    Maker out;
    for (size_t f = 0; f < all.size(); ++f) {
        for (Corner& x : all[f]) x.uv[0] += 3 * c[f];
        out.triangle(m[f], all[f][0], all[f][1], all[f][2]);
    }
    return out.done();
}

// ---------------------------------------------------------------------------------------------- running and checking

struct Table {                             // a level as the operator takes it
    std::vector<float> positions, normals, uvs;
    std::vector<uint32_t> indices;
    std::vector<int32_t> materials;
    SeamInput input() const {
        SeamInput in;
        in.positions = positions.data();
        in.normals = normals.data();
        in.uvs = uvs.data();
        in.pointCount = (uint32_t)(positions.size() / 3);
        in.indices = indices.data();
        in.materials = materials.data();
        in.triangleCount = (uint32_t)materials.size();
        return in;
    }
};

Table tableOf(const Level& level) {
    Table t;
    for (const LevelPart& p : level) {
        const uint32_t before = (uint32_t)(t.positions.size() / 3);
        t.positions.insert(t.positions.end(), p.positions.begin(), p.positions.end());
        t.normals.insert(t.normals.end(), p.normals.begin(), p.normals.end());
        t.uvs.insert(t.uvs.end(), p.uvs.begin(), p.uvs.end());
        for (uint32_t i : p.indices) t.indices.push_back(before + i);
        t.materials.insert(t.materials.end(), p.triangles(), p.material);
    }
    return t;
}

Level levelOf(const SeamOutput& o) {
    std::map<int32_t, LevelPart> parts;
    std::map<std::pair<int32_t, uint32_t>, uint32_t> number;
    for (size_t i = 0; i < o.indices.size(); ++i) {
        const int32_t m = o.materials[i / 3];
        const uint32_t x = o.indices[i];
        LevelPart& p = parts[m];
        p.material = m;
        const auto it = number.emplace(std::make_pair(m, x), p.points()).first;
        if (it->second == p.points()) {
            p.positions.insert(p.positions.end(), &o.positions[3 * x], &o.positions[3 * x] + 3);
            p.normals.insert(p.normals.end(), &o.normals[3 * x], &o.normals[3 * x] + 3);
            p.uvs.insert(p.uvs.end(), &o.uvs[2 * x], &o.uvs[2 * x] + 2);
        }
        p.indices.push_back(it->second);
    }
    Level out;
    for (const auto& p : parts) out.push_back(p.second);
    return out;
}

bool same(const SeamOutput& a, const SeamOutput& b) {
    return a.positions == b.positions && a.normals == b.normals && a.uvs == b.uvs && a.source == b.source && a.indices == b.indices && a.materials == b.materials;
}

struct Result { Level level; SimplifyStats stats; std::vector<std::string> wrong; };

struct Goal { uint32_t target; double limit; };

// One goal after the other with work(), in slices of so many milliseconds (-1 = no slices), and the mesh after each of them.
std::vector<SeamOutput> sliced(const Table& t, const SimplifyParams& params, const std::vector<Goal>& goals, int milliseconds, size_t& slices) {
    SeamSimplifier work(t.input(), params);
    std::vector<SeamOutput> out;
    slices = 0;
    for (const Goal& g : goals) {
        while (work.work(g.target, g.limit, milliseconds < 0 ? 1000000 : milliseconds) && slices < 100000000) ++slices;
        out.push_back(work.result());
    }
    return out;
}

std::string text(double x) {
    char s[40];
    std::snprintf(s, sizeof s, "%.4g", x);
    return s;
}

// After each round it looks only at the edges beside a collapse. When it says that nothing may go any more, a look at all of them must find
// nothing either.
std::string forgotten(const Table& t, const SimplifyParams& params, uint32_t target, double limit) {
    SeamSimplifier work(t.input(), params);
    while (work.work(target, limit, 1000)) {}
    const uint32_t left = work.triangles();
    if (left <= target) return "";
    work.priceAgain();
    while (work.work(target, limit, 1000)) {}
    if (work.triangles() == left) return "";
    return "it stops at " + std::to_string(left) + " triangles, and another look at every edge takes it to " + std::to_string(work.triangles());
}

// The same triangle a second time, in one material: the operator takes it out before all else. Only then one can say what is open.
Level withoutDoubles(Level level) {
    for (LevelPart& p : level) {
        std::set<std::array<uint32_t, 3>> met;
        std::vector<uint32_t> kept;
        for (size_t i = 0; i < p.indices.size(); i += 3) {
            std::array<uint32_t, 3> t = {p.indices[i], p.indices[i + 1], p.indices[i + 2]};
            std::rotate(t.begin(), std::min_element(t.begin(), t.end()), t.end());
            if (met.insert(t).second) kept.insert(kept.end(), t.begin(), t.end());
        }
        p.indices = kept;
    }
    return level;
}

// touching: several shells that share points; after a while they may share an edge. soup: triangles between a few random points, where the
// distance to a plane says little about the distance to a triangle.
Result run(const Level& level, uint32_t target, bool free, double limit = 0, bool touching = false, bool soup = false) {
    Result r;
    const Table t = tableOf(level);
    SimplifyParams params;
    params.seamsTogether = true;
    params.seamJunctionsMove = free;
    params.maxErrWorld = limit;
    SeamSimplifier work(t.input(), params);
    if (!work.good()) {
        r.wrong.push_back("it does not want the mesh");
        return r;
    }
    std::string trouble = work.audit();
    if (!trouble.empty()) r.wrong.push_back("its books before anything went: " + trouble);
    work.run(target);
    trouble = work.audit();
    if (!trouble.empty()) r.wrong.push_back("its books: " + trouble);
    const SeamOutput out = work.result();
    r.stats = work.stats();
    r.level = levelOf(out);
    if (out.indices.size() != 3 * (size_t)work.triangles()) r.wrong.push_back("it says " + std::to_string(work.triangles()) + " triangles and gives " + std::to_string(out.indices.size() / 3));
    // The same again, and with a stop on the way.
    SeamSimplifier again(t.input(), params);
    const uint32_t half = target + (work.stats().trisIn > target ? (uint32_t)(work.stats().trisIn - target) / 2 : 0);
    again.run(half);
    again.run(target);
    if (!same(out, again.result())) r.wrong.push_back("another result when it stops on the way and goes on");
    const double size = 2 * halfDiagonal(level), own = r.stats.maxGeoErrAccepted, near = 1.5 * own + 2e-6 * size;
    // work(): the goal alone is what run() does. Then goals whose limit goes up, down and up again, in one piece and in slices.
    size_t none = 0, many = 0, some = 0;
    if (!same(out, sliced(t, params, {{target, limit}}, 0, many)[0])) r.wrong.push_back("another result in slices than in one piece");
    const std::vector<Goal> goals = {{half, 0.002 * size}, {half, 0}, {target, 0.01 * size}, {target, 0}};
    const std::vector<SeamOutput> whole = sliced(t, params, goals, -1, none), small = sliced(t, params, goals, 0, many), larger = sliced(t, params, goals, 1, some);
    for (size_t i = 0; i < goals.size(); ++i) {
        if (!same(whole[i], small[i])) r.wrong.push_back("goal " + std::to_string(i + 1) + ": another result in slices of 0 ms");
        if (!same(whole[i], larger[i])) r.wrong.push_back("goal " + std::to_string(i + 1) + ": another result in slices of 1 ms");
    }
    if (none || (r.stats.collapsesAccepted && many < 2)) r.wrong.push_back("it does not come back when it should: " + std::to_string(none) + " and " + std::to_string(many) + " slices");

    for (const double most : {limit, 0.003 * size}) {
        const std::string more = forgotten(t, params, target, most);
        if (!more.empty()) r.wrong.push_back(more);
    }

    const Level clean = soup ? withoutDoubles(level) : level;
    const Verdict before = judge(clean, clean, near, 1, 1), after = judge(level, r.level, near, 400, 1);
    if (!before.open && after.open) r.wrong.push_back("closed before, now " + std::to_string(after.open) + " open edges");
    if (before.open && after.holes && !soup) r.wrong.push_back(std::to_string(after.holes) + " open edges are not where the open ones were");
    if (before.open && !after.open && !soup) r.wrong.push_back("open before, now closed");
    if (!before.many && after.many && !touching && !soup) r.wrong.push_back(std::to_string(after.many) + " edges have more than two triangles, none had");
    if (after.over && !soup) r.wrong.push_back(std::to_string(after.over) + " triangles look inwards");
    const double apart = cornersApart(level, r.level);
    if (apart > 2 * own + 2e-6 * size && !soup) r.wrong.push_back("a corner is " + text(apart) + " away, and it says " + text(own));
    std::set<int32_t> materials;
    for (const LevelPart& p : level) materials.insert(p.material);
    for (const LevelPart& p : r.level) if (!materials.count(p.material)) r.wrong.push_back("a material from nowhere");
    if (limit > 0 && own > limit * 1.000001) r.wrong.push_back("it went over its limit: " + text(own));
    // Where nothing had to move, the texture must not have moved either.
    if (limit > 0 && limit <= 1e-5 && !soup) {
        const Verdict v = judge(level, r.level, 1e-6 * size, 2000, 2);
        if (v.slide > 1e-4 * size) r.wrong.push_back("the texture slides by " + text(v.slide) + " where nothing had to move");
        if (v.wrong > 0) r.wrong.push_back("a material is where it was not, on " + text(100 * v.wrong) + " % of the area");
    }
    return r;
}

// roundLevel(): no point goes farther than it may, nothing opens, nothing turns over, and the numbers really have fewer digits.
std::vector<std::string> rounding(const Level& level, double step, int partsOfNormal) {
    std::vector<std::string> wrong;
    SeamOutput a;
    const Table t = tableOf(level);
    a.positions = t.positions;
    a.normals = t.normals;
    a.uvs = t.uvs;
    a.indices = t.indices;
    a.materials = t.materials;
    for (uint32_t i = 0; i < t.positions.size() / 3; ++i) a.source.push_back(i);
    SeamOutput b = a, c = a;
    roundLevel(b, step, partsOfNormal);
    roundLevel(c, step, partsOfNormal);
    if (!same(b, c)) wrong.push_back("another result the second time");
    if (b.indices.size() != a.indices.size() || b.materials != a.materials) wrong.push_back("triangles have gone or changed their material");
    if (b.source.size() > a.source.size()) wrong.push_back("there are more points than before");
    const Level after = levelOf(b);
    const double size = 2 * halfDiagonal(level);
    const Verdict v0 = judge(level, level, 1e-6 * size, 1, 1), v1 = judge(level, after, 2 * step + 1e-6 * size, 100, 1);
    if (!v0.open && v1.open) wrong.push_back("closed before, now " + std::to_string(v1.open) + " open edges");
    if (step < 0.01 * size && v0.open != v1.open) wrong.push_back(std::to_string(v0.open) + " open edges before, " + std::to_string(v1.open) + " now");
    std::array<float, 3> low = {1e30f, 1e30f, 1e30f}, high = {-1e30f, -1e30f, -1e30f};
    for (size_t i = 0; i < a.positions.size(); ++i) {
        low[i % 3] = std::min(low[i % 3], a.positions[i]);
        high[i % 3] = std::max(high[i % 3], a.positions[i]);
    }
    size_t moved = 0, busy = 0;
    std::string first;
    for (size_t i = 0; i < b.positions.size(); ++i) {
        const float x = b.positions[i], was = a.positions[3 * (size_t)b.source[i / 3] + i % 3];
        if (std::fabs(x - was) > 0.51 * step + 1e-6 * size) wrong.push_back("a point has moved by " + text(std::fabs(x - was)) + ", " + text(step / 2) + " was allowed");
        const double reach = (double)high[i % 3] - low[i % 3];
        // The two ends of the box stay, and what comes near to the upper one goes there. A float has only so many digits itself.
        if (x == was || x == high[i % 3] || !(reach > 0) || reach * 2 / 65535 > step) continue;
        ++moved;
        const double k = (x - (double)low[i % 3]) / reach * 65535, digits = std::fabs(x) * 6e-8 / reach * 65535;
        if (std::fabs(k - std::round(k)) <= 0.01 + digits && !(digits < 0.4 && ((long)std::lround(k) & 1))) continue;
        if (!busy++) first = "; " + text(was) + " became " + text(x) + ", number " + std::to_string(k) + " between " + text(low[i % 3]) + " and " + text(high[i % 3]) + ", the step is " + text(step);
    }
    if (busy) wrong.push_back(std::to_string(busy) + " of " + std::to_string(moved) + " numbers do not lie on the grid of the asset" + first);
    return wrong;
}

int failures = 0, printed = 0;

void report(const std::string& what, const std::vector<std::string>& wrong) {
    if (wrong.empty()) return;
    ++failures;
    if (++printed <= 40) std::printf("  WRONG %s: %s\n", what.c_str(), wrong[0].c_str());
}

// Does the level have a point there, to the bit?
bool hasPoint(const Level& level, P3 p) {
    for (const LevelPart& q : level)
        for (size_t i = 0; i < q.positions.size(); i += 3)
            if (q.positions[i] == (float)p[0] && q.positions[i + 1] == (float)p[1] && q.positions[i + 2] == (float)p[2]) return true;
    return false;
}

struct Expect { int triangles = -1, places = -1, held = -1; std::vector<P3> points; };       // points: they stay, to the bit

void one(const std::string& name, const Level& level, uint32_t target, bool free, double limit, const Expect& e, bool touching = false) {
    const std::string full = name + (free ? " (free)" : " (strict)");
    Result r = run(level, target, free, limit, touching);
    if (e.triangles >= 0 && trianglesOf(r.level) != (uint32_t)e.triangles) r.wrong.push_back(std::to_string(trianglesOf(r.level)) + " triangles instead of " + std::to_string(e.triangles));
    if (e.places >= 0 && r.stats.placesIn != (uint64_t)e.places) r.wrong.push_back(std::to_string(r.stats.placesIn) + " places instead of " + std::to_string(e.places));
    if (e.held >= 0 && r.stats.placesHeldIn != (uint64_t)e.held) r.wrong.push_back(std::to_string(r.stats.placesHeldIn) + " held places instead of " + std::to_string(e.held));
    if (!free) for (const P3& p : e.points) if (!hasPoint(r.level, p)) r.wrong.push_back("a held point has gone: " + text(p[0]) + " " + text(p[1]) + " " + text(p[2]));
    report(full, r.wrong);
}

void cases() {
    const double nothing = 1e-6;            // only what costs nothing may go
    for (int free = 0; free < 2; ++free) {
        const bool f = free != 0;
        // [1] [2] [5] Every side is flat: only the 8 corners are needed. 98 places: 54 inside the sides, 36 on the edges, 8 corners.
        std::vector<P3> corners;
        for (int i = 0; i < 8; ++i) corners.push_back({i & 1 ? 0.5 : -0.5, i & 2 ? 0.5 : -0.5, i & 4 ? 0.5 : -0.5});
        one("a box with hard edges", make([](Maker& m) { box(m, 4); }), 1, f, nothing, {12, 98, 8, corners});
        {
            Level halves = make([](Maker& m) { box(m, 4); });
            for (float& x : halves[0].normals) x *= 0.5f;
            one("a box with normals of length 0.5", halves, 1, f, nothing, {12, 98, 8, corners});
        }
        // [2] [3] [5] [8] The texture is cut along one side; the two ends of the cut lie on the hard edges of the caps, where three seams meet.
        one("a tube, cut along one side", make([](Maker& m) { tube(m, 12, 6); }), 8, f, 0, {8, 84, 2, {{0.5, 0, 0}, {0.5, 0, 2}}});
        // The same with work(). As long as only what costs nothing may go, all 12 sides stay: 24 triangles around, 10 on each cap. When the
        // limit goes away, it has to get as far as above.
        {
            const Table t = tableOf(make([](Maker& m) { tube(m, 12, 6); }));
            SimplifyParams params;
            params.seamsTogether = true;
            params.seamJunctionsMove = f;
            SeamSimplifier work(t.input(), params);
            while (work.work(8, nothing, 0)) {}
            const uint32_t flat = work.triangles();
            while (work.work(8, 0, 0)) {}
            std::vector<std::string> wrong;
            if (flat != 44 || work.triangles() != 8) wrong.push_back(std::to_string(flat) + " and " + std::to_string(work.triangles()) + " triangles instead of 44 and 8");
            report(std::string("a limit that goes up") + (f ? " (free)" : " (strict)"), wrong);
        }
        // [6] The same with a rim instead of each cap.
        one("a tube without caps", make([](Maker& m) { tube(m, 12, 6, true, false); }), 8, f, 0, {-1, 84, 2, {{0.5, 0, 0}, {0.5, 0, 2}}});
        // [7] Two materials, and the texture goes on over the line between them. That line stays at half height.
        {
            const Level level = make([](Maker& m) { tube(m, 12, 8, false, true, true); });
            Result r = run(level, 40, f);
            size_t shared = 0;
            for (size_t i = 0; r.level.size() == 2 && i < r.level[0].positions.size(); i += 3) {
                const float *p = &r.level[0].positions[i];
                if (!hasPoint({r.level[1]}, {p[0], p[1], p[2]})) continue;
                ++shared;
                if (std::fabs(p[2] - 1) > 0.02) r.wrong.push_back("the line between two materials has moved by " + text(std::fabs(p[2] - 1)));
            }
            if (shared < 3) r.wrong.push_back("the two materials do not meet any more");
            report(std::string("two materials") + (f ? " (free)" : " (strict)"), r.wrong);
        }
        // [6] A flat sheet needs its 4 corners. With a bump it has to bend, and its rim stays on its line.
        one("a flat sheet", make([](Maker& m) { sheet(m, 6, 5); }), 1, f, nothing, {2, 42, 0, {}});
        one("a sheet with a bump", make([](Maker& m) { sheet(m, 9, 8, 0.15); }), 20, f, 0, {20, 90, 0, {}});
        // [6] A seam from rim to rim: its two ends stay. One with a corner. [4] One that ends in the middle of the sheet. [5] Four charts
        // in one point.
        one("two charts", make([](Maker& m) { sheet(m, 8, 6, 0, false, [](int i, int) { return i >= 4; }); }), 1, f, nothing, {4, 63, 2, {{0.5, 0, 0}, {0.5, 1, 0}}});
        one("a seam with a corner", make([](Maker& m) { sheet(m, 8, 8, 0, false, [](int i, int j) { return i >= 4 && j < 4; }); }), 1, f, nothing, {6, 81, 2, {{0.5, 0, 0}, {1, 0.5, 0}}});
        one("a seam that ends", make(slit), 1, f, nothing, {6, 81, 2, {{0.5, 0, 0}, {0.5, 0.5, 0}}});
        one("four charts in one point", make([](Maker& m) { sheet(m, 8, 8, 0, false, [](int i, int j) { return (i >= 4) + 2 * (j >= 4); }); }), 1, f, nothing,
            {8, 81, 5, {{0.5, 0.5, 0}, {0.5, 0, 0}, {0.5, 1, 0}, {0, 0.5, 0}, {1, 0.5, 0}}});
        one("two materials and two charts across", make([](Maker& m) { sheet(m, 8, 8, 0, false, [](int, int j) { return j >= 4; }, [](int i, int) { return i >= 4; }); }), 1, f, nothing,
            {8, 81, 5, {{0.5, 0.5, 0}}});
        // [11] Two layers: 25 places inside each, 24 on the rim they share. One square wide, all places lie on the rim, and two edges run
        // from one side to the other, front and back.
        one("a leaf", make([](Maker& m) { sheet(m, 6, 6, 0, true); }), 1, f, nothing, {4, 74, 0, {}});
        one("a narrow leaf", make([](Maker& m) { sheet(m, 1, 6, 0, true); }), 1, f, nothing, {4, 14, 0, {}});
        one("a bent leaf", make([](Maker& m) { sheet(m, 6, 6, 0.1, true); }), 20, f, 0, {20, 74, 0, {}});
        // [5] A pole has a UV for every triangle around it, and each of those seams ends at the next point [4].
        one("a globe", make([](Maker& m) { ball(m, 12, 8); }), 30, f, 0, {f ? 30 : 50, 86, 24, {}});
        one("a ring", make([](Maker& m) { ball(m, 14, 8, true); }), 40, f, 0, {40, 112, 1, {}});
        // Without smoothing every edge is hard, so strict holds every point. Free goes down all the same.
        one("a ball without smoothing", make([](Maker& m) { ball(m, 10, 7, false, true); }), 40, f, 0, {f ? 40 : 120, 62, 62, {}});
        // [9] [10] Boxes that share a corner, an edge, a side: each keeps its 12 triangles.
        const P3 beside[3] = {{1, 1, 1}, {1, 1, 0}, {1, 0, 0}};
        const char* names[3] = {"two boxes that share a corner", "two boxes that share an edge", "two boxes that share a side"};
        for (int k = 0; k < 3; ++k) {
            const P3 at = beside[k];
            one(names[k], make([at](Maker& m) { box(m, 3); box(m, 3, {1, 1, 1}, at); }), 1, f, nothing, {24, 112, 16, {}}, true);
        }
        // [10] The same box twice, every triangle: one of them is enough.
        {
            Level twice = make([](Maker& m) { box(m, 3); });
            const std::vector<uint32_t> once = twice[0].indices;
            twice[0].indices.insert(twice[0].indices.end(), once.begin(), once.end());
            one("a box twice", twice, 1, f, nothing, {12, 56, 8, {}}, true);
        }
        // [10] The same box twice, in two materials: two layers, and each goes down on its own. At the edges of the box every triangle has points of
        // its own, and the four of them lie at two angles: each has to find the one of its own material.
        {
            Level twice = make([](Maker& m) { box(m, 3); });
            const LevelPart once = twice[0];
            twice.push_back(once);
            twice[1].material = 1;
            one("a box twice, in two materials", twice, 24, f, 0, {24, 112, 16, corners}, true);
        }
        // [10] A third sheet stands on the middle of a flat one: an edge with three triangles. It stays in both modes.
        {
            Maker m;
            sheet(m, 4, 4);
            for (int j = 0; j < 4; ++j) {
                auto c = [&](int y, double z) { return Corner{{0.5, y / 4.0, z}, {1, 0, 0}, {5 + z, y / 4.0}}; };
                m.square(0, c(j, 0), c(j + 1, 0), c(j + 1, 0.5), c(j, 0.5));
            }
            Result r = run(m.done(), 1, f);
            for (int y = 0; y <= 4; ++y) if (!hasPoint(r.level, {0.5, y / 4.0, 0})) r.wrong.push_back("a point of an edge with three triangles has gone");
            report(std::string("a fin") + (f ? " (free)" : " (strict)"), r.wrong);
        }
    }
}

// The way in that the viewer has: 16 bits, ranges, tangents, and what it must refuse.
void wayIn() {
    std::vector<std::string> wrong;
    const Level level = make([](Maker& m) { tube(m, 12, 8, true, true, true); });
    std::vector<SkinnedPBRVertex> points, out;
    std::vector<uint16_t> indices, outIndices;
    std::vector<int32_t> starts, counts, outStarts, outCounts;
    for (const LevelPart& p : level) {
        const size_t before = points.size();
        for (uint32_t i = 0; i < p.points(); ++i) {
            SkinnedPBRVertex v{};
            for (size_t k = 0; k < 3; ++k) { v.pos[k] = p.positions[3 * i + k]; v.normal[k] = p.normals[3 * i + k]; }
            for (size_t k = 0; k < 2; ++k) v.texCoord[k] = p.uvs[2 * i + k];
            v.tangent[2] = v.tangent[3] = 1;
            v.color[0] = 7;
            points.push_back(v);
        }
        starts.push_back((int32_t)indices.size());
        counts.push_back((int32_t)p.indices.size());
        for (uint32_t i : p.indices) indices.push_back((uint16_t)(before + i));
    }
    SimplifyParams params;
    params.seamsTogether = params.seamJunctionsMove = true;
    auto go = [&](const std::vector<SkinnedPBRVertex>& from, const SimplifyParams& with) {
        return simplify_qem_to_tri_target(from, indices, starts.data(), counts.data(), (uint32_t)starts.size(), 60, out, outIndices, outStarts, outCounts, with);
    };
    uint32_t n = go(points, params);
    if (n < 3 || outIndices.size() != 180 || out.size() != n) wrong.push_back("it does not go down to 60 triangles: " + std::to_string(outIndices.size() / 3));
    if (outStarts.size() != 2 || outStarts[0] != 0 || outCounts[0] + outCounts[1] != 180 || outStarts[1] != outCounts[0]) wrong.push_back("the ranges do not fit");
    for (size_t r = 0; r < outStarts.size() && wrong.empty(); ++r)
        for (int32_t i = outStarts[r]; i < outStarts[r] + outCounts[r]; ++i) {
            const SkinnedPBRVertex& v = out.at(outIndices.at((size_t)i));
            const double t = std::fabs(v.tangent[0] * v.normal[0] + v.tangent[1] * v.normal[1] + v.tangent[2] * v.normal[2]);
            if (r == 0 ? v.pos[2] > 1.02f : v.pos[2] < 0.98f) { wrong.push_back("a triangle has the wrong material"); break; }
            if (v.color[0] != 7 || (std::fabs(v.normal[2]) < 0.99f && t > 1e-5)) { wrong.push_back("colour or tangent are lost"); break; }
        }
    if (simplify_last_stats().trisOut != 60 || simplify_last_stats().refusedWorn) wrong.push_back("the numbers it keeps are not those of this run");
    std::vector<SkinnedPBRVertex> worn = points, broken = points;
    worn[5].jointWeights[0] = 0.5f;
    if (go(worn, params) != 0 || !simplify_last_stats().refusedWorn || !out.empty()) wrong.push_back("it takes a mesh that hangs on bones");
    broken[9].texCoord[1] = std::numeric_limits<float>::infinity();
    if (go(broken, params) != 0 || simplify_last_stats().nonFiniteInput != 1) wrong.push_back("it takes numbers that are none");
    SimplifyParams phased = params;
    phased.survivorVerbatim = true;
    if (go(points, phased) != 0) wrong.push_back("it takes survivorVerbatim, which it does not know");
    if (simplify_qem_to_tri_target(points, {}, nullptr, nullptr, 0, 5, out, outIndices, outStarts, outCounts, params) != 0) wrong.push_back("it takes a mesh without triangles");
    // A run that somebody stops gives nothing back.
    simplify_set_cancel([] { return true; });
    const Table t = tableOf(make([](Maker& m) { ball(m, 60, 40); }));
    SeamSimplifier stopped(t.input(), params);
    stopped.run(100);
    simplify_set_cancel(nullptr);
    if (!stopped.stats().cancelled) wrong.push_back("it cannot be stopped");
    report("the way in", wrong);
}

// ---------------------------------------------------------------------------------------------- what strangers send

using Clock = std::chrono::steady_clock;
double since(Clock::time_point t) { return std::chrono::duration<double, std::milli>(Clock::now() - t).count(); }

double megabytes() {                         // the most this program has had so far
#ifdef _WIN32
    PROCESS_MEMORY_COUNTERS c;
    if (GetProcessMemoryInfo(GetCurrentProcess(), &c, sizeof c)) return (double)c.PeakWorkingSetSize / 1048576;
#endif
    return 0;
}

std::string only;                            // a part of the name: only these
double patience = 60;                        // seconds for each of them

// Everything that comes out has to be in order, whatever has gone in.
void inOrder(const SeamOutput& o, const Table& t, uint32_t triangles, const char* when, std::vector<std::string>& wrong) {
    const std::string at = std::string(when) + ": ";
    const size_t points = o.source.size();
    if (o.materials.size() != triangles || o.indices.size() != 3 * (size_t)triangles) wrong.push_back(at + "it says " + std::to_string(triangles) + " triangles and gives " + std::to_string(o.materials.size()));
    if (o.positions.size() != 3 * points || o.normals.size() != 3 * points || o.uvs.size() != 2 * points) wrong.push_back(at + "the tables do not fit each other");
    for (uint32_t i : o.indices) if (i >= points) { wrong.push_back(at + "an index without a point"); break; }
    for (uint32_t i : o.source) if (3 * (size_t)i >= t.positions.size()) { wrong.push_back(at + "a source that is not there"); break; }
    for (const std::vector<float>* v : {&o.positions, &o.normals, &o.uvs})
        for (float x : *v) if (!std::isfinite(x)) { wrong.push_back(at + "a number that is none"); break; }
    const std::set<int32_t> known(t.materials.begin(), t.materials.end());
    for (int32_t m : o.materials) if (!known.count(m)) { wrong.push_back(at + "a material from nowhere"); break; }
}

// Down to a third, a ninth, a 27th and to one triangle, in slices of 20 ms, as the viewer does it. most: so many may be left at the end.
void stranger(const std::string& name, const Table& t, uint32_t most = 0xFFFFFFFFu) {
    if (name.find(only) == std::string::npos) return;
    for (int free = 0; free < 2; ++free) {
        std::vector<std::string> wrong;
        SimplifyParams params;
        params.seamsTogether = true;
        params.seamJunctionsMove = free != 0;
        const Clock::time_point start = Clock::now();
        SeamSimplifier work(t.input(), params);
        const double read = since(start);
        const uint32_t triangles = (uint32_t)t.materials.size();
        double slice = 0, rounding = 0;
        std::string left;
        for (const uint32_t share : {3u, 9u, 27u, triangles}) {
            for (bool more = work.good(); more;) {
                const Clock::time_point s = Clock::now();
                more = work.work(triangles / share, 0, 20);
                slice = std::max(slice, since(s));
                if (since(start) > 1000 * patience) { wrong.push_back("it is not ready after " + text(patience) + " s"); break; }
            }
            left += " " + std::to_string(work.triangles()) + (left.empty() ? " (" + text(since(start) - read) + " ms)" : "");
            if (!wrong.empty()) break;
        }
        const double all = since(start);
        if (work.good()) {
            const std::string books = work.audit();
            if (!books.empty()) wrong.push_back("its books: " + books);
            SeamOutput o = work.result();
            inOrder(o, t, work.triangles(), "as it is", wrong);
            if (wrong.empty()) {
                const Clock::time_point s = Clock::now();
                const Level level = levelOf(o);
                roundLevel(o, 0.01 * halfDiagonal(level), 16);
                rounding = since(s);
                inOrder(o, t, work.triangles(), "rounded", wrong);
            }
            if (free && work.triangles() > most) wrong.push_back(std::to_string(work.triangles()) + " triangles are left, " + std::to_string(most) + " were expected");
        }
        const std::string full = name + (free ? " (free)" : " (strict)");
        std::printf("  %-58s %7u ->%s%s; ms: read %.0f, all %.0f, longest slice %.0f, round %.0f; %.0f MB\n", full.c_str(), triangles, left.c_str(), work.good() ? "" : " refused", read, all, slice,
                    rounding, megabytes());
        std::fflush(stdout);
        report(full, wrong);
    }
}

// k x l squares; of(i, j) says where a point is. All points are used by their number, so nothing is cut.
Table grid(int k, int l, const std::function<Corner(int, int)>& of) {
    Table t;
    for (int j = 0; j <= l; ++j)
        for (int i = 0; i <= k; ++i) {
            const Corner c = of(i, j);
            for (double x : c.at) t.positions.push_back((float)x);
            for (double x : c.normal) t.normals.push_back((float)x);
            for (double x : c.uv) t.uvs.push_back((float)x);
        }
    for (int j = 0; j < l; ++j)
        for (int i = 0; i < k; ++i) {
            const uint32_t a = (uint32_t)(j * (k + 1) + i), b = a + 1, c = b + (uint32_t)k + 1, d = c - 1;
            for (uint32_t x : {a, b, c, a, c, d}) t.indices.push_back(x);
            t.materials.insert(t.materials.end(), 2, 0);
        }
    return t;
}

// n triangles around one point; closed: as many again around a second one below. own: every triangle has points of its own, with a UV of its own.
Table fan(int n, double high, bool closed, bool own) {
    Table t;
    auto point = [&](double x, double y, double z, double u, double v) {
        for (double a : {x, y, z}) t.positions.push_back((float)a);
        for (double a : {0.0, 0.0, 1.0}) t.normals.push_back((float)a);
        t.uvs.push_back((float)u);
        t.uvs.push_back((float)v);
        return (uint32_t)(t.uvs.size() / 2 - 1);
    };
    auto rim = [&](int i) { return P3{std::cos(kTurn * (i % n) / n), std::sin(kTurn * (i % n) / n), 0}; };
    if (!own) {
        point(0, 0, high, 0, 0);
        point(0, 0, -high, 0, 0);
        for (int i = 0; i < n; ++i) { const P3 p = rim(i); point(p[0], p[1], 0, p[0], p[1]); }
    }
    for (int side = 0; side < (closed ? 2 : 1); ++side)
        for (int i = 0; i < n; ++i) {
            uint32_t a = (uint32_t)side, b = (uint32_t)(2 + i), c = (uint32_t)(2 + (i + 1) % n);
            if (own) {
                const P3 p = rim(i), q = rim(i + 1);
                a = point(0, 0, side ? -high : high, (i + 0.5) / n, side);
                b = point(p[0], p[1], 0, (double)i / n, 0.5);
                c = point(q[0], q[1], 0, (i + 1.0) / n, 0.5);
            }
            if (side) std::swap(b, c);
            for (uint32_t x : {a, b, c}) t.indices.push_back(x);
            t.materials.push_back(0);
        }
    return t;
}

Corner onBall(double a, double b, double far = 1) {           // a: once around, b: from pole to pole, both 0 to 1
    const P3 n = {std::sin(b * kTurn / 2) * std::cos(a * kTurn), std::sin(b * kTurn / 2) * std::sin(a * kTurn), -std::cos(b * kTurn / 2)};
    return Corner{{far * n[0], far * n[1], far * n[2]}, n, {a, b}};
}

void hostile() {
    Dice d{4711};
    const auto ball2 = [&](int k, int l, double wild) {
        std::vector<double> r((size_t)(k * (l + 1)));
        for (double& x : r) x = 1 + wild * (d.real() - 0.5);
        return grid(k, l, [&](int i, int j) { return onBall((double)(i % k) / k + (i == k ? 1 : 0), (double)j / l, j == 0 || j == l ? 1 : r[(size_t)(j * k + i % k)]); });
    };
    const Table ball = ball2(80, 40, 0.1);                    // 6,400 triangles
    const auto changed = [&](const std::function<void(Table&)>& how) { Table t = ball; how(t); return t; };

    stranger("a rough ball", ball2(456, 227, 0.002));
    stranger("a flat sheet", grid(320, 320, [](int i, int j) { return Corner{{i / 320.0, j / 320.0, 0}, {0, 0, 1}, {i / 320.0, j / 320.0}}; }), 2);
    stranger("a flat sheet without a texture", grid(320, 320, [](int i, int j) { return Corner{{i / 320.0, j / 320.0, 0}, {0, 0, 1}, {0, 0}}; }), 2);
    stranger("a flat sheet that lies aslant", grid(320, 320, [](int i, int j) {
        const double x = i / 320.0, y = j / 320.0;
        return Corner{{0.36 * x - 0.8 * y + 7, 0.48 * x + 0.6 * y - 3, 0.8 * x + 11}, {-0.48, -0.64, 0.6}, {x, y}};
    }), 2);
    stranger("a flat fan around one point", fan(100000, 0, false, false));
    stranger("a cone around one point", fan(100000, 0.5, false, false));
    stranger("two cones, closed", fan(50000, 0.5, true, false));
    stranger("two cones, a UV for every triangle", fan(50000, 0.5, true, true));
    stranger("everything on one spot", changed([](Table& t) { for (size_t i = 0; i < t.positions.size(); ++i) t.positions[i] = (float)(1 + i % 3); }));
    for (const float far : {1e3f, 1e6f, 1e30f}) stranger("one point far away, " + text(far), changed([&](Table& t) { t.positions[3 * 1000] = far; }));
    for (const float times : {1e30f, 3e38f, 1e-30f, 1e-44f}) stranger("a ball times " + text(times), changed([&](Table& t) { for (float& x : t.positions) x *= 0.9f * times; }));
    stranger("a flat ball", changed([](Table& t) { for (size_t i = 2; i < t.positions.size(); i += 3) t.positions[i] = 0; }));
    for (const float times : {1e-4f, 1e-6f, 1e-8f}) stranger("needles, " + text(times), changed([&](Table& t) { for (size_t i = 0; i < t.positions.size(); ++i) t.positions[i] *= i % 3 == 0 ? 1.0f : times; }));
    stranger("all numbers at random, large and small", changed([&](Table& t) { for (float& x : t.positions) x = (float)((d.one(0.5) ? 1 : -1) * std::pow(10, 76 * d.real() - 38)); }));
    stranger("points at random", changed([&](Table& t) { for (float& x : t.positions) x = (float)d.real(); }));
    for (const float most : {1e30f, 3.4e38f}) stranger("UVs at random up to " + text(most), changed([&](Table& t) { for (float& x : t.uvs) x = (float)((2 * d.real() - 1) * most); }));
    stranger("all UVs the same", changed([](Table& t) { for (float& x : t.uvs) x = 0.25f; }));
    for (const float length : {0.0f, 1e10f, 3e38f, 1e-40f}) stranger("normals of length " + text(length), changed([&](Table& t) { for (float& x : t.normals) x *= length; }));
    stranger("normals at random", changed([&](Table& t) { for (float& x : t.normals) x = (float)(2 * d.real() - 1); }));
    stranger("triangles turned over at random", changed([&](Table& t) { for (size_t i = 0; i < t.indices.size(); i += 3) if (d.one(0.5)) std::swap(t.indices[i], t.indices[i + 1]); }));
    stranger("a material for every triangle", changed([](Table& t) { for (size_t i = 0; i < t.materials.size(); ++i) t.materials[i] = (int32_t)(i * 2654435761u); }));
    stranger("every triangle twice", changed([](Table& t) {
        const std::vector<uint32_t> once = t.indices;
        t.indices.insert(t.indices.end(), once.begin(), once.end());
        t.materials.insert(t.materials.end(), t.materials.size(), 0);
    }), 40);
    stranger("every triangle twice, in two materials", changed([](Table& t) {
        const std::vector<uint32_t> once = t.indices;
        t.indices.insert(t.indices.end(), once.begin(), once.end());
        t.materials.insert(t.materials.end(), t.materials.size(), 1);
    }), 40);
    {
        Table t = fan(3, 1, false, false), u;
        t.indices.resize(3);
        for (int i = 0; i < 100000; ++i) {
            u.indices.insert(u.indices.end(), t.indices.begin(), t.indices.end());
            u.materials.push_back(0);
        }
        u.positions = t.positions;
        u.normals = t.normals;
        u.uvs = t.uvs;
        stranger("the same triangle a hundred thousand times", u, 1);
        for (int i = 0; i < 3 * 100000; ++i) u.materials[(size_t)i / 3] = i / 3;
        stranger("the same triangle in a hundred thousand materials", u);
    }
    for (const int pages : {3, 4, 63, 64, 65, 2000}) {      // a book: squares that share one edge
        Table t;
        for (int p = 0; p < pages; ++p) {
            const double a = kTurn * p / pages;
            const Table one = grid(4, 4, [&](int i, int j) { return Corner{{i / 4.0 * std::cos(a), i / 4.0 * std::sin(a), j / 4.0}, {-std::sin(a), std::cos(a), 0}, {i / 4.0, j / 4.0}}; });
            const uint32_t before = (uint32_t)(t.positions.size() / 3);
            t.positions.insert(t.positions.end(), one.positions.begin(), one.positions.end());
            t.normals.insert(t.normals.end(), one.normals.begin(), one.normals.end());
            t.uvs.insert(t.uvs.end(), one.uvs.begin(), one.uvs.end());
            for (uint32_t i : one.indices) t.indices.push_back(before + i);
            t.materials.insert(t.materials.end(), one.materials.begin(), one.materials.end());
        }
        stranger("a book with " + std::to_string(pages) + " pages", t);
    }
    {
        Table t = grid(60, 6, [](int i, int j) {               // a band with half a turn in it: it has one side only
            const double a = kTurn * i / 60, w = (j - 3) / 10.0, b = a / 2;
            return Corner{{(1 + w * std::cos(b)) * std::cos(a), (1 + w * std::cos(b)) * std::sin(a), w * std::sin(b)}, {0, 0, 1}, {i / 60.0, j / 6.0}};
        });
        stranger("a band with one side", t, 40);
    }
    {
        Table t;                                               // 100,000 triangles between 300 points: about seven at every edge
        for (int i = 0; i < 300; ++i) {
            for (int k = 0; k < 3; ++k) t.positions.push_back((float)d.real());
            for (int k = 0; k < 3; ++k) t.normals.push_back(k == 2 ? 1.0f : 0.0f);
            for (int k = 0; k < 2; ++k) t.uvs.push_back((float)d.real());
        }
        for (int i = 0; i < 100000; ++i) {
            for (int k = 0; k < 3; ++k) t.indices.push_back((uint32_t)d.from(0, 299));
            t.materials.push_back(d.from(0, 3));
        }
        stranger("a hundred thousand triangles between 300 points", t);
    }
    {
        Table t;                                               // 25,000 shells of four triangles: there is nothing that could go
        for (int s = 0; s < 25000; ++s) {
            const P3 at = {10 * d.real(), 10 * d.real(), 10 * d.real()};
            const uint32_t before = (uint32_t)(t.positions.size() / 3);
            for (int i = 0; i < 4; ++i)
                for (int k = 0; k < 3; ++k) {
                    t.positions.push_back((float)(at[(size_t)k] + (i == k ? 0.01 : 0)));
                    t.normals.push_back(k == 2 ? 1.0f : 0.0f);
                    if (k < 2) t.uvs.push_back((float)(i == k));
                }
            for (uint32_t i : {0u, 2u, 1u, 0u, 1u, 3u, 0u, 3u, 2u, 1u, 2u, 3u}) t.indices.push_back(before + i);
            t.materials.insert(t.materials.end(), 4, 0);
        }
        stranger("25,000 loose tetrahedra", t);
    }
    for (int count = 1; count <= 2; ++count) {
        Table t = grid(1, 1, [](int i, int j) { return Corner{{(double)i, (double)j, 0}, {0, 0, 1}, {(double)i, (double)j}}; });
        t.indices.resize(3 * (size_t)count);
        t.materials.resize((size_t)count);
        stranger(std::to_string(count) + " triangles", t, (uint32_t)count);
    }

    // What it must not take, and must not fall over.
    std::vector<std::string> wrong;
    const auto refused = [&](const std::string& what, const SeamInput& in) {
        SeamSimplifier work(in, SimplifyParams());
        if (work.good()) wrong.push_back("it takes " + what);
        if (work.work(1, 0, 5) || work.run(1) != 0 || !work.audit().empty() || !work.result().indices.empty()) wrong.push_back("it does something with " + what);
    };
    SeamInput in = ball.input();
    refused("nothing", SeamInput());
    in.positions = nullptr;
    refused("a mesh without points", in);
    in = ball.input();
    in.normals = nullptr;
    refused("a mesh without normals", in);
    in = ball.input();
    in.triangleCount = 0;
    refused("a mesh without triangles", in);
    in = ball.input();
    in.pointCount = 100;
    refused("an index without a point", in);
    for (int table = 0; table < 3; ++table) {
        const Table t = changed([&](Table& x) { (table == 0 ? x.positions : table == 1 ? x.normals : x.uvs)[500] = table == 1 ? std::numeric_limits<float>::infinity() : std::numeric_limits<float>::quiet_NaN(); });
        refused("a number that is none", t.input());
    }
    in = ball.input();
    in.uvs = nullptr;
    in.materials = nullptr;
    SeamSimplifier bare(in, SimplifyParams());
    if (!bare.good() || bare.run(100) != 100) wrong.push_back("it does not take a mesh without UVs and materials");
    SeamOutput none;
    roundLevel(none, 1, 16);
    report("what it must not take", wrong);
}

struct Picked { std::string name; Level level; uint32_t target; bool free, touching, soup; };

Picked randomMesh(uint64_t seed) {
    Dice d{seed * 7919 + 17};
    Picked out{"", {}, 1, false, false, false};
    const int k = d.from(0, 8);
    Maker m;
    if (k == 0) { out.name = "box"; box(m, d.from(1, 5), {0.1 + 2 * d.real(), 0.1 + 2 * d.real(), 0.1 + 2 * d.real()}, {0, 0, 0}, d.one(0.5)); }
    if (k == 1) { out.name = "tube"; tube(m, d.from(3, 14), d.from(1, 7), d.one(0.7), d.one(0.7)); }
    if (k == 2) { out.name = "two materials"; tube(m, d.from(3, 12), 2 * d.from(1, 4), d.one(0.5), true, true); }
    if (k == 3) { out.name = "sheet"; sheet(m, d.from(1, 8), d.from(1, 8), d.one(0.5) ? 0.2 : 0, d.one(0.5)); }
    if (k == 4) { out.name = "ball"; ball(m, d.from(3, 12), d.from(2, 8), false, d.one(0.3), d.one(0.5) ? 0.4 : 0, &d); }
    if (k == 5) { out.name = "ring"; ball(m, d.from(4, 12), d.from(3, 8), true, false, d.one(0.5) ? 0.2 : 0, &d); }
    if (k == 6) {
        out.name = "boxes";
        out.touching = true;
        const P3 at[4] = {{1, 1, 1}, {1, 1, 0}, {1, 0, 0}, {0.5, 0.5, 0.5}};
        box(m, d.one(0.5) ? 2 : 4);
        box(m, 2, {1, 1, 1}, at[d.from(0, 3)]);
    }
    if (k == 7) {
        out.name = "soup";
        out.soup = true;
        std::vector<P3> p((size_t)d.from(4, 9));
        for (P3& x : p) x = {2 * d.real() - 1, 2 * d.real() - 1, 2 * d.real() - 1};
        for (int i = d.from(4, 30); i > 0; --i) {
            const size_t a = (size_t)d.from(0, (int)p.size() - 1), b = (size_t)d.from(0, (int)p.size() - 1), c = (size_t)d.from(0, (int)p.size() - 1);
            if (a == b || b == c || a == c) continue;
            auto corner = [&](size_t x) { return Corner{p[x], {0, 0, 1}, {p[x][0], p[x][1]}}; };
            m.triangle(d.from(0, 1), corner(a), corner(b), corner(c));
        }
        if (m.done().empty()) sheet(m, 2, 2);
    }
    if (k == 8) { out.name = "rough ball"; ball(m, d.from(4, 30), d.from(3, 20), false, false, 0.3, &d); }
    out.level = m.done();
    if (d.one(0.6) && !out.soup) {
        out.level = patchy(out.level, d, d.from(1, 6), d.from(1, 3));
        out.name += ", cut into patches";
    }
    const double shares[4] = {0.7, 0.33, 0.1, 0};
    out.target = std::max(1u, (uint32_t)(shares[d.from(0, 3)] * trianglesOf(out.level)));
    out.free = d.one(0.5);
    out.name = "mesh " + std::to_string(seed) + ", a " + out.name + ", " + std::to_string(trianglesOf(out.level)) + " to " + std::to_string(out.target) + (out.free ? " (free)" : " (strict)");
    return out;
}

} // namespace

int main(int argc, char** argv) {
#ifdef _WIN32
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);          // no window that waits for somebody
#endif
    std::signal(SIGABRT, [](int) { std::_Exit(3); });                      // so end the checks of the library
    if (argc > 1 && std::string(argv[1]) == "hostile") {
        only = argc > 2 && std::string(argv[2]) != "all" ? argv[2] : "";
        if (argc > 3) patience = std::atof(argv[3]);
        hostile();
        std::printf("SEAM_TEST %s hostile wrong=%d\n", failures ? "FAIL" : "PASS", failures);
        return failures ? 1 : 0;
    }
    const int count = argc > 1 ? std::atoi(argv[1]) : 1000;
    const uint64_t seed = argc > 2 ? (uint64_t)std::atoll(argv[2]) : 1;
    cases();
    const int inCases = failures;
    wayIn();
    const int inWay = failures - inCases;
    uint64_t before = 0, after = 0;
    for (int k = 0; k < count; ++k) {
        const Picked p = randomMesh(seed + (uint64_t)k);
        const Result r = run(p.level, p.target, p.free, 0, p.touching, p.soup);
        before += trianglesOf(p.level);
        after += trianglesOf(r.level);
        report(p.name, r.wrong);
        const double size = 2 * halfDiagonal(r.level);
        for (double step : {1e-4, 3e-3, 0.05}) report("rounding, " + p.name, rounding(r.level, step * size, step < 0.01 ? 16 : 8));
    }
    std::printf("SEAM_TEST %s cases wrong=%d way in wrong=%d random=%d wrong=%d triangles %llu -> %llu\n", failures ? "FAIL" : "PASS", inCases, inWay, count,
                failures - inCases - inWay, (unsigned long long)before, (unsigned long long)after);
    return failures ? 1 : 0;
}
