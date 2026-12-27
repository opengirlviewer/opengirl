// See judge.h. Written for this comparison; it shares no code with the two methods it judges.
#include "judge.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <limits>

namespace {

struct V3 { double x = 0, y = 0, z = 0; };
inline V3 operator+(V3 a, V3 b) { return {a.x + b.x, a.y + b.y, a.z + b.z}; }
inline V3 operator-(V3 a, V3 b) { return {a.x - b.x, a.y - b.y, a.z - b.z}; }
inline V3 operator*(V3 a, double s) { return {a.x * s, a.y * s, a.z * s}; }
inline double dot(V3 a, V3 b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
inline V3 cross(V3 a, V3 b) { return {a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x}; }
inline double length(V3 a) { return std::sqrt(dot(a, a)); }
inline double axis(const V3& a, int k) { return k == 0 ? a.x : k == 1 ? a.y : a.z; }

constexpr double kFar = std::numeric_limits<double>::infinity();

struct Triangle {
    V3 p[3], n[3];
    double t[3][2];
    int32_t material;
    double area;
    V3 out;               // its own normal
    bool mapped;          // its corners have three UVs that are not in one line
    V3 perU, perV;        // how far one step in U and one in V go on it
};

std::vector<Triangle> soup(const Level& level) {
    std::vector<Triangle> out;
    for (const LevelPart& part : level) {
        for (size_t i = 0; i + 2 < part.indices.size(); i += 3) {
            Triangle t;
            for (size_t k = 0; k < 3; ++k) {
                const size_t j = part.indices[i + k];
                t.p[k] = {part.positions[3 * j], part.positions[3 * j + 1], part.positions[3 * j + 2]};
                t.n[k] = part.normals.empty() ? V3{} : V3{part.normals[3 * j], part.normals[3 * j + 1], part.normals[3 * j + 2]};
                t.t[k][0] = part.uvs.empty() ? 0 : part.uvs[2 * j];
                t.t[k][1] = part.uvs.empty() ? 0 : part.uvs[2 * j + 1];
            }
            t.material = part.material;
            const V3 e1 = t.p[1] - t.p[0], e2 = t.p[2] - t.p[0], c = cross(e1, e2);
            const double l = length(c);
            t.area = l / 2;
            t.out = l > 0 ? c * (1 / l) : V3{};
            const double u1 = t.t[1][0] - t.t[0][0], v1 = t.t[1][1] - t.t[0][1], u2 = t.t[2][0] - t.t[0][0], v2 = t.t[2][1] - t.t[0][1], det = u1 * v2 - v1 * u2;
            t.mapped = std::fabs(det) > 1e-14;
            const double k = t.mapped ? 1 / det : 0;
            t.perU = (e1 * v2 - e2 * v1) * k;
            t.perV = (e2 * u1 - e1 * u2) * k;
            out.push_back(t);
        }
    }
    return out;
}

struct Weights { double a, b, c; };
inline V3 mix(const V3* v, const Weights& w) { return v[0] * w.a + v[1] * w.b + v[2] * w.c; }

// The point of a triangle that is nearest to p: first the inside, then the three sides. Returns the square of the distance.
double closest(V3 p, const Triangle& t, Weights& w) {
    const V3 ab = t.p[1] - t.p[0], ac = t.p[2] - t.p[0], ap = p - t.p[0], n = cross(ab, ac);
    const double nn = dot(n, n);
    if (nn > 0) {
        const double c = dot(cross(ab, ap), n) / nn, b = dot(cross(ap, ac), n) / nn, a = 1 - b - c;
        if (a >= 0 && b >= 0 && c >= 0) {
            w = {a, b, c};
            const double d = dot(ap, n);
            return d * d / nn;
        }
    }
    double best = kFar;
    for (int k = 0; k < 3; ++k) {
        const V3 from = t.p[k], e = t.p[(k + 1) % 3] - from;
        const double l = dot(e, e), s = l > 0 ? std::min(1.0, std::max(0.0, dot(p - from, e) / l)) : 0;
        const V3 d = p - (from + e * s);
        const double q = dot(d, d);
        if (q < best) {
            best = q;
            double v[3] = {0, 0, 0};
            v[k] = 1 - s;
            v[(k + 1) % 3] = s;
            w = {v[0], v[1], v[2]};
        }
    }
    return best;
}

// Finds triangles near a point: boxes in boxes.
class Tree {
public:
    Tree(const std::vector<Triangle>& all, int32_t material, bool everyMaterial) : triangles(all) {
        for (size_t i = 0; i < all.size(); ++i)
            if (everyMaterial || all[i].material == material) order.push_back((uint32_t)i);
        if (!order.empty()) build(0, (uint32_t)order.size());
    }
    bool empty() const { return order.empty(); }

    double nearest(V3 p) const {
        double best = kFar;
        if (!nodes.empty()) nearest(0, p, best);
        return std::sqrt(best);
    }

    // f(triangle, distance, weights) for every triangle within reach.
    template <class F> void within(V3 p, double reach, F f) const {
        if (!nodes.empty()) within(0, p, reach * reach, f);
    }

private:
    struct Node { V3 low, high; uint32_t from, to, left, right; };      // left 0 = a leaf
    const std::vector<Triangle>& triangles;
    std::vector<uint32_t> order;
    std::vector<Node> nodes;

    uint32_t build(uint32_t from, uint32_t to) {
        const uint32_t me = (uint32_t)nodes.size();
        nodes.push_back({{kFar, kFar, kFar}, {-kFar, -kFar, -kFar}, from, to, 0, 0});
        V3 lowMiddle{kFar, kFar, kFar}, highMiddle{-kFar, -kFar, -kFar};
        auto grow = [](V3& low, V3& high, V3 q) {
            low = {std::min(low.x, q.x), std::min(low.y, q.y), std::min(low.z, q.z)};
            high = {std::max(high.x, q.x), std::max(high.y, q.y), std::max(high.z, q.z)};
        };
        for (uint32_t i = from; i < to; ++i) {
            const Triangle& t = triangles[order[i]];
            for (const V3& q : t.p) grow(nodes[me].low, nodes[me].high, q);
            grow(lowMiddle, highMiddle, middle(t));
        }
        if (to - from <= 4) return me;
        const V3 size = highMiddle - lowMiddle;
        const int k = size.x >= size.y && size.x >= size.z ? 0 : size.y >= size.z ? 1 : 2;
        const uint32_t half = from + (to - from) / 2;
        std::nth_element(order.begin() + from, order.begin() + half, order.begin() + to, [&](uint32_t a, uint32_t b) {
            const double x = axis(middle(triangles[a]), k), y = axis(middle(triangles[b]), k);
            return x != y ? x < y : a < b;
        });
        const uint32_t left = build(from, half), right = build(half, to);
        nodes[me].left = left;
        nodes[me].right = right;
        return me;
    }

    static V3 middle(const Triangle& t) { return (t.p[0] + t.p[1] + t.p[2]) * (1.0 / 3); }

    static double toBox(const Node& n, V3 p) {
        const double x = std::max(0.0, std::max(n.low.x - p.x, p.x - n.high.x)), y = std::max(0.0, std::max(n.low.y - p.y, p.y - n.high.y)),
                     z = std::max(0.0, std::max(n.low.z - p.z, p.z - n.high.z));
        return x * x + y * y + z * z;
    }

    void nearest(uint32_t k, V3 p, double& best) const {
        const Node& n = nodes[k];
        if (!n.left) {
            Weights w;
            for (uint32_t i = n.from; i < n.to; ++i) best = std::min(best, closest(p, triangles[order[i]], w));
            return;
        }
        double a = toBox(nodes[n.left], p), b = toBox(nodes[n.right], p);
        uint32_t first = n.left, second = n.right;
        if (b < a) { std::swap(a, b); std::swap(first, second); }
        if (a < best) nearest(first, p, best);
        if (b < best) nearest(second, p, best);
    }

    template <class F> void within(uint32_t k, V3 p, double reach2, F& f) const {
        const Node& n = nodes[k];
        if (toBox(n, p) > reach2) return;
        if (n.left) {
            within(n.left, p, reach2, f);
            within(n.right, p, reach2, f);
            return;
        }
        for (uint32_t i = n.from; i < n.to; ++i) {
            Weights w;
            const double d2 = closest(p, triangles[order[i]], w);
            if (d2 <= reach2) f(triangles[order[i]], std::sqrt(d2), w);
        }
    }
};

struct Dice {
    uint64_t state;
    double next() {                                    // 0 <= x < 1
        uint64_t z = (state += 0x9E3779B97F4A7C15ull);
        z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ull;
        z = (z ^ (z >> 27)) * 0x94D049BB133111EBull;
        return (double)((z ^ (z >> 31)) >> 11) * (1.0 / 9007199254740992.0);
    }
};

struct Spot { const Triangle* t; Weights w; V3 p; };

// Random points, spread by area: the area is cut into as many equal pieces as there are points, and one point lies in each.
std::vector<Spot> spread(const std::vector<Triangle>& s, int64_t count, Dice& dice) {
    std::vector<Spot> out;
    double total = 0;
    for (const Triangle& t : s) total += t.area;
    if (!(total > 0)) return out;
    out.reserve((size_t)count);
    size_t k = 0;
    double behind = 0;
    for (int64_t i = 0; i < count; ++i) {
        const double x = ((double)i + dice.next()) / (double)count * total;
        while (k + 1 < s.size() && x >= behind + s[k].area) behind += s[k++].area;
        const double a = std::sqrt(dice.next()), b = dice.next();
        const Weights w{1 - a, a * (1 - b), a * b};
        out.push_back({&s[k], w, mix(s[k].p, w)});
    }
    return out;
}

double quantile(std::vector<double>& x, double q) {
    if (x.empty()) return 0;
    const size_t k = std::min(x.size() - 1, (size_t)(q * (double)x.size()));
    std::nth_element(x.begin(), x.begin() + (std::ptrdiff_t)k, x.end());
    return x[k];
}

struct Edge { V3 a, b; };

// Edges that only one triangle has. Points within a millionth of the original's size are one place.
std::vector<Edge> openEdges(const std::vector<Triangle>& s, double same, int64_t& many) {
    const size_t n = 3 * s.size();
    auto at = [&](size_t i) { return s[i / 3].p[i % 3]; };
    std::vector<uint32_t> order(n), place(n);
    for (size_t i = 0; i < n; ++i) order[i] = place[i] = (uint32_t)i;
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) { const double x = at(a).x, y = at(b).x; return x != y ? x < y : a < b; });
    auto root = [&](uint32_t i) {
        while (place[i] != i) i = place[i] = place[place[i]];
        return i;
    };
    for (size_t i = 0; i < n; ++i) {
        const V3 p = at(order[i]);
        for (size_t j = i; j-- > 0 && p.x - at(order[j]).x <= same;) {
            if (length(at(order[j]) - p) > same) continue;
            const uint32_t a = root(order[i]), b = root(order[j]);
            if (a != b) place[std::max(a, b)] = std::min(a, b);
            if (at(order[j]).x == p.x && at(order[j]).y == p.y && at(order[j]).z == p.z) break;      // everything before it is with that one already
        }
    }
    struct Side { uint32_t a, b; Edge e; };
    std::vector<Side> sides;
    for (size_t f = 0; f < s.size(); ++f) {
        const uint32_t w[3] = {root((uint32_t)(3 * f)), root((uint32_t)(3 * f + 1)), root((uint32_t)(3 * f + 2))};
        if (w[0] == w[1] || w[1] == w[2] || w[0] == w[2]) continue;
        for (size_t k = 0; k < 3; ++k) {
            const uint32_t a = w[k], b = w[(k + 1) % 3];
            sides.push_back({std::min(a, b), std::max(a, b), {s[f].p[k], s[f].p[(k + 1) % 3]}});
        }
    }
    std::sort(sides.begin(), sides.end(), [](const Side& x, const Side& y) { return x.a != y.a ? x.a < y.a : x.b < y.b; });
    std::vector<Edge> out;
    many = 0;
    for (size_t i = 0; i < sides.size();) {
        size_t j = i + 1;
        while (j < sides.size() && sides[j].a == sides[i].a && sides[j].b == sides[i].b) ++j;
        if (j - i == 1) out.push_back(sides[i].e);
        if (j - i > 2) ++many;
        i = j;
    }
    return out;
}

double toEdge(V3 p, const Edge& e) {
    const V3 d = e.b - e.a;
    const double l = dot(d, d), s = l > 0 ? std::min(1.0, std::max(0.0, dot(p - e.a, d) / l)) : 0;
    return length(p - (e.a + d * s));
}

} // namespace

double pixelAt(double half, double times) { return times * half * std::tan(3.14159265358979323846 / 6) / 540; }

double halfDiagonal(const Level& level) {
    double low[3] = {kFar, kFar, kFar}, high[3] = {-kFar, -kFar, -kFar};
    for (const LevelPart& p : level)
        for (size_t i = 0; i < p.positions.size(); ++i) {
            low[i % 3] = std::min(low[i % 3], (double)p.positions[i]);
            high[i % 3] = std::max(high[i % 3], (double)p.positions[i]);
        }
    return low[0] > high[0] ? 0 : length(V3{high[0] - low[0], high[1] - low[1], high[2] - low[2]}) / 2;
}

double cornersApart(const Level& first, const Level& second) {
    const std::vector<Triangle> a = soup(first), b = soup(second);
    if (a.empty() || b.empty()) return a.empty() && b.empty() ? 0 : kFar;
    const Tree treeA(a, 0, true), treeB(b, 0, true);
    double out = 0;
    for (const Triangle& t : a) for (const V3& p : t.p) out = std::max(out, treeB.nearest(p));
    for (const Triangle& t : b) for (const V3& p : t.p) out = std::max(out, treeA.nearest(p));
    return out;
}

Verdict judge(const Level& original, const Level& level, double pixel, int64_t points, uint64_t seed) {
    Verdict out;
    const std::vector<Triangle> a = soup(original), b = soup(level);
    out.triangles = (int64_t)b.size();
    out.points = pointsOf(level);
    if (a.empty() || b.empty()) return out;
    const Tree treeA(a, 0, true), treeB(b, 0, true);
    double areaA = 0, areaB = 0;
    for (const Triangle& t : a) areaA += t.area;
    for (const Triangle& t : b) areaB += t.area;
    out.area = areaB / areaA;
    Dice dice{seed};
    const std::vector<Spot> onA = spread(a, points, dice), onB = spread(b, points, dice);

    // Distances, from the points and from all corners.
    double sumA = 0, sumB = 0;
    std::vector<double> toA(onB.size());
    for (const Spot& s : onA) {
        const double d = treeB.nearest(s.p);
        sumA += d;
        out.lost = std::max(out.lost, d);
    }
    for (size_t i = 0; i < onB.size(); ++i) {
        toA[i] = treeA.nearest(onB[i].p);
        sumB += toA[i];
        out.added = std::max(out.added, toA[i]);
    }
    for (const Triangle& t : a) for (const V3& p : t.p) out.lost = std::max(out.lost, treeB.nearest(p));
    for (const Triangle& t : b) for (const V3& p : t.p) out.added = std::max(out.added, treeA.nearest(p));
    out.largest = std::max(out.lost, out.added);
    out.mean = (sumA / (double)std::max<size_t>(1, onA.size()) + sumB / (double)std::max<size_t>(1, onB.size())) / 2;

    // Texture and material. A tree for each material of the level.
    std::vector<int32_t> kinds;
    for (const Triangle& t : b) if (std::find(kinds.begin(), kinds.end(), t.material) == kinds.end()) kinds.push_back(t.material);
    std::vector<double> slides, turns;
    double slideSum = 0, turnSum = 0;
    int64_t wrong = 0;
    for (int32_t m : kinds) {
        const Tree own(a, m, false);
        for (size_t i = 0; i < onB.size(); ++i) {
            const Spot& s = onB[i];
            if (s.t->material != m) continue;
            const double d = own.empty() ? kFar : own.nearest(s.p);
            if (d > toA[i] + pixel) {
                ++wrong;
                continue;
            }
            const double u = s.t->t[0][0] * s.w.a + s.t->t[1][0] * s.w.b + s.t->t[2][0] * s.w.c;
            const double v = s.t->t[0][1] * s.w.a + s.t->t[1][1] * s.w.b + s.t->t[2][1] * s.w.c;
            double best = kFar;
            own.within(s.p, d + pixel, [&](const Triangle& t, double, const Weights& w) {
                if (!t.mapped) return;
                const double du = u - (t.t[0][0] * w.a + t.t[1][0] * w.b + t.t[2][0] * w.c), dv = v - (t.t[0][1] * w.a + t.t[1][1] * w.b + t.t[2][1] * w.c);
                best = std::min(best, length(t.perU * du + t.perV * dv));
            });
            if (!(best < kFar)) continue;              // the original shows no texture there
            slides.push_back(best);
            slideSum += best;
            out.slide = std::max(out.slide, best);
        }
    }
    out.wrong = onB.empty() ? 0 : (double)wrong / (double)onB.size();
    out.slideMean = slides.empty() ? 0 : slideSum / (double)slides.size();
    out.slide99 = quantile(slides, 0.99);

    // Normals.
    for (size_t i = 0; i < onB.size(); ++i) {
        const Spot& s = onB[i];
        const V3 n = mix(s.t->n, s.w);
        const double l = length(n);
        double best = -1;
        treeA.within(s.p, toA[i] + pixel, [&](const Triangle& t, double, const Weights& w) {
            const V3 q = mix(t.n, w);
            const double k = l * length(q);
            if (k > 0) best = std::max(best, dot(n, q) / k);
        });
        const double angle = std::acos(std::min(1.0, std::max(-1.0, best))) * (180 / 3.14159265358979323846);
        turns.push_back(angle);
        turnSum += angle;
        out.turn = std::max(out.turn, angle);
    }
    out.turnMean = turns.empty() ? 0 : turnSum / (double)turns.size();
    out.turn99 = quantile(turns, 0.99);

    // Triangles that look the wrong way: four points on each are asked, three have to agree.
    double overArea = 0;
    for (const Triangle& t : b) {
        if (!(t.area > 0)) continue;
        const Weights four[4] = {{1.0 / 3, 1.0 / 3, 1.0 / 3}, {4.0 / 6, 1.0 / 6, 1.0 / 6}, {1.0 / 6, 4.0 / 6, 1.0 / 6}, {1.0 / 6, 1.0 / 6, 4.0 / 6}};
        int against = 0;
        for (const Weights& w : four) {
            const V3 p = mix(t.p, w);
            double best = -1;
            treeA.within(p, treeA.nearest(p) + pixel, [&](const Triangle& q, double, const Weights&) { best = std::max(best, dot(t.out, q.out)); });
            if (best < 0) ++against;
        }
        if (against < 3) continue;
        ++out.over;
        overArea += t.area;
    }
    out.overArea = areaB > 0 ? overArea / areaB : 0;

    // Holes.
    const double same = 2e-6 * halfDiagonal(original);
    int64_t before = 0;
    const std::vector<Edge> rim = openEdges(a, same, before), open = openEdges(b, same, out.many);
    out.open = (int64_t)open.size();
    for (const Edge& e : open) {
        bool onRim = !rim.empty();
        for (const V3& p : {e.a, (e.a + e.b) * 0.5, e.b}) {
            double best = kFar;
            for (const Edge& r : rim) best = std::min(best, toEdge(p, r));
            onRim = onRim && best <= pixel;
        }
        if (onRim) continue;
        ++out.holes;
        out.holeLength += length(e.b - e.a);
    }
    return out;
}

// ---------------------------------------------------------------------------------------------- meshes with a known answer

namespace {

// A plate of 1 m, 10 x 10 squares, in the plane z = 0; one step in UV is one metre.
Level plate(double lift, double shiftU, double tiltDegrees) {
    LevelPart p;
    p.material = 3;
    const double c = std::cos(tiltDegrees * 3.14159265358979323846 / 180), s = std::sin(tiltDegrees * 3.14159265358979323846 / 180);
    for (int j = 0; j <= 10; ++j)
        for (int i = 0; i <= 10; ++i) {
            for (double x : {i / 10.0, j / 10.0, lift}) p.positions.push_back((float)x);
            for (double x : {s, 0.0, c}) p.normals.push_back((float)x);
            p.uvs.push_back((float)(i / 10.0 + shiftU));
            p.uvs.push_back((float)(j / 10.0));
        }
    for (uint32_t j = 0; j < 10; ++j)
        for (uint32_t i = 0; i < 10; ++i) {
            const uint32_t a = 11 * j + i;
            for (uint32_t x : {a, a + 1, a + 12, a, a + 12, a + 11}) p.indices.push_back(x);
        }
    return {p};
}

} // namespace

std::string checkJudge(const Level& chair) {
    std::string bad;
    auto want = [&](const char* what, double got, double right, double off) {
        if (std::fabs(got - right) <= off) return;
        char line[160];
        std::snprintf(line, sizeof line, "%s: %.6g instead of %.6g\n", what, got, right);
        bad += line;
    };
    const double pixel = pixelAt(halfDiagonal(chair), 4.3);
    Verdict v = judge(chair, chair, pixel, 200000, 1);
    want("the model against itself, largest distance", v.largest, 0, 1e-7);
    want("the model against itself, mean distance", v.mean, 0, 1e-9);
    want("the model against itself, largest slide", v.slide, 0, 1e-6);
    want("the model against itself, largest turn of a normal", v.turn, 0, 0.1);
    want("the model against itself, wrong material", v.wrong, 0, 0);
    want("the model against itself, holes", (double)v.holes, 0, 0);
    want("the model against itself, triangles turned over", (double)v.over, 0, 0);
    want("the model against itself, area", v.area, 1, 1e-9);
    Level moved = chair;
    for (LevelPart& p : moved) for (size_t i = 0; i < p.positions.size(); i += 3) p.positions[i] += 0.003f;
    v = judge(chair, moved, pixel, 200000, 2);
    want("the model moved by 3 mm, largest distance", 1000 * v.largest, 3, 0.002);
    if (!(v.mean > 0 && v.mean < 0.003)) bad += "the model moved by 3 mm: the mean distance is not between 0 and 3 mm\n";
    if (!(v.slide > 0 && v.slide99 <= 0.0032)) bad += "the model moved by 3 mm: the texture slides more than 3 mm\n";
    v = judge(plate(0, 0, 0), plate(0.003, 0, 0), 0.001, 50000, 3);
    want("a plate lifted by 3 mm, largest distance", 1000 * v.largest, 3, 1e-4);
    want("a plate lifted by 3 mm, mean distance", 1000 * v.mean, 3, 1e-4);
    want("a plate lifted by 3 mm, slide", v.slide, 0, 1e-6);
    want("a plate lifted by 3 mm, open edges on the rim are no holes", (double)judge(plate(0, 0, 0), plate(0.003, 0, 0), 0.004, 100, 3).holes, 0, 0);
    want("a plate lifted by 3 mm, open edges far from the rim are holes", (double)v.holes, 40, 0);
    v = judge(plate(0, 0, 0), plate(0, 0.01, 0), 0.001, 50000, 4);
    want("a texture moved by 10 mm, largest", 1000 * v.slide, 10, 0.01);
    want("a texture moved by 10 mm, mean (what lies within a pixel may be nearer)", 1000 * v.slideMean, 10, 0.05);
    want("a texture moved by 10 mm, distance", v.largest, 0, 1e-9);
    v = judge(plate(0, 0, 0), plate(0, 0, 10), 0.001, 50000, 5);
    want("normals turned by 10 degrees", v.turnMean, 10, 0.01);
    Level hole = plate(0, 0, 0), other = plate(0, 0, 0), turned = plate(0, 0, 0);
    hole[0].indices.erase(hole[0].indices.begin() + 3 * 90, hole[0].indices.begin() + 3 * 91);
    v = judge(plate(0, 0, 0), hole, 0.001, 50000, 6);
    want("one triangle missing, holes", (double)v.holes, 3, 0);
    if (!(v.lost > 0.02 && v.added < 1e-9)) bad += "one triangle missing: nothing is lost, or something is added\n";
    other[0].material = 4;
    want("another material", judge(plate(0, 0, 0), other, 0.001, 1000, 7).wrong, 1, 0);
    std::swap(turned[0].indices[3 * 77], turned[0].indices[3 * 77 + 1]);
    v = judge(plate(0, 0, 0), turned, 0.001, 1000, 8);
    want("one triangle turned over", (double)v.over, 1, 0);
    want("one triangle turned over, its area", v.overArea, 0.005, 1e-7);
    return bad;
}
