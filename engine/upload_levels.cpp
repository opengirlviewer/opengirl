/* upload_levels.cpp: see upload_levels.h (lane-UPLOAD, 2026-12-22). */
#include "upload_levels.h"

#include "mesh_simplify_seams.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <memory>
#include <numeric>
#include <utility>
#include <vector>

namespace {

struct Handle {
    std::unique_ptr<SeamSimplifier> work;
    SeamOutput level;   /* what upload_levels_take has made */
    double spent = 0;   /* how wrong the model was already when upload_levels_drop began anew */
};

/* Which points belong together: a tree for each group, and every tree has one top. */
struct Groups {
    std::vector<uint32_t> up;
    explicit Groups(size_t n) : up(n) { std::iota(up.begin(), up.end(), 0u); }
    uint32_t top(uint32_t i) {
        while (up[i] != i) {
            up[i] = up[up[i]];
            i = up[i];
        }
        return i;
    }
    void join(uint32_t a, uint32_t b) {
        a = top(a);
        b = top(b);
        if (a != b) up[std::max(a, b)] = std::min(a, b);
    }
};

SimplifyParams usualParams() {
    SimplifyParams params;
    params.seamsTogether = true;
    params.seamJunctionsMove = true;
    return params;
}

double sizeOf(const double low[3], const double high[3]) {
    double sum = 0;
    for (int k = 0; k < 3; ++k) sum += (high[k] - low[k]) * (high[k] - low[k]);
    return std::sqrt(sum);
}

/* Without the points that no triangle uses. The others keep their order. */
void withoutLoosePoints(SeamOutput& level) {
    const size_t points = level.source.size();
    std::vector<uint32_t> number(points, 0);
    for (uint32_t i : level.indices) number[i] = 1;
    uint32_t next = 0;
    for (size_t i = 0; i < points; ++i) {
        if (!number[i]) continue;   /* no triangle uses it */
        for (size_t k = 0; k < 3; ++k) {
            level.positions[3 * (size_t)next + k] = level.positions[3 * i + k];
            level.normals[3 * (size_t)next + k] = level.normals[3 * i + k];
            if (k < 2) level.uvs[2 * (size_t)next + k] = level.uvs[2 * i + k];
        }
        level.source[next] = level.source[i];
        number[i] = next++;
    }
    level.positions.resize(3 * (size_t)next);
    level.normals.resize(3 * (size_t)next);
    level.uvs.resize(2 * (size_t)next);
    level.source.resize(next);
    for (uint32_t& i : level.indices) i = number[i];
}

/* What hangs together never gets smaller than four triangles, so a model with 500 screws would have 2000 triangles in its lowest
 * level. From where the level takes over a screw is smaller than a pixel. It is left out there, the smallest ones first, as long as
 * all of them together have at most a hundredth of the surface: the leaves of a tree are small too, and there are many of them. */
void withoutSmallShells(SeamOutput& level, double shell) {
    const size_t points = level.source.size(), triangles = level.materials.size();
    if (!(shell > 0) || triangles == 0) return;
    Groups groups(points);
    std::vector<uint32_t> order(points);
    std::iota(order.begin(), order.end(), 0u);
    const auto place = [&](uint32_t i) { return &level.positions[3 * (size_t)i]; };
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) {
        const float *p = place(a), *q = place(b);
        for (int k = 0; k < 3; ++k) if (p[k] != q[k]) return p[k] < q[k];
        return a < b;
    });
    for (size_t i = 1; i < points; ++i)
        if (std::equal(place(order[i]), place(order[i]) + 3, place(order[i - 1]))) groups.join(order[i], order[i - 1]);
    for (size_t f = 0; f < triangles; ++f) {
        groups.join(level.indices[3 * f], level.indices[3 * f + 1]);
        groups.join(level.indices[3 * f], level.indices[3 * f + 2]);
    }
    struct Shell { double low[3] = {1e300, 1e300, 1e300}, high[3] = {-1e300, -1e300, -1e300}, area = 0, size = 0; };
    std::vector<Shell> shells(points);
    double whole = 0;
    for (size_t f = 0; f < triangles; ++f) {
        Shell& s = shells[groups.top(level.indices[3 * f])];
        double side[2][3];
        for (int c = 0; c < 3; ++c) {
            const float* p = place(level.indices[3 * f + (size_t)c]);
            for (int k = 0; k < 3; ++k) {
                s.low[k] = std::min(s.low[k], (double)p[k]);
                s.high[k] = std::max(s.high[k], (double)p[k]);
                if (c > 0) side[c - 1][k] = (double)p[k] - (double)place(level.indices[3 * f])[k];
            }
        }
        double sum = 0;
        for (int k = 0; k < 3; ++k) {
            const double cross = side[0][(k + 1) % 3] * side[1][(k + 2) % 3] - side[0][(k + 2) % 3] * side[1][(k + 1) % 3];
            sum += cross * cross;
        }
        s.area += std::sqrt(sum) / 2;
        whole += std::sqrt(sum) / 2;
    }
    std::vector<uint32_t> small;
    for (size_t i = 0; i < points; ++i) {
        if (groups.up[i] != i || shells[i].low[0] > shells[i].high[0]) continue;
        shells[i].size = sizeOf(shells[i].low, shells[i].high);
        if (shells[i].size < shell) small.push_back((uint32_t)i);
    }
    std::sort(small.begin(), small.end(), [&](uint32_t a, uint32_t b) { return shells[a].size != shells[b].size ? shells[a].size < shells[b].size : a < b; });
    std::vector<uint8_t> goes(points, 0);
    double gone = 0;
    for (uint32_t i : small) {
        gone += shells[i].area;
        if (gone > whole / 100) break;
        goes[i] = 1;
    }
    size_t next = 0;
    for (size_t f = 0; f < triangles; ++f) {
        if (goes[groups.top(level.indices[3 * f])]) continue;
        for (size_t c = 0; c < 3; ++c) level.indices[3 * next + c] = level.indices[3 * f + c];
        level.materials[next++] = level.materials[f];
    }
    level.indices.resize(3 * next);
    level.materials.resize(next);
    withoutLoosePoints(level);
}

/* The points and the triangles of each part side by side, in the order of the parts, otherwise in the order they had: that one was
 * chosen so that it packs well. False: two parts share a point. */
bool partByPart(SeamOutput& level) {
    const size_t points = level.source.size(), triangles = level.materials.size();
    std::vector<int32_t> part(points, -1);
    for (size_t i = 0; i < 3 * triangles; ++i) {
        int32_t& p = part[level.indices[i]];
        if (p >= 0 && p != level.materials[i / 3]) return false;
        p = level.materials[i / 3];
    }
    std::vector<uint32_t> order(points), number(points), row(triangles);
    std::iota(order.begin(), order.end(), 0u);
    std::iota(row.begin(), row.end(), 0u);
    std::stable_sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) { return part[a] < part[b]; });
    std::stable_sort(row.begin(), row.end(), [&](uint32_t a, uint32_t b) { return level.materials[a] < level.materials[b]; });
    SeamOutput out;
    for (size_t i = 0; i < points; ++i) {
        const size_t from = order[i];
        number[from] = (uint32_t)i;
        out.positions.insert(out.positions.end(), &level.positions[3 * from], &level.positions[3 * from] + 3);
        out.normals.insert(out.normals.end(), &level.normals[3 * from], &level.normals[3 * from] + 3);
        out.uvs.insert(out.uvs.end(), &level.uvs[2 * from], &level.uvs[2 * from] + 2);
        out.source.push_back(level.source[from]);
    }
    for (size_t f : row) {
        for (size_t c = 0; c < 3; ++c) out.indices.push_back(number[level.indices[3 * f + c]]);
        out.materials.push_back(level.materials[f]);
    }
    level = std::move(out);
    return true;
}

} // namespace

extern "C" {

void* upload_levels_open(const float* positions, const float* normals, const float* uvs, int32_t points,
                         const uint32_t* indices, const int32_t* parts, int32_t triangles) {
    if (!positions || !normals || !uvs || !indices || !parts || points < 1 || triangles < 1) return nullptr;
    try {
        SeamInput in;
        in.positions = positions;
        in.normals = normals;
        in.uvs = uvs;
        in.pointCount = (uint32_t)points;
        in.indices = indices;
        in.materials = parts;
        in.triangleCount = (uint32_t)triangles;
        std::unique_ptr<Handle> handle(new Handle);
        handle->work.reset(new SeamSimplifier(in, usualParams()));
        return handle->work->good() ? handle.release() : nullptr;
    } catch (...) {
        return nullptr;
    }
}

int32_t upload_levels_drop(void* handle, double shell) {
    if (!handle || !static_cast<Handle*>(handle)->work) return -1;
    std::unique_ptr<SeamSimplifier>& work = static_cast<Handle*>(handle)->work;
    try {
        SeamOutput left = work->result();
        const size_t before = left.materials.size();
        withoutSmallShells(left, shell);
        if (left.materials.empty() || left.materials.size() == before) return 0;
        static_cast<Handle*>(handle)->spent += work->stats().maxErrAccepted;
        work.reset();   /* first, because a large model has no room for two of them */
        SeamInput in;
        in.positions = left.positions.data();
        in.normals = left.normals.data();
        in.uvs = left.uvs.data();
        in.pointCount = (uint32_t)left.source.size();
        in.indices = left.indices.data();
        in.materials = left.materials.data();
        in.triangleCount = (uint32_t)left.materials.size();
        work.reset(new SeamSimplifier(in, usualParams()));
        if (work->good()) return 0;
    } catch (...) {
    }
    work.reset();
    return -1;
}

int32_t upload_levels_work(void* handle, int32_t triangles, double error, int32_t milliseconds) {
    if (!handle || !static_cast<Handle*>(handle)->work) return -1;
    try {
        Handle& h = *static_cast<Handle*>(handle);
        const double limit = error > 0 ? std::max(error - h.spent, error * 1e-3) : 0;
        return h.work->work((uint32_t)std::max(1, triangles), limit, std::max(0, milliseconds)) ? 1 : 0;
    } catch (...) {
        static_cast<Handle*>(handle)->work.reset();   /* it stopped in the middle of a step: nobody may go on with it */
        return -1;
    }
}

int32_t upload_levels_left(void* handle) {
    return handle && static_cast<Handle*>(handle)->work ? (int32_t)static_cast<Handle*>(handle)->work->triangles() : 0;
}

int32_t upload_levels_take(void* handle, double grid, int32_t normal_parts, int32_t counts[2]) {
    if (!handle || !counts || !static_cast<Handle*>(handle)->work) return -1;
    Handle& h = *static_cast<Handle*>(handle);
    counts[0] = counts[1] = 0;
    try {
        h.level = h.work->result();
        roundLevel(h.level, grid, normal_parts);
        if (!partByPart(h.level)) {
            h.level = SeamOutput();
            return -1;
        }
    } catch (...) {
        h.level = SeamOutput();
        return -1;
    }
    counts[0] = (int32_t)h.level.source.size();
    counts[1] = (int32_t)h.level.materials.size();
    return 0;
}

int32_t upload_levels_copy(void* handle, float* positions, float* normals, float* uvs, int32_t points,
                           uint32_t* indices, int32_t* parts, int32_t triangles) {
    if (!handle || !positions || !normals || !uvs || !indices || !parts) return -1;
    const SeamOutput& level = static_cast<Handle*>(handle)->level;
    if (points < 0 || triangles < 0 || (size_t)points != level.source.size() || (size_t)triangles != level.materials.size()) return -1;
    std::copy(level.positions.begin(), level.positions.end(), positions);
    std::copy(level.normals.begin(), level.normals.end(), normals);
    std::copy(level.uvs.begin(), level.uvs.end(), uvs);
    std::copy(level.indices.begin(), level.indices.end(), indices);
    std::copy(level.materials.begin(), level.materials.end(), parts);
    return 0;
}

void upload_levels_close(void* handle) { delete static_cast<Handle*>(handle); }

} // extern "C"
