// One level of detail as a file, for the programs of the comparison (the head of levels_tool.cpp says how they work together).
//
//   "LVL1", number of parts; for each part: material (int32), points, triangles, flags (1 = normals, 2 = UVs), then the tables:
//   positions, normals, UVs (float32), indices (uint32). Little endian, nothing in between.
#pragma once

#include <cstdint>
#include <cstdio>
#include <cstring>
#include <vector>

struct LevelPart {                         // the triangles of one material
    int32_t material = -1;
    std::vector<float> positions, normals, uvs;      // 3, 3 and 2 for each point
    std::vector<uint32_t> indices;
    uint32_t points() const { return (uint32_t)(positions.size() / 3); }
    uint32_t triangles() const { return (uint32_t)(indices.size() / 3); }
};
using Level = std::vector<LevelPart>;

inline uint32_t trianglesOf(const Level& level) {
    uint32_t n = 0;
    for (const LevelPart& p : level) n += p.triangles();
    return n;
}

inline uint32_t pointsOf(const Level& level) {
    uint32_t n = 0;
    for (const LevelPart& p : level) n += p.points();
    return n;
}

inline bool readLevel(const char* path, Level& out) {
    out.clear();
    FILE* f = std::fopen(path, "rb");
    if (!f) return false;
    char magic[4];
    uint32_t count = 0;
    bool good = std::fread(magic, 1, 4, f) == 4 && std::memcmp(magic, "LVL1", 4) == 0 && std::fread(&count, 4, 1, f) == 1 && count <= 4096;
    auto table = [&](std::vector<float>& t, size_t n) {
        t.resize(n);
        return n == 0 || std::fread(t.data(), 4, n, f) == n;
    };
    for (uint32_t k = 0; good && k < count; ++k) {
        uint32_t head[3] = {0, 0, 0};
        LevelPart p;
        good = std::fread(&p.material, 4, 1, f) == 1 && std::fread(head, 4, 3, f) == 3 && head[0] <= (1u << 28) && head[1] <= (1u << 28);
        good = good && table(p.positions, 3 * (size_t)head[0]);
        good = good && table(p.normals, head[2] & 1 ? 3 * (size_t)head[0] : 0);
        good = good && table(p.uvs, head[2] & 2 ? 2 * (size_t)head[0] : 0);
        if (good) {
            p.indices.resize(3 * (size_t)head[1]);
            good = p.indices.empty() || std::fread(p.indices.data(), 4, p.indices.size(), f) == p.indices.size();
            for (uint32_t i : p.indices) good = good && i < head[0];
        }
        out.push_back(std::move(p));
    }
    std::fclose(f);
    return good;
}

inline bool writeLevel(const char* path, const Level& level) {
    FILE* f = std::fopen(path, "wb");
    if (!f) return false;
    const uint32_t count = (uint32_t)level.size();
    bool good = std::fwrite("LVL1", 1, 4, f) == 4 && std::fwrite(&count, 4, 1, f) == 1;
    auto table = [&](const void* t, size_t n) { return n == 0 || std::fwrite(t, 4, n, f) == n; };
    for (const LevelPart& p : level) {
        const uint32_t head[3] = {p.points(), p.triangles(), (p.normals.empty() ? 0u : 1u) | (p.uvs.empty() ? 0u : 2u)};
        good = good && std::fwrite(&p.material, 4, 1, f) == 1 && std::fwrite(head, 4, 3, f) == 3 && table(p.positions.data(), p.positions.size()) &&
               table(p.normals.data(), p.normals.size()) && table(p.uvs.data(), p.uvs.size()) && table(p.indices.data(), p.indices.size());
    }
    return std::fclose(f) == 0 && good;
}
