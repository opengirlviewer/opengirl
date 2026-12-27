#pragma once
/*
 * [SL-GROUND] Which of a region's four ground pictures shows where, the way the Second Life viewer does it, so that a
 * region's sand, grass and rock lie on the same spots here as in Second Life's Windows viewer (the tables come from the
 * C runtime's rand(), so the same code built for Mac or Linux draws other ones).
 *
 * This is a port. Read in the Second Life viewer (https://github.com/secondlife/viewer, commit 6ecec638):
 *   indra/newview/noise.h, noise.cpp           the noise and its tables (srand(42) + the Windows C runtime's rand())
 *   indra/newview/llvlcomposition.cpp          generateHeights: height + noise -> place on the scale of four pictures
 *   indra/newview/llsurfacepatch.cpp           eval: the slow noise that picks the shape of the soft edges
 *   indra/newview/llviewerregion.cpp           which corner each handshake value belongs to
 *   indra/newview/app_settings/shaders/class1/deferred/terrainF.glsl   how the four pictures are put together
 * Changed: our own C++, one table per region instead of a layer object, and the soft edge is a formula of ours
 * (kMid, kLeft, kRight below), fitted to what the viewer shows; its picture file is not used.
 *
 * Second Life Viewer Source Code
 * Copyright (C) 2007, 2010-2013, Linden Research, Inc.
 *
 * This library is free software; you can redistribute it and/or modify it under the terms of the GNU Lesser General
 * Public License as published by the Free Software Foundation; version 2.1 of the License only.
 *
 * This library is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
 * warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Lesser General Public License for more
 * details (licenses/LGPL-2.1.txt).
 *
 * CPU only: no Vulkan, no engine types. Tested by engine/tests/ground_mix_selftest.cpp.
 */

#include <cmath>
#include <cstddef>
#include <cstdint>
#include <vector>

namespace slground {

// Ground points along a region's edge, 1 m apart. Point 256 is the neighbour's point 0: both regions compute the same
// value there, so the pattern runs on across the border.
constexpr int kPoints = 257;
// One ground picture is 12 m wide (the viewer's RenderTerrainScale), counted from the grid's zero point.
constexpr uint32_t kPictureMeters = 12;

// What a RegionHandshake says about the ground, plus the region's place on the grid.
struct Region {
    // Corner order as in the message: 00, 01, 10, 11. First digit = west (0) / east (1), second = south (0) / north (1).
    float start[4] = {0.0f, 0.0f, 0.0f, 0.0f};
    float range[4] = {1.0f, 1.0f, 1.0f, 1.0f};
    uint32_t globalX = 0;   // metres east of the grid's zero point (region handle, high half)
    uint32_t globalY = 0;   // metres north (low half)
};

// One ground point: depends only on its place on the grid, never on heights or settings.
struct Cell {
    float   wobble = 0.0f;  // metres added to the height before the pictures are chosen
    uint8_t edge[4] = {255, 255, 255, 255};   // soft edge between two pictures: middle, reach left, reach right (x / 255)
};

struct NoiseTables {
    int   p[514];
    float g[514][2];
};

// The viewer seeds its tables with a fixed number "for stable terrain texturing". rand() below is the Windows C
// runtime's; it draws in the same order: g1, two of g2, three of g3 per entry, then the shuffle.
inline const NoiseTables& noiseTables() {
    static const NoiseTables tables = [] {
        constexpr int B = 256;
        NoiseTables t{};
        uint32_t seed = 42;
        auto draw = [&seed]() -> int {
            seed = seed * 214013u + 2531011u;
            return static_cast<int>((seed >> 16) & 0x7fffu);
        };
        for (int i = 0; i < B; i++) {
            t.p[i] = i;
            draw();
            float v[2];
            for (float& c : v) c = static_cast<float>(draw() % (B + B) - B) / static_cast<float>(B);
            const float len = std::sqrt(v[0] * v[0] + v[1] * v[1]);
            t.g[i][0] = len > 0.0f ? v[0] / len : 0.0f;
            t.g[i][1] = len > 0.0f ? v[1] / len : 0.0f;
            for (int j = 0; j < 3; j++) draw();
        }
        for (int i = B - 1; i > 0; i--) {
            const int j = draw() % B;
            const int k = t.p[i];
            t.p[i] = t.p[j];
            t.p[j] = k;
        }
        for (int i = 0; i < B + 2; i++) {
            t.p[B + i] = t.p[i];
            t.g[B + i][0] = t.g[i][0];
            t.g[B + i][1] = t.g[i][1];
        }
        return t;
    }();
    return tables;
}

inline float noise2(float x, float y) {
    const NoiseTables& n = noiseTables();
    const float tx = x + 4096.0f, ty = y + 4096.0f;
    const int ix = static_cast<int>(tx), iy = static_cast<int>(ty);
    const int bx0 = ix & 255, bx1 = (bx0 + 1) & 255, by0 = iy & 255, by1 = (by0 + 1) & 255;
    const float rx0 = tx - static_cast<float>(ix), ry0 = ty - static_cast<float>(iy);
    const float rx1 = rx0 - 1.0f, ry1 = ry0 - 1.0f;
    const int i = n.p[bx0], j = n.p[bx1];
    const float sx = rx0 * rx0 * (3.0f - 2.0f * rx0), sy = ry0 * ry0 * (3.0f - 2.0f * ry0);
    auto at = [&n](int b, float rx, float ry) { return rx * n.g[b][0] + ry * n.g[b][1]; };
    const float u0 = at(n.p[i + by0], rx0, ry0), v0 = at(n.p[j + by0], rx1, ry0);
    const float u1 = at(n.p[i + by1], rx0, ry1), v1 = at(n.p[j + by1], rx1, ry1);
    const float a = u0 + sx * (v0 - u0), b = u1 + sx * (v1 - u1);
    return a + sy * (b - a);
}

// Metres added to the ground's height at one place of the grid: patches of about 22 m, broken up by 5 m and 2.5 m ones.
inline float wobbleAt(double globalX, double globalY) {
    constexpr float kInv = 1.0f / 4.9215f;
    const float x = static_cast<float>(globalX) * kInv, y = static_cast<float>(globalY) * kInv;
    float w = noise2(x * 0.2222222222f, y * 0.2222222222f) * 6.5f;
    w += (noise2(2.0f * x, 2.0f * y) / 2.0f + noise2(x, y)) * (1.5f * 1.5f);
    return w * 2.0f;
}

// 0 .. 1, changes over about 155 m: which shape the soft edge has here.
inline float edgePickAt(double globalX, double globalY) {
    constexpr float kInv = (1.0f / (4.9215f * 7.0f)) * 0.2222222222f;
    const float x = std::fmod(static_cast<float>(globalX) * kInv, 256.0f);
    const float y = std::fmod(static_cast<float>(globalY) * kInv, 256.0f);
    const float r = noise2(x, y) * 0.75f + 0.5f;
    return r < 0.0f ? 0.0f : (r > 1.0f ? 1.0f : r);
}

// The soft edge for a pick r: mean, then cos / sin of 1 .. 5 turns over r. Fit: the four pictures' shares are off by
// .041 on average, 95 % of the ground under .10 (one plain edge everywhere: .093 / .30).
constexpr float kMid[11]   = {0.5382f, 0.0716f, 0.0112f, -0.0802f, -0.0763f, 0.0256f, 0.0589f, 0.0236f, 0.0125f, -0.0105f, -0.0099f};
constexpr float kLeft[11]  = {0.4679f, 0.0843f, -0.0973f, -0.1784f, -0.1286f, 0.0943f, 0.0514f, 0.0557f, -0.0489f, -0.0252f, -0.0362f};
constexpr float kRight[11] = {0.4738f, -0.0729f, -0.0782f, 0.0712f, 0.1558f, 0.0273f, -0.0831f, -0.0571f, -0.0454f, 0.0324f, 0.0502f};

inline void edgeBytes(float r, uint8_t out[4]) {
    struct Table { uint8_t v[256][4]; };
    static const Table table = [] {
        Table t{};
        for (int i = 0; i < 256; i++) {
            const double a = 6.283185307179586 * (i + 0.5) / 256.0;
            const float* const curves[3] = {kMid, kLeft, kRight};
            for (int c = 0; c < 3; c++) {
                double s = curves[c][0];
                for (int k = 1; k <= 5; k++) s += curves[c][2 * k - 1] * std::cos(k * a) + curves[c][2 * k] * std::sin(k * a);
                s = s < 0.02 ? 0.02 : (s > 1.0 ? 1.0 : s);   // never 0: the shader divides by the two reaches
                t.v[i][c] = static_cast<uint8_t>(s * 255.0 + 0.5);
            }
            t.v[i][3] = 255;
        }
        return t;
    }();
    int i = static_cast<int>(r * 256.0f);
    i = i < 0 ? 0 : (i > 255 ? 255 : i);
    for (int c = 0; c < 4; c++) out[c] = table.v[i][c];
}

// All points of a region: out[north * kPoints + east]. FREE (pin class): plain data in, plain data out, any thread.
inline void buildCells(uint32_t globalX, uint32_t globalY, std::vector<Cell>& out) {
    out.resize(static_cast<size_t>(kPoints) * kPoints);
    for (int north = 0; north < kPoints; north++) {
        for (int east = 0; east < kPoints; east++) {
            const double x = static_cast<double>(globalX) + east, y = static_cast<double>(globalY) + north;
            Cell& c = out[static_cast<size_t>(north) * kPoints + east];
            c.wobble = wobbleAt(x, y);
            edgeBytes(edgePickAt(x, y), c.edge);
        }
    }
}

inline float cornerMix(const float v[4], float east, float north) {   // 0 .. 1 across the region
    return (1.0f - east) * (1.0f - north) * v[0] + (1.0f - east) * north * v[1]
         + east * (1.0f - north) * v[2] + east * north * v[3];
}

// Place on the scale of the four pictures: 0 = all of the first .. 3 = all of the last.
inline float placeOnScale(const Region& r, int east, int north, float height, float wobble) {
    const float fe = static_cast<float>(east) / 256.0f, fn = static_cast<float>(north) / 256.0f;
    const float t = (height + wobble - cornerMix(r.start, fe, fn)) * 4.0f / cornerMix(r.range, fe, fn);
    if (!(t > 0.0f)) return 0.0f;   // also a range of 0 with nothing above it (not a number)
    return t > 3.0f ? 3.0f : t;
}

// The engine's ground grid runs the other way round (engine X = -north, Z = -east): column 0 is the north edge,
// row 0 the east edge. The same turn as TerrainSystem::sampleHeight.
inline int eastOfRow(int row) { return kPoints - 1 - row; }
inline int northOfColumn(int column) { return kPoints - 1 - column; }

// What one ground vertex carries: uv.x = place on the scale, colour = the soft edge.
inline void vertexMix(const Region& r, const std::vector<Cell>& cells, int column, int row, float height,
                      float uv[2], uint8_t colour[4]) {
    const int east = eastOfRow(row), north = northOfColumn(column);
    const Cell& c = cells[static_cast<size_t>(north) * kPoints + east];
    uv[0] = placeOnScale(r, east, north, height, c.wobble);
    uv[1] = 0.0f;
    for (int i = 0; i < 4; i++) colour[i] = c.edge[i];
}

// Where the pictures start: texture coordinate = (east, -north) / 12 + this. Our textures have row 0 at the top, the
// viewer counts from the bottom: hence the minus. Only the part under one picture counts, so nothing is lost in floats.
inline void pictureOffset(const Region& r, float out[2]) {
    out[0] = static_cast<float>(r.globalX % kPictureMeters) / static_cast<float>(kPictureMeters);
    out[1] = -static_cast<float>(r.globalY % kPictureMeters) / static_cast<float>(kPictureMeters);
}

}  // namespace slground
