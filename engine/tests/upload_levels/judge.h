// The judge of the comparison: how far is a level of detail from the original? It knows neither our decimator nor meshoptimizer, and it
// has the same rules for both.
//
//   distance  from random points on one surface to the nearest point of the other one, both ways; points lie on every triangle as densely as
//             on every other one, and all corners are asked as well
//   slide     a point of the level shows a place of the texture. How far away on the original does that place lie from the point below it?
//   turn      the angle between the normal the level is lit with and the one of the original below it
//   wrong     the share of the level's area with a material that the original does not have there
//   holes     open edges of the level that do not lie on an open edge of the original
//   over      triangles that look into the original instead of out of it
//
// "Below" means: on the original, no farther away than its nearest point plus one pixel, as large as a pixel is at the distance where the
// level takes over. What nobody can tell apart does not count.
#pragma once

#include "level_file.h"

#include <cstdint>
#include <string>

struct Verdict {
    int64_t triangles = 0, points = 0;
    double  largest = 0, mean = 0;                    // in the units of the model (metres)
    double  lost = 0, added = 0;                      // the largest distance from the original to the level, and the other way round
    double  area = 0;                                 // of the level, 1 = as the original
    double  slide = 0, slide99 = 0, slideMean = 0;    // metres on the original; 99 = what 99 of 100 points stay below
    double  turn = 0, turn99 = 0, turnMean = 0;       // degrees
    double  wrong = 0;                                // 1 = all of it
    int64_t holes = 0, open = 0, many = 0;            // edges; many = with more than two triangles
    double  holeLength = 0;
    int64_t over = 0;                                 // triangles
    double  overArea = 0;                             // share of the level
};

// pixel: metres that one pixel shows. points: random points on each of the two surfaces.
Verdict judge(const Level& original, const Level& level, double pixel, int64_t points, uint64_t seed);

// Metres that one pixel shows `times` half diagonals away, on a screen of 1080 lines that shows 60 degrees from top to bottom.
double pixelAt(double halfDiagonal, double times);

// The largest distance of a corner of one level from the surface of the other one, both ways.
double cornersApart(const Level& a, const Level& b);

// Half the diagonal of the box around a level.
double halfDiagonal(const Level& level);

// Meshes with a known answer; empty = the judge found every one of them.
std::string checkJudge(const Level& chair);
