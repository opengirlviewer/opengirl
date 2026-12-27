/* mesh_simplify_seams.h: fewer triangles, with both sides of every seam going together (lane-UPLOAD, 2026-12-22).
 *
 * A graphics card needs a point of its own for every UV, normal and material, so a mesh lies cut open along all its seams. The
 * operator of mesh_simplify.h keeps the cuts closed by leaving most of their points where they are. Here the cuts are sewn up first,
 * and only then triangles go. SimplifyParams::seamsTogether switches it on for simplify_qem_to_tri_target() and
 * simplify_qem_to_vert_frac(); it is off by default, and then nothing in this file runs.
 *
 * THE RULE. All points on one spot whose triangles hang together from side to side are ONE place. The place has one position; each
 * side of a seam (a "chart": one UV and one material; a "shade": one normal) keeps its own values there. A collapse makes one place
 * of two, with everything on them. There is no second position that could stay behind, so a crack cannot open: a closed mesh stays
 * closed.
 *
 * THE CASES, and what happens to every twin. Strict is the rule of the brief; free (seamJunctionsMove) also lets the points go that
 * strict holds.
 *
 *   1. An edge inside one surface. One point at each end; they become one, where the original planes are nearest.
 *   2. An edge along a seam. Two points at each end. The two on the left become one, the two on the right become one, both on the same
 *      new spot. Each side gets its UV and its normal from its own triangles.
 *   3. An inner point beside a seam. It goes into the twin on its own side. The seam stays where it is and keeps its values; the twin
 *      on the other side does not notice.                                                   Free: the place may move, then all its twins do.
 *   4. The end of a seam: one point there, two at the next one. The end stays. The next one may go into it: then both its twins become
 *      the one point.                                                                       Free: the end may go too.
 *   5. Three or more seams in one point. It stays. The next point of each seam may go into it, the left twin into the point of the
 *      chart on the left, the right twin into the one on the right; the other charts do not notice.
 *                                                                 Free: it may go too, all its twins in one step, along any of its edges.
 *   6. An open rim: a seam with nothing on the other side. As 2, with one triangle less each time. A point where a seam meets the rim
 *      is as 5. Two points of rims never become one across the surface; the surface would hang together in one point only.
 *   7. Two materials side by side. As 2, also where they share a point and a UV: each triangle keeps its material.
 *   8. A UV seam and a hard edge in one place are one seam: a twin has its own UV and its own normal. Where only one of the two goes on,
 *      the point is an end, as 4.
 *   9. Two shells that touch in one point without a common edge. Two places on one spot. Neither knows of the other, each stays closed.
 *  10. An edge with three or more triangles. They are sorted into pairs: first those that use the same two points, then by turning from
 *      each triangle towards its back until another one comes, which is the one that bounds the same solid. Each pair is an edge of its
 *      own (two boxes side by side, the two layers of a leaf). If the pairs do not come out even, or there are over 64 triangles, the points
 *      of that edge stay, in both modes.
 *      The same triangle a second time (material, UVs and front too) goes before all of this: it shows nothing.
 *  11. A leaf: two layers at the same points that look away from each other. Its rim has two triangles, front and back, so it is a seam
 *      and holds them together. Inside, front and back are two places and go their own ways.
 *  12. An edge that crosses from one seam to another. Strict: never. Free: the strip between them gets narrower there; when its last
 *      triangle goes, the charts on its two sides lie side by side.
 *
 * Refused in every case: two places with a neighbour in common that is not across a triangle that goes (a tube would be pinched
 * together); two places joined by two edges; a collapse that leaves no triangle around the point; a triangle that would turn by more
 * than acos(flipCosMin), against the step before or against its first normal, or would become a needle.
 *
 * WHAT A COLLAPSE COSTS. The largest distance from the new spot to any original triangle's plane that the two places stand for. A
 * plane along every edge of a seam, a rim and a fold, square to its triangle, is one of them: a seam that leaves its own line pays for
 * that. The slide of the texture counts like a distance: on every chart, how far away on the original the UV of the new point belongs.
 * A tenth of the average is added, so that of two equal collapses the better one goes first. Cheapest first.
 *
 * Of SimplifyParams it reads maxErrWorld, flipCosMin, uvSlide, foldPlanes, foldCos and seamJunctionsMove. There is no limit for the
 * area: the distance is one. A mesh that hangs on bones is refused (SimplifyStats::refusedWorn). Nothing here depends on the order of
 * a hash table or on a thread: the same mesh always gives the same bytes. PIN class: FREE.
 */
#pragma once

#include "mesh_simplify.h"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

/* A mesh as the caller has it, all materials in one table. The pointers have to be good until the constructor returns; it makes copies. */
struct SeamInput {
    const float*    positions = nullptr;   /* x y z */
    size_t          positionStride = 12;   /* bytes from one point to the next */
    const float*    normals = nullptr;     /* x y z, length 1 */
    size_t          normalStride = 12;
    const float*    uvs = nullptr;         /* u v; null = none */
    size_t          uvStride = 8;
    uint32_t        pointCount = 0;
    const uint32_t* indices = nullptr;     /* 3 for each triangle, all below pointCount */
    const int32_t*  materials = nullptr;   /* 1 for each triangle, any numbers; null = all the same */
    uint32_t        triangleCount = 0;
};

/* The triangles that are left, in the order of the input. No point is shared by two materials. */
struct SeamOutput {
    std::vector<float>    positions, normals, uvs;
    std::vector<uint32_t> source;          /* for each point one of the input that lay on the same side of the seam */
    std::vector<uint32_t> indices;
    std::vector<int32_t>  materials;
};

class SeamSimplifier {
public:
    SeamSimplifier(const SeamInput& input, const SimplifyParams& params);
    ~SeamSimplifier();
    SeamSimplifier(const SeamSimplifier&) = delete;
    SeamSimplifier& operator=(const SeamSimplifier&) = delete;

    /* False: there is nothing to work with (no triangle, or numbers that are none; see stats). */
    bool good() const;
    uint32_t triangles() const;
    /* Goes on until this many triangles are left, or the next collapse would cost more than the limit (maxErrWorld, or what work() was given
     * last), or nothing may go any more. It can be called again with a lower number: the result is the same as going there at once. */
    uint32_t run(uint32_t targetTriangles);
    /* Goes on as run() does, but with this limit for the error from now on (units of the input; 0 = none), and only for about so many
     * milliseconds. True: it is not finished, call it again. So the caller can ask in between whether anybody still wants the result.
     * Whatever the slices are, the bytes are those of one call. With 0 milliseconds it takes one small step each time.
     * The limit may go up and down from one goal to the next. The constructor and result() are not in slices. */
    bool work(uint32_t targetTriangles, double largestError, int milliseconds);
    /* The mesh as it is now. It is whole at any time, also between two slices. */
    SeamOutput result() const;
    /* Errors in the units of the input. maxGeoErrAccepted: distance; maxUvSlideAccepted: slide of the texture, on both sides of the seams. */
    const SimplifyStats& stats() const;
    /* For the test: walks around every place. Empty = all is well. */
    std::string audit() const;
    /* For the test: forgets all prices. When work() has said that nothing may go any more, it must say so again after this. */
    void priceAgain();

private:
    struct State;
    std::unique_ptr<State> state;
};

/* The last step for a level that is uploaded: numbers without digits that nobody can see. Second Life charges for the compressed bytes of
 * a level, most of all for those of the lowest one, and a spot found by calculation has 16 busy bits where a hand-made one has few.
 *
 *   step            the coarsest grid on each axis, as a length: a fraction of a pixel at the distance where the level takes over. A
 *                   point moves by half of it at most.
 *   partsOfNormal   a normal goes to so many parts of 1 on each axis
 *
 * An asset holds positions as 16-bit parts of the box around the level, and UVs as parts of the range of a face. The numbers go to every
 * 2nd, 4th, ... 1024th of those, so that their low bits are 0. Points on one spot stay on one spot: no crack opens. The corners of a
 * triangle that would turn or vanish keep their exact place. Points that have become equal become one; they are sorted by height, and each
 * triangle starts with its lowest number, because equal numbers side by side pack best. */
void roundLevel(SeamOutput& level, double step, int partsOfNormal);

/* What simplify_qem_to_tri_target() does when params.seamsTogether is set. */
uint32_t simplify_seams_to_tri_target(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    uint32_t                             targetTris,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    const SimplifyParams&                params,
    SimplifyStats&                       stats);
