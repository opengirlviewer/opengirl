/* ladder_qdcheck.h -- [HYB3 items 3 / 3b, lane-QD 2026-10-17] the per-mesh inputs the CPU checks need BEYOND ladder_hyb::Grid.
 * Grid (ladder_hyb.h, interface v2) stays the bind-pose contract; this side struct carries what only a RIGGED mesh has, so the
 * CPU confirm (item 3, ladder_pixcpu) can judge a level against max(bind, lane M's 3 canonical poses) exactly as our qd desk
 * gate did (qd.cpp b699ddac canonPalette L1630 + applyCanonPose L1673; Envy ruling 10-17: "item 3 for rigged = max(bind,
 * 3 poses)"). Statics pass nullptr: bind only.
 *
 * Filled by the builder from its CpuMesh (lane-OP): per Grid vertex the skin slots, per mesh the joint names + pivots. The
 * positions / normals in the Grid already have the bind shape matrix baked (the operator's input), and so do the pivots.
 *
 * Threading / pin class: FREE (plain data; the producer owns the arrays and keeps them alive across every hook call). */
#pragma once

#include <cstdint>

namespace ladder_qdcheck {

struct SkinIn {
    /* per Grid vertex, 4 slots: mesh-local joint index (255 = no joint; a weight-0 slot is written as 255, as qd's sj) and its
     * weight (float, as decoded; applyCanonPose normalises by the slot sum itself) */
    const uint8_t* jointIndex = nullptr;     /* 4 * Grid::nVerts */
    const float*   jointWeight = nullptr;    /* 4 * Grid::nVerts */
    /* per mesh-local joint k: the RAW joint name (matched against the engine skeleton by exact name, last-wins as qd) and its
     * pivot in mesh space (3 doubles; all three exactly 0.0 = a singular inverse bind: that joint keeps the skeleton's own
     * pivot, as qd skips it). */
    const char* const* jointName = nullptr;  /* nNames */
    const double*      jointPivot = nullptr; /* 3 * nPivots */
    int                nNames = 0;           /* the engine passes nNames == nPivots == the mesh's joint count; qd's desk files */
    int                nPivots = 0;          /* (jn lines, jo triples) may differ, and qd's rule is kept for both: joints */
                                             /* k >= min(nNames, nPivots) and unknown names map to skeleton joint 0 */
};

}  // namespace ladder_qdcheck
