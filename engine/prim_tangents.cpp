/* prim_tangents.cpp -- [PRIMTAN-CPP] per-vertex tangents for a generated prim volume (lane-MAT, 2026-10-17).
 *
 * The C++ port of Volume.hs withSweepTangents: the triangle UV-gradient pass (MeshDecode.hs computeTangents ==
 * mesh_decode.cpp's generated-tangent path; both use pbr_tangent_generate.h), the green-up sign, then the prim
 * handedness rule (w negated on every vertex outside the cap block [capLo, capHi), whose normals point into the
 * solid). It runs IN PLACE over the PBRVertex array the render thread has already poked, right before the vertex
 * buffer is created (Materials.hs createPrimVertexBuffer), so the Haskell sweep no longer builds boxed tangent vectors
 * and the callers that only need positions (picking, oracle tools) stop paying for tangents.
 *
 * PIN: runs inside the buffer-create node (PIN_RENDER, DrawLoopBody.hs / HudRender.hs). C++ over a POD array the
 * render thread forced and poked; no thunk domain, so PIN_SOLE_FORCER does not apply.
 *
 * Built with -ffp-contract=off (CMakeLists.txt): FMA contraction would move clang's mul+add off GHC's separate ops; the
 * C gate proved this TU bit-exact against withSweepTangents with that flag (the oracle was deleted after the gate).
 */
#include "renderer_c_api.h"
#include "renderer_types.h"
#include "mesh_decode.h"            // mesh_decode_tangent_convention(): the green-up sign mesh decode applies
#include "pbr_tangent_generate.h"

#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <vector>

namespace {

/* Same variable and sign as MeshDecode.hs meshTangentWSign / mesh_decode.cpp meshTangentWSign(); read through the
 * engine's own accessor so the two C++ producers cannot disagree. */
float primTangentWSign() {
    return mesh_decode_tangent_convention() == 0x554E5247u /* "GRNU" */ ? -1.0f : 1.0f;
}

}  // namespace

/* Returns 0 on success; 1 = null pointer, 2 = stride is not sizeof(PBRVertex), 3 = nv == 0, 4 = capLo > capHi. On a
 * non-zero return the array is untouched (the vertices keep the sweep's constant T = (1,0,0,1)). */
extern "C" RENDERER_API int engine_prim_fill_tangents(void* verts, uint32_t nv, uint32_t strideBytes,
                                                      const uint16_t* idx, uint32_t ni, uint32_t capLo,
                                                      uint32_t capHi) {
    if (!verts || (ni > 0 && !idx)) return 1;
    if (strideBytes != sizeof(PBRVertex)) return 2;
    if (nv == 0) return 3;
    if (capLo > capHi) return 4;
    PBRVertex* v = static_cast<PBRVertex*>(verts);

    // Triangles in index order; a triangle with any index >= nv is skipped (computeTangents' guard).
    std::vector<PbrGenVec3> tanAcc(nv);
    std::vector<PbrGenVec3> bitAcc(nv);
    const uint32_t numTris = ni / 3;
    for (uint32_t tr = 0; tr < numTris; ++tr) {
        const uint16_t i0 = idx[tr * 3 + 0], i1 = idx[tr * 3 + 1], i2 = idx[tr * 3 + 2];
        if (i0 >= nv || i1 >= nv || i2 >= nv) continue;
        const PBRVertex& p0 = v[i0]; const PBRVertex& p1 = v[i1]; const PBRVertex& p2 = v[i2];
        const PbrTriangleTangents d = pbrTriangleTangents(
            {p0.pos[0], p0.pos[1], p0.pos[2]},
            {p1.pos[0], p1.pos[1], p1.pos[2]},
            {p2.pos[0], p2.pos[1], p2.pos[2]},
            {p0.texCoord[0], p0.texCoord[1]}, {p1.texCoord[0], p1.texCoord[1]}, {p2.texCoord[0], p2.texCoord[1]});
        for (const uint16_t vi : { i0, i1, i2 }) {   // i0, i1, i2 in order, as computeTangents' addT
            tanAcc[vi].x += d.tangent.x;   tanAcc[vi].y += d.tangent.y;   tanAcc[vi].z += d.tangent.z;
            bitAcc[vi].x += d.bitangent.x; bitAcc[vi].y += d.bitangent.y; bitAcc[vi].z += d.bitangent.z;
        }
    }

    const float wSign = primTangentWSign();
    for (uint32_t i = 0; i < nv; ++i) {
        PBRVertex& pv = v[i];
        const PbrGeneratedTangent t = pbrFinalizeGeneratedTangent(
            {pv.normal[0], pv.normal[1], pv.normal[2]}, tanAcc[i], bitAcc[i]);
        float w = wSign * t.w;
        // Side-type blocks (everything outside the caps) carry inward normals: negate w so the visible frame comes
        // out the same as a cap's (Volume.hs withSweepTangents).
        if (i < capLo || i >= capHi) w = -w;
        pv.tangent[0] = t.x; pv.tangent[1] = t.y; pv.tangent[2] = t.z; pv.tangent[3] = w;
    }
    return 0;
}
