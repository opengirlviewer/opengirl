// [PBR-FACE-SIDE] (lane-LOOK 2026-12-24) Does the eye see the BACK of this PBR face? glTF: then its shading normal
// turns. N = the stored normal, faceNg = cross(dFdx(P), dFdy(P)) with either sign (it cancels out), toEye = eye - P.
// For unrigged things only: their pipelines call CLOCKWISE front (deferred_renderer.cpp), Second Life's meshes and the
// caps of cut prims run counter-clockwise, so by gl_FrontFacing their OUTSIDE counted as the back and was lit from
// behind. The rigged pipelines call counter-clockwise front, as Second Life does: there gl_FrontFacing is the rule
// (constant RIGGED in the two shaders). Cases + mirror: tests/pbr_material_core_selftest.cpp.
bool pbrBackSeen(vec3 N, vec3 faceNg, vec3 toEye, vec3 P) {
    // Where the plane can't tell, the normal itself is asked, as on old-style faces:
    // - P counts from the region's corner in 32 bits: at 3000 m its steps are .24 mm. Where the next pixel lies less than
    //   some four steps away (close up, zoomed in) faceNg is 0 or noise.
    // - N lies in the plane, to 6 degrees (grass and plant cards with every normal straight up): dot(N, faceNg) is 0 plus
    //   rounding, its sign another one in every pixel.
    vec3 a = abs(P);
    float grain = 4.8e-7 * max(a.x, max(a.y, a.z));
    grain *= grain;
    float nf = dot(N, faceNg), g2 = dot(faceNg, faceNg);
    if (g2 < grain * grain || nf * nf < 0.01 * g2) return dot(N, toEye) < 0.0;
    return nf * dot(toEye, faceNg) < 0.0;
}

// Shared PBR-only fragment tangent-frame consumption contract.
void pbrOrthonormalizeFrame(inout vec3 N, inout vec3 T, inout vec3 B) {
    float n2 = dot(N, N);
    N = n2 > 1.0e-12 ? N * inversesqrt(n2) : vec3(0.0, 0.0, 1.0);

    T -= N * dot(N, T);
    float t2 = dot(T, T);
    if (t2 <= 1.0e-12) {
        vec3 axis = abs(N.z) < 0.999 ? vec3(0.0, 0.0, 1.0)
                                     : vec3(0.0, 1.0, 0.0);
        T = cross(axis, N);
        t2 = dot(T, T);
    }
    T *= inversesqrt(t2);

    vec3 crossNT = cross(N, T);
    float handedness = dot(crossNT, B) < 0.0 ? -1.0 : 1.0;
    B = crossNT * handedness;
}

// [FRAMEFIX] (lane-MAT 2026-10-17; Envy ruling 20:35, rides C) The tangent frame a TRANSFORMED normal map is
// read in. T and B are the raw-UV frame the vertex tangents were built in: T = +u, B = image-up = -v (green-up).
// A map sampled through transformUV's 2x2 part A (rows xform.xy, xform.zw) has its own axes at the columns of
// inverse(A), as (du, dv) directions. Normalised, they keep the map's rotation and the per-axis sign of its repeat
// (a mirrored repeat flips that axis) but not the repeat size, so bump strength stays as authored. A (du, dv)
// direction is T*du - B*dv in this frame, and the map's own up axis is -v'. Identity xform -> mat3(T, B, N)
// exactly. A singular xform (a zero repeat) keeps the raw frame. Mirror: pbr_tangent_frame.h pbrMapFrameAxes.
mat3 pbrMapTangentFrame(vec3 T, vec3 B, vec3 N, vec4 xform) {
    float det = xform.x * xform.w - xform.y * xform.z;
    if (abs(det) < 1.0e-8) return mat3(T, B, N);
    float s = det < 0.0 ? -1.0 : 1.0;
    vec2 ax = normalize(vec2(xform.w, -xform.z) * s);   // map +u' axis, (du, dv)
    vec2 av = normalize(vec2(-xform.y, xform.x) * s);   // map +v' axis, (du, dv)
    return mat3(T * ax.x - B * ax.y,                   // map +x  = +u'
                B * av.y - T * av.x,                   // map +y  = -v' (image up)
                N);
}
