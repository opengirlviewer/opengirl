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
