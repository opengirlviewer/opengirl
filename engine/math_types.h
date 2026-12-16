#pragma once

#include <cmath>
#include <cstring>

// Minimal math library for Vulkan rendering.
// All matrices are column-major (GLSL-compatible).
// Coordinate system: right-handed, Y-up.

constexpr float PI = 3.14159265358979323846f;

inline float radians(float degrees) { return degrees * (PI / 180.0f); }

// ---- Vec3 ----

struct Vec3 {
    float x, y, z;

    Vec3 operator+(const Vec3& b) const { return {x + b.x, y + b.y, z + b.z}; }
    Vec3 operator-(const Vec3& b) const { return {x - b.x, y - b.y, z - b.z}; }
    Vec3 operator*(float s) const { return {x * s, y * s, z * s}; }
    Vec3 operator-() const { return {-x, -y, -z}; }
    Vec3& operator+=(const Vec3& b) { x += b.x; y += b.y; z += b.z; return *this; }
};

inline float dot(const Vec3& a, const Vec3& b) {
    return a.x * b.x + a.y * b.y + a.z * b.z;
}

inline Vec3 cross(const Vec3& a, const Vec3& b) {
    return {
        a.y * b.z - a.z * b.y,
        a.z * b.x - a.x * b.z,
        a.x * b.y - a.y * b.x
    };
}

inline float length(const Vec3& v) {
    return sqrtf(dot(v, v));
}

inline Vec3 normalize(const Vec3& v) {
    float len = length(v);
    if (len < 1e-8f) return {0, 0, 0};
    float inv = 1.0f / len;
    return {v.x * inv, v.y * inv, v.z * inv};
}

// ---- Mat4 (column-major) ----
//
// Layout: m[col*4 + row]
//
//   | m[0]  m[4]  m[8]   m[12] |
//   | m[1]  m[5]  m[9]   m[13] |
//   | m[2]  m[6]  m[10]  m[14] |
//   | m[3]  m[7]  m[11]  m[15] |

struct Mat4 {
    float m[16];

    static Mat4 identity() {
        Mat4 r = {};
        r.m[0] = r.m[5] = r.m[10] = r.m[15] = 1.0f;
        return r;
    }

    // Element access: (row, col)
    float& at(int row, int col) { return m[col * 4 + row]; }
    float at(int row, int col) const { return m[col * 4 + row]; }
};

inline Mat4 operator*(const Mat4& a, const Mat4& b) {
    Mat4 r = {};
    for (int col = 0; col < 4; col++) {
        for (int row = 0; row < 4; row++) {
            float sum = 0.0f;
            for (int k = 0; k < 4; k++) {
                sum += a.m[k * 4 + row] * b.m[col * 4 + k];
            }
            r.m[col * 4 + row] = sum;
        }
    }
    return r;
}

// ---- Transforms ----

inline Mat4 mat4Translate(const Vec3& t) {
    Mat4 r = Mat4::identity();
    r.m[12] = t.x;
    r.m[13] = t.y;
    r.m[14] = t.z;
    return r;
}

inline Mat4 mat4RotateX(float angleRad) {
    float c = cosf(angleRad);
    float s = sinf(angleRad);
    Mat4 r = Mat4::identity();
    r.m[5]  =  c;  r.m[9]  = -s;
    r.m[6]  =  s;  r.m[10] =  c;
    return r;
}

inline Mat4 mat4RotateY(float angleRad) {
    float c = cosf(angleRad);
    float s = sinf(angleRad);
    Mat4 r = Mat4::identity();
    r.m[0]  =  c;  r.m[8]  =  s;
    r.m[2]  = -s;  r.m[10] =  c;
    return r;
}

inline Mat4 mat4RotateZ(float angleRad) {
    float c = cosf(angleRad);
    float s = sinf(angleRad);
    Mat4 r = Mat4::identity();
    r.m[0] =  c;  r.m[4] = -s;
    r.m[1] =  s;  r.m[5] =  c;
    return r;
}

// Vulkan perspective: Y flipped, reversed-Z [1, 0] (near=1, far=0)
inline Mat4 mat4Perspective(float fovRad, float aspect, float zNear, float zFar) {
    float f = 1.0f / tanf(fovRad * 0.5f);
    Mat4 r = {};
    r.m[0]  = f / aspect;
    r.m[5]  = -f;                            // Y flip for Vulkan
    r.m[10] = zNear / (zFar - zNear);       // reversed-Z: near→1, far→0
    r.m[11] = -1.0f;                         // perspective divide
    r.m[14] = (zFar * zNear) / (zFar - zNear);
    return r;
}

// Vulkan orthographic: reversed-Z [1, 0], right-handed eye space
// Maps: x [left,right]→[-1,1], y [bottom,top]→[-1,1], z [-near,-far]→[1,0]
inline Mat4 mat4Ortho(float left, float right, float bottom, float top,
                      float nearVal, float farVal) {
    Mat4 r = {};
    r.m[0]  =  2.0f / (right - left);
    r.m[5]  =  2.0f / (top - bottom);
    r.m[10] =  1.0f / (farVal - nearVal);
    r.m[12] = -(right + left) / (right - left);
    r.m[13] = -(top + bottom) / (top - bottom);
    r.m[14] =  farVal / (farVal - nearVal);
    r.m[15] =  1.0f;
    return r;
}

// General 4x4 inverse (cofactor expansion with 2x2 sub-determinants)
inline Mat4 mat4Inverse(const Mat4& mat) {
    const float* m = mat.m;
    // Column-major: m[col*4+row], so a(row,col) = m[col*4+row]
    float a00 = m[0],  a10 = m[1],  a20 = m[2],  a30 = m[3];
    float a01 = m[4],  a11 = m[5],  a21 = m[6],  a31 = m[7];
    float a02 = m[8],  a12 = m[9],  a22 = m[10], a32 = m[11];
    float a03 = m[12], a13 = m[13], a23 = m[14], a33 = m[15];

    float b00 = a00*a11 - a01*a10;
    float b01 = a00*a12 - a02*a10;
    float b02 = a00*a13 - a03*a10;
    float b03 = a01*a12 - a02*a11;
    float b04 = a01*a13 - a03*a11;
    float b05 = a02*a13 - a03*a12;
    float b06 = a20*a31 - a21*a30;
    float b07 = a20*a32 - a22*a30;
    float b08 = a20*a33 - a23*a30;
    float b09 = a21*a32 - a22*a31;
    float b10 = a21*a33 - a23*a31;
    float b11 = a22*a33 - a23*a32;

    float det = b00*b11 - b01*b10 + b02*b09 + b03*b08 - b04*b07 + b05*b06;
    if (fabsf(det) < 1e-10f) return Mat4::identity();
    float invDet = 1.0f / det;

    Mat4 r;
    r.m[0]  = ( a11*b11 - a12*b10 + a13*b09) * invDet;
    r.m[1]  = (-a10*b11 + a12*b08 - a13*b07) * invDet;
    r.m[2]  = ( a10*b10 - a11*b08 + a13*b06) * invDet;
    r.m[3]  = (-a10*b09 + a11*b07 - a12*b06) * invDet;
    r.m[4]  = (-a01*b11 + a02*b10 - a03*b09) * invDet;
    r.m[5]  = ( a00*b11 - a02*b08 + a03*b07) * invDet;
    r.m[6]  = (-a00*b10 + a01*b08 - a03*b06) * invDet;
    r.m[7]  = ( a00*b09 - a01*b07 + a02*b06) * invDet;
    r.m[8]  = ( a31*b05 - a32*b04 + a33*b03) * invDet;
    r.m[9]  = (-a30*b05 + a32*b02 - a33*b01) * invDet;
    r.m[10] = ( a30*b04 - a31*b02 + a33*b00) * invDet;
    r.m[11] = (-a30*b03 + a31*b01 - a32*b00) * invDet;
    r.m[12] = (-a21*b05 + a22*b04 - a23*b03) * invDet;
    r.m[13] = ( a20*b05 - a22*b02 + a23*b01) * invDet;
    r.m[14] = (-a20*b04 + a21*b02 - a23*b00) * invDet;
    r.m[15] = ( a20*b03 - a21*b01 + a22*b00) * invDet;
    return r;
}

// Right-handed lookAt
inline Mat4 mat4LookAt(const Vec3& eye, const Vec3& center, const Vec3& up) {
    Vec3 f = normalize(center - eye);    // forward
    Vec3 s = normalize(cross(f, up));    // right
    Vec3 u = cross(s, f);               // true up

    Mat4 r = {};
    r.m[0]  =  s.x;  r.m[4]  =  s.y;  r.m[8]  =  s.z;  r.m[12] = -dot(s, eye);
    r.m[1]  =  u.x;  r.m[5]  =  u.y;  r.m[9]  =  u.z;  r.m[13] = -dot(u, eye);
    r.m[2]  = -f.x;  r.m[6]  = -f.y;  r.m[10] = -f.z;  r.m[14] =  dot(f, eye);
    r.m[3]  =  0.0f; r.m[7]  =  0.0f; r.m[11] =  0.0f; r.m[15] =  1.0f;
    return r;
}
