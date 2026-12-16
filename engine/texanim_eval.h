#pragma once
// [TEXANIM] general texture animation (TextureAnim block / llSetTextureAnim), lane D 2026-10-01.
// Normative text: memory/_LANED_TEXANIM_SPEC_2026-10-01.md, section "Evaluation". Pure POD math,
// class FREE: no engine state, no locks. The census oracle (tools/texanim/texanim_expected.py) is an
// independent transcription of that text, not of this file.
#include <cstdint>
#include <cstring>
#include <cmath>

namespace texanim {

enum : uint8_t { ON=0x01, LOOP=0x02, REVERSE=0x04, PING_PONG=0x08, SMOOTH=0x10, ROTATE=0x20, SCALE=0x40 };

struct Block {
    uint8_t mode=0; int8_t face=-1; uint8_t sizeX=0, sizeY=0;
    float start=0, length=0, rate=0;
};

// Exactly 16 wire bytes, little-endian floats. Rejects other sizes and non-finite floats.
inline bool decode(const uint8_t* b, uint32_t n, Block& out) {
    if (!b || n != 16) return false;
    out.mode = b[0]; out.face = (int8_t)b[1]; out.sizeX = b[2]; out.sizeY = b[3];
    std::memcpy(&out.start, b + 4, 4); std::memcpy(&out.length, b + 8, 4); std::memcpy(&out.rate, b + 12, 4);
    return std::isfinite(out.start) && std::isfinite(out.length) && std::isfinite(out.rate);
}

enum class Kind : uint8_t { Frame, Rotate, Scale };
inline Kind kind(const Block& a) { return (a.mode & ROTATE) ? Kind::Rotate : (a.mode & SCALE) ? Kind::Scale : Kind::Frame; }

// Settled by our own reference measurement (tools/portal1056/CLOCK.md, retained-phase fit RMS 0.087 rad vs
// reset-on-update 0.32/0.63): smooth ROTATE keeps its accumulated phase across parameter changes, and without
// LOOP/PING_PONG it keeps moving past `length`. Every other class restarts on a byte change (spec rule).
inline bool retainsPhase(const Block& a) { return (a.mode & ROTATE) && (a.mode & SMOOTH); }
inline bool unbounded(const Block& a) { return retainsPhase(a) && !(a.mode & (LOOP | PING_PONG)); }

// Restart rule: a full object update resends the same block (moves, param edits), so only a BYTE change of the
// 16-byte block for the same object restarts the clock; a smooth ROTATE change carries its travelled distance.
enum class Reapply : uint8_t { Resend, Restart, Carry };
inline Reapply reapply(const uint8_t oldBytes[16], const Block& old, const uint8_t newBytes[16], const Block& nw) {
    if (std::memcmp(oldBytes, newBytes, 16) == 0) return Reapply::Resend;
    return (retainsPhase(old) && retainsPhase(nw)) ? Reapply::Carry : Reapply::Restart;
}

inline uint32_t gridX(const Block& a) { return a.sizeX ? a.sizeX : 1u; }
inline uint32_t gridY(const Block& a) { return a.sizeY ? a.sizeY : 1u; }
inline bool includesFace(const Block& a, uint32_t face) { return a.face == -1 || (a.face >= 0 && uint32_t(a.face) == face); }

inline double wrap(double x, double L) { return x - L * std::floor(x / L); }
inline double tri(double x, double L) { const double p = wrap(x, 2.0 * L); return p <= L ? p : 2.0 * L - p; }

// Mode-math switches. Only the spec-backed one ships ON; the runtime reads its opt-out once.
//   lengthDefault [TEXANIM-LEN0]: frame animations, length 0 "is considered to be sizex*sizey if both are above 0,
//                 otherwise 1" (public llSetTextureAnim Summary). Off (OPENGIRL_TEXANIM_LEN0=0) = the old rule
//                 (gridX*gridY with a 0 size counted as 1).
// Two OPEN readings (Envy ruling 2026-12-12: a guess is not an SL value). The public text is silent or calls the
// sizes "ignored", so the shipped math keeps the pre-item-67 behaviour. Not env-reachable; only the selftests and
// texanim-props set them, so a capture (a recorded scene with such objects, or a tool-party measurement) can flip
// them on evidence:
//   lengthDefaultRotScale (D1): the same length-0 rule for ROTATE / SCALE. Off = length 0 holds still.
//   stepped               (D2): ROTATE / SCALE without SMOOTH move in whole steps of one unit (radian / repeat);
//                 the text gives SMOOTH as what "causes smooth transitions" but no step. Off = continuous.
struct Opts { bool lengthDefault = true; bool lengthDefaultRotScale = false; bool stepped = false; };

// Span L: frame animations count frames; rotate/scale use length (radians / repeats). See Opts for length 0.
inline double span(const Block& a, const Opts& o = Opts{}) {
    if (a.length == 0 && (kind(a) == Kind::Frame ? o.lengthDefault : o.lengthDefaultRotScale))
        return (a.sizeX > 0 && a.sizeY > 0) ? double(a.sizeX) * double(a.sizeY) : 1.0;
    if (kind(a) == Kind::Frame) return a.length > 0 ? double(a.length) : double(gridX(a)) * double(gridY(a));
    return double(a.length);
}

// Position u along the span from the signed travelled distance d (= integral of rate dt).
inline double position(const Block& a, double d, const Opts& o = Opts{}) {
    if (unbounded(a)) return (a.mode & REVERSE) ? -d : d;
    const double L = span(a, o);
    if (!(L > 0)) return 0.0;
    const bool rev = ((a.mode & REVERSE) != 0) != (d < 0);
    const double s = std::fabs(d);
    double q;
    if (a.mode & LOOP) q = (a.mode & PING_PONG) ? tri(s, L) : wrap(s, L);
    else if (a.mode & PING_PONG) q = s <= 2.0 * L ? tri(s, L) : 0.0;
    else q = s < L ? s : L;
    return rev ? L - q : q;
}

struct Value {
    Kind kind=Kind::Frame;
    double col=0, row=0;   // Frame: column in [0,nx) (continuous when SMOOTH), row in [0,ny), counted from the top-left
    double scalar=0;       // Rotate: radians in [0,2pi). Scale: repeats.
};

inline Value evaluate(const Block& a, double d, const Opts& o = Opts{}) {
    Value v; v.kind = kind(a);
    double u = position(a, d, o);
    if (v.kind != Kind::Frame && o.stepped && !(a.mode & SMOOTH)) u = std::floor(u);
    if (v.kind == Kind::Rotate) { v.scalar = wrap(double(a.start) + u, 6.283185307179586); return v; }
    if (v.kind == Kind::Scale) { v.scalar = double(a.start) + u; return v; }
    const double nx = gridX(a), ny = gridY(a);
    if (a.mode & SMOOTH) {
        const double f = double(a.start) + u;
        v.col = wrap(f, nx);
        v.row = wrap(std::floor(f / nx), ny);
    } else {
        const double L = span(a, o);
        double k = std::floor(u);
        const double kmax = std::ceil(L) - 1.0;
        if (k > kmax) k = kmax;
        if (k < 0) k = 0;
        const double cell = wrap(std::floor(double(a.start)) + k, nx * ny);
        v.row = std::floor(cell / nx);
        v.col = cell - nx * v.row;
    }
    return v;
}

// Material-space UV transform (draw_builder convention: offset[0]=offsetS, offset[1]=-offsetT, shader
// uv' = rotate(uv-0.5)*scale + 0.5 + offset, V down).
struct UV { float offset[2]={0,0}, scale[2]={1,1}, rotation=0; };

inline bool identityUV(const UV& t) {
    return t.offset[0] == 0 && t.offset[1] == 0 && t.scale[0] == 1 && t.scale[1] == 1 && t.rotation == 0;
}

// The animation overrides only the components it drives. Frame: scale and offset select the cell, rotation is kept.
// A non-identity KHR transform (PBR) composes the cell inside it, using the measured atlas convention
// (texture_atlas_material.h) with a continuous column/row.
inline UV apply(const Block& a, const Value& v, const UV& orig, bool khr) {
    UV out = orig;
    if (v.kind == Kind::Rotate) { out.rotation = float(v.scalar); return out; }
    if (v.kind == Kind::Scale) { out.scale[0] = out.scale[1] = float(v.scalar); return out; }
    const double nx = gridX(a), ny = gridY(a);
    if (khr && !identityUV(orig) && std::isfinite(orig.rotation) && orig.scale[0] > 0 && orig.scale[1] > 0) {
        const double sx = orig.scale[0], sy = orig.scale[1];
        const double cr = std::cos(double(orig.rotation)), sr = std::sin(double(orig.rotation));
        const double bx = (1.0 - 1.0 / nx) * 0.5, by = (1.0 - 1.0 / ny) * 0.5;
        const double x = v.col / nx, y = (ny - 1.0 - v.row) / ny;
        out.scale[0] = float(sx / nx); out.scale[1] = float(sy / ny);
        out.offset[0] = float(orig.offset[0] + cr * sx * (x - bx) - sr * sy * (y + by));
        out.offset[1] = float(orig.offset[1] - sr * sx * (x + bx) + cr * sy * (by - y));
        return out;
    }
    // Public llSetTextureAnim caveats: "Repeats are ignored if sizex and sizey are not 0"; "With either of the sizes
    // set to 0, SMOOTH scrolling will use the prim's texture repeats". Offsets are always the animation's.
    if (a.sizeX != 0 && a.sizeY != 0) { out.scale[0] = float(1.0 / nx); out.scale[1] = float(1.0 / ny); }
    out.offset[0] = float((v.col + 0.5) / nx - 0.5);
    out.offset[1] = float((v.row + 0.5) / ny - 0.5);
    return out;
}

} // namespace texanim
