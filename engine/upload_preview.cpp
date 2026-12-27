// Picture maker for the mesh upload window. The contract is in upload_preview.h.
//
// How a picture is made:
//   1. every index is checked, every vertex goes to "studio space": the camera's side is X, its forward is Y, up is Z.
//      Lights, figure and background stand still in the studio, the model turns in it.
//   2. 48 lamps (a soft key light, a dome, a rim light, light from the floor) each get a small depth map of the model,
//      which gives soft shadows and dark corners.
//   3. triangles are sorted into tiles; each tile finds the nearest triangle for 4 samples per pixel.
//   4. each pixel is shaded once per triangle it shows.

#include "upload_preview.h"

#include <emmintrin.h>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <cstddef>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <memory>
#include <mutex>
#include <new>
#include <thread>
#include <vector>

static_assert(sizeof(UploadPreviewPart) == 152 && offsetof(UploadPreviewPart, material) == 144, "layout is shared with Haskell");
static_assert(sizeof(UploadPreviewMaterial) == 64 && offsetof(UploadPreviewMaterial, alphaMode) == 56, "layout is shared with Haskell");
static_assert(sizeof(UploadPreviewView) == 88 && offsetof(UploadPreviewView, width) == 64, "layout is shared with Haskell");

// In stb_image_impl.cpp: a PNG or JPEG that a stranger may have made. free() what comes back.
unsigned char* stbi_load_rgba_untrusted(const unsigned char* bytes, int len, int width, int height, double seconds, const volatile int32_t* cancel);

namespace {

constexpr uint32_t kNone = 0xFFFFFFFFu;
constexpr int kTile = 32;                          // cells per tile side; a cell holds 4 samples
constexpr int kMaxSide = 8192;                     // of the picture made here
constexpr int kMaxPicture = 16384;                 // of a material's picture
constexpr int64_t kMostRead = int64_t(1) << 24;    // pixels of a PNG or JPEG that we read, 4096 x 4096
constexpr int64_t kMostReadBytes = int64_t(1) << 27; // of its file: so many pixels with 8 bytes each, not packed at all
constexpr int64_t kMaxTotal = int64_t(1) << 26;    // vertices or triangles in one picture
constexpr size_t kMostPieces = size_t(1) << 20;    // see-through layers of one tile, 1024 on every cell; nobody sees more
constexpr double kFar = 1.0e6;                     // metres; positions farther out count as broken
constexpr float kBroken = -1.0f;                   // marks a vertex that must not be used

struct V3 { float x, y, z; };
inline V3 operator+(V3 a, V3 b) { return {a.x + b.x, a.y + b.y, a.z + b.z}; }
inline V3 operator-(V3 a, V3 b) { return {a.x - b.x, a.y - b.y, a.z - b.z}; }
inline V3 operator*(V3 a, float s) { return {a.x * s, a.y * s, a.z * s}; }
inline float dot(V3 a, V3 b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
inline V3 cross(V3 a, V3 b) { return {a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x}; }
inline float length(V3 a) { return std::sqrt(dot(a, a)); }
inline V3 unit(V3 a) { float l = length(a); return l > 1e-20f ? a * (1.0f / l) : V3{0, 0, 1}; }

// Written so that a NaN comes out as lo.
inline float clampf(float v, float lo, float hi) { return v > lo ? (v < hi ? v : hi) : lo; }
inline float smoothRamp(float lo, float hi, float v) {
    float t = clampf((v - lo) / (hi - lo), 0.0f, 1.0f);
    return t * t * (3.0f - 2.0f * t);
}

// ---------------------------------------------------------------------------------------------- threads

class Team {
public:
    explicit Team(int n) {
        for (int i = 1; i < n; ++i) {
            try { m_workers.emplace_back([this, i] { loop(i); }); } catch (...) { break; }
        }
    }
    ~Team() {
        { std::lock_guard<std::mutex> g(m_mutex); m_stop = true; ++m_turn; }
        m_start.notify_all();
        for (auto& w : m_workers) w.join();
    }
    int size() const { return int(m_workers.size()) + 1; }
    bool failed() const { return m_failed.load(); }

    // Runs f(thread number) once on every thread and waits.
    template <class F> void all(F&& f) {
        using Fn = typename std::remove_reference<F>::type;
        call(+[](void* p, int i) { (*static_cast<Fn*>(p))(i); }, const_cast<void*>(static_cast<const void*>(&f)));
    }
    // Hands out [0, count) in pieces; f(begin, end, thread number).
    template <class F> void pieces(int64_t count, int64_t grain, F&& f) {
        if (count <= 0) return;
        std::atomic<int64_t> next{0};
        auto work = [&](int t) {
            for (;;) {
                int64_t a = next.fetch_add(grain);
                if (a >= count) return;
                f(a, std::min(count, a + grain), t);
            }
        };
        if (count <= grain) work(0); else all(work);
    }

private:
    using Raw = void (*)(void*, int);
    void call(Raw fn, void* ctx) {
        if (m_workers.empty()) { guarded(fn, ctx, 0); return; }
        { std::lock_guard<std::mutex> g(m_mutex); m_fn = fn; m_ctx = ctx; m_left = int(m_workers.size()); ++m_turn; }
        m_start.notify_all();
        guarded(fn, ctx, 0);
        std::unique_lock<std::mutex> g(m_mutex);
        m_done.wait(g, [&] { return m_left == 0; });
    }
    void guarded(Raw fn, void* ctx, int i) { try { fn(ctx, i); } catch (...) { m_failed = true; } }
    void loop(int i) {
        uint64_t seen = 0;
        for (;;) {
            Raw fn; void* ctx;
            {
                std::unique_lock<std::mutex> g(m_mutex);
                m_start.wait(g, [&] { return m_turn != seen; });
                seen = m_turn;
                if (m_stop) return;
                fn = m_fn; ctx = m_ctx;
            }
            guarded(fn, ctx, i);
            bool last;
            { std::lock_guard<std::mutex> g(m_mutex); last = --m_left == 0; }
            if (last) m_done.notify_one();
        }
    }
    std::vector<std::thread> m_workers;
    std::mutex m_mutex;
    std::condition_variable m_start, m_done;
    Raw m_fn = nullptr;
    void* m_ctx = nullptr;
    int m_left = 0;
    uint64_t m_turn = 0;
    bool m_stop = false;
    std::atomic<bool> m_failed{false};
};

// ---------------------------------------------------------------------------------------------- colour

struct Tables {
    float linear[256];
    float shown[4097];   // linear 0..1 -> 0..255 as shown on a screen
    Tables() {
        for (int i = 0; i < 256; ++i) {
            float s = i / 255.0f;
            linear[i] = s <= 0.04045f ? s / 12.92f : std::pow((s + 0.055f) / 1.055f, 2.4f);
        }
        for (int i = 0; i <= 4096; ++i) {
            float l = i / 4096.0f;
            shown[i] = 255.0f * (l <= 0.0031308f ? l * 12.92f : 1.055f * std::pow(l, 1.0f / 2.4f) - 0.055f);
        }
    }
};
const Tables& tables() { static const Tables t; return t; }

inline float toScreen(const Tables& t, float l) {
    float x = clampf(l, 0.0f, 1.0f) * 4096.0f;
    int i = std::min(int(x), 4095);
    return t.shown[i] + (t.shown[i + 1] - t.shown[i]) * (x - i);
}

// Film-like shoulder on the brightest channel, so colours keep their hue; very bright light drifts to white.
inline V3 film(V3 c) {
    float m = std::max(c.x, std::max(c.y, c.z));
    if (!(m > 1e-6f)) return {0, 0, 0};
    float y = m <= 0.55f ? m : 0.55f + 0.45f * (1.0f - std::exp(-(m - 0.55f) / 0.45f));
    float w = 1.0f - 1.0f / (1.0f + 0.22f * std::max(0.0f, m - 0.8f));
    float s = y / m;
    return {c.x * s + (y - c.x * s) * w, c.y * s + (y - c.y * s) * w, c.z * s + (y - c.z * s) * w};
}

// ---------------------------------------------------------------------------------------------- pictures

struct Level { const uint8_t* p; int w, h; };

struct Picture {
    const uint8_t* source = nullptr;
    int w = 0, h = 0;
    bool useAlpha = false;
    std::vector<Level> levels;
    std::unique_ptr<uint8_t[]> store;
};

inline uint8_t fromLinear(const Tables& t, float l) { return uint8_t(toScreen(t, l) + 0.5f); }

// Every level is the average of 2 x 2 pixels of the one above, in linear light.
void makeLevels(Picture& pic, Team& team) {
    const Tables& t = tables();
    size_t bytes = 0;
    int w = pic.w, h = pic.h;
    pic.levels.push_back({pic.source, w, h});
    while (w > 1 || h > 1) { w = std::max(1, w / 2); h = std::max(1, h / 2); bytes += size_t(w) * h * 4; }
    if (bytes == 0) return;
    pic.store.reset(new uint8_t[bytes]);
    uint8_t* out = pic.store.get();
    w = pic.w; h = pic.h;
    while (w > 1 || h > 1) {
        const Level from = pic.levels.back();
        int nw = std::max(1, w / 2), nh = std::max(1, h / 2);
        team.pieces(nh, std::max<int64_t>(8, 32768 / nw), [&](int64_t y0, int64_t y1, int) {
            for (int64_t y = y0; y < y1; ++y) {
                const uint8_t* r0 = from.p + size_t(std::min<int64_t>(2 * y, from.h - 1)) * from.w * 4;
                const uint8_t* r1 = from.p + size_t(std::min<int64_t>(2 * y + 1, from.h - 1)) * from.w * 4;
                uint8_t* o = out + size_t(y) * nw * 4;
                for (int x = 0; x < nw; ++x, o += 4) {
                    int xa = std::min(2 * x, from.w - 1) * 4, xb = std::min(2 * x + 1, from.w - 1) * 4;
                    const uint8_t* q[4] = {r0 + xa, r0 + xb, r1 + xa, r1 + xb};
                    int alpha = q[0][3] + q[1][3] + q[2][3] + q[3][3];
                    bool weigh = pic.useAlpha && alpha > 0 && alpha < 1020;
                    for (int c = 0; c < 3; ++c) {
                        float s = 0;
                        if (weigh) {
                            for (int k = 0; k < 4; ++k) s += t.linear[q[k][c]] * q[k][3];
                            s /= float(alpha);
                        } else {
                            s = 0.25f * (t.linear[q[0][c]] + t.linear[q[1][c]] + t.linear[q[2][c]] + t.linear[q[3][c]]);
                        }
                        o[c] = fromLinear(t, s);
                    }
                    o[3] = uint8_t((alpha + 2) / 4);
                }
            }
        });
        pic.levels.push_back({out, nw, nh});
        out += size_t(nw) * nh * 4;
        w = nw; h = nh;
    }
}

// One bilinear look, repeating in both directions. u, v are already in 0..1 with v counted from the top row.
inline void lookLevel(const Tables& t, const Level& l, float u, float v, float out[4]) {
    float x = u * l.w - 0.5f, y = v * l.h - 0.5f;
    int x0 = int(std::floor(x)), y0 = int(std::floor(y));
    float fx = x - x0, fy = y - y0;
    int x1 = x0 + 1, y1 = y0 + 1;
    x0 = x0 < 0 ? l.w - 1 : std::min(x0, l.w - 1);
    y0 = y0 < 0 ? l.h - 1 : std::min(y0, l.h - 1);
    x1 = x1 >= l.w ? 0 : x1;
    y1 = y1 >= l.h ? 0 : y1;
    const uint8_t* a = l.p + (size_t(y0) * l.w + x0) * 4;
    const uint8_t* b = l.p + (size_t(y0) * l.w + x1) * 4;
    const uint8_t* c = l.p + (size_t(y1) * l.w + x0) * 4;
    const uint8_t* d = l.p + (size_t(y1) * l.w + x1) * 4;
    float wa = (1 - fx) * (1 - fy), wb = fx * (1 - fy), wc = (1 - fx) * fy, wd = fx * fy;
    for (int i = 0; i < 3; ++i) out[i] = wa * t.linear[a[i]] + wb * t.linear[b[i]] + wc * t.linear[c[i]] + wd * t.linear[d[i]];
    out[3] = (wa * a[3] + wb * b[3] + wc * c[3] + wd * d[3]) * (1.0f / 255.0f);
}

inline float repeat01(float u) {
    if (!(std::fabs(u) < 1.0e6f)) return 0.0f;
    u -= std::floor(u);
    return u < 1.0f ? u : 0.0f;
}

// size = how many pixels of the full picture one screen pixel spans.
void lookPicture(const Picture& pic, float u, float v, float size, float out[4]) {
    const Tables& t = tables();
    u = repeat01(u);
    v = repeat01(1.0f - v);
    float lod = size > 1.0f ? std::log2(size) : 0.0f;
    float top = float(pic.levels.size() - 1);
    lod = clampf(lod, 0.0f, top);
    int l0 = int(lod);
    float f = lod - l0;
    lookLevel(t, pic.levels[l0], u, v, out);
    if (f > 0.02f && l0 + 1 < int(pic.levels.size())) {
        float b[4];
        lookLevel(t, pic.levels[l0 + 1], u, v, b);
        for (int i = 0; i < 4; ++i) out[i] += (b[i] - out[i]) * f;
    }
}

// ---------------------------------------------------------------------------------------------- the studio

enum { kKeyLamps = 12, kDomeLamps = 24, kRimLamps = 4, kFloorLamps = 8, kLamps = kKeyLamps + kDomeLamps + kRimLamps + kFloorLamps };
static_assert(kLamps % 4 == 0 && kKeyLamps % 4 == 0, "lamps are handled four at a time");

const V3 kKeyDir = unit({-0.58f, -0.62f, 0.72f});
const V3 kKeyTint = {1.0f, 0.965f, 0.915f};
const V3 kSkyTint = {0.95f, 0.98f, 1.03f};

struct Lamps {
    alignas(16) float dx[kLamps], dy[kLamps], dz[kLamps];   // toward the lamp
    alignas(16) float r[kLamps], g[kLamps], b[kLamps];
    V3 u[kLamps], v[kLamps];                                // axes across the lamp's depth map
    float floorLight = 0;                                   // what an open floor receives

    void put(int i, V3 d, V3 tint, float power) {
        d = unit(d);
        dx[i] = d.x; dy[i] = d.y; dz[i] = d.z;
        r[i] = tint.x * power; g[i] = tint.y * power; b[i] = tint.z * power;
        u[i] = unit(cross(std::fabs(d.z) < 0.95f ? V3{0, 0, 1} : V3{1, 0, 0}, d));
        v[i] = cross(d, u[i]);
    }
    Lamps() {
        const float golden = 2.39996323f;
        int n = 0;
        V3 ku = unit(cross(V3{0, 0, 1}, kKeyDir)), kv = cross(kKeyDir, ku);
        for (int i = 0; i < kKeyLamps; ++i) {
            float rad = 0.30f * std::sqrt((i + 0.5f) / kKeyLamps), a = golden * i;
            put(n++, kKeyDir + ku * (rad * std::cos(a)) + kv * (rad * std::sin(a)), kKeyTint, 0.92f / kKeyLamps);
        }
        float open = 0;
        V3 dome[kDomeLamps]; float power[kDomeLamps];
        for (int i = 0; i < kDomeLamps; ++i) {
            float z = 1.0f - 0.95f * (i + 0.5f) / kDomeLamps, s = std::sqrt(1 - z * z), a = golden * i;
            dome[i] = {s * std::cos(a), s * std::sin(a), z};
            power[i] = 0.55f + 0.45f * z - 0.18f * dome[i].x - 0.16f * dome[i].y;
            open += power[i] * z;
        }
        for (int i = 0; i < kDomeLamps; ++i) put(n++, dome[i], kSkyTint, 0.46f * power[i] / open);
        V3 rim = unit({0.62f, 0.66f, 0.50f});
        for (int i = 0; i < kRimLamps; ++i) {
            float a = 1.5707963f * i + 0.4f;
            put(n++, rim + V3{0.16f * std::cos(a), 0.0f, 0.22f * std::sin(a)}, V3{0.92f, 0.97f, 1.06f}, 0.42f / kRimLamps);
        }
        for (int i = 0; i < kFloorLamps; ++i) {
            float z = -(0.12f + 0.84f * (i + 0.5f) / kFloorLamps), s = std::sqrt(1 - z * z), a = golden * i;
            put(n++, {s * std::cos(a), s * std::sin(a), z}, V3{1.0f, 0.99f, 0.97f}, 0.17f / (0.54f * kFloorLamps));
        }
        for (int i = 0; i < kLamps; ++i) if (dz[i] > 0) floorLight += dz[i] * g[i];
    }
};
const Lamps& lamps() { static const Lamps l; return l; }

// A bright rectangle as seen along r, its rim softened by roughness.
inline float panel(V3 r, V3 dir, V3 across, V3 up, float halfW, float halfH, float soft) {
    float c = dot(r, dir);
    if (c <= 0.02f) return 0.0f;
    float x = std::fabs(dot(r, across)) / c, y = std::fabs(dot(r, up)) / c;
    return smoothRamp(halfW + soft, halfW - soft, x) * smoothRamp(halfH + soft, halfH - soft, y) * smoothRamp(0.02f, 0.2f, c);
}

struct StudioAxes {
    V3 keyU, keyV, stripDir, stripU, stripV, backDir, backU, backV, topDir, topU, topV;
    static void axes(V3 d, V3& u, V3& v) { u = unit(cross(std::fabs(d.z) < 0.95f ? V3{0, 0, 1} : V3{1, 0, 0}, d)); v = cross(d, u); }
    StudioAxes() {
        axes(kKeyDir, keyU, keyV);
        stripDir = unit({0.95f, -0.18f, 0.28f}); axes(stripDir, stripU, stripV);
        backDir = unit({-0.72f, 0.66f, 0.30f}); axes(backDir, backU, backV);
        topDir = unit({0.12f, 0.18f, 1.0f}); axes(topDir, topU, topV);
    }
};
const StudioAxes& studioAxes() { static const StudioAxes a; return a; }

// What a mirror sees along r: a dim room, a dark floor, a big soft panel, two light strips and a ceiling panel.
void studio(V3 r, float rough, float& key, float& rest) {
    const StudioAxes& a = studioAxes();
    float soft = 0.05f + 0.95f * rough;
    float spread = 1.0f / (1.0f + 2.2f * rough * rough);
    key = 5.2f * spread * panel(r, kKeyDir, a.keyU, a.keyV, 0.46f, 0.36f, soft);
    float up = r.z;
    float wall = 0.30f + 0.36f * smoothRamp(-0.1f, 1.0f, up) + 0.10f * smoothRamp(0.2f, 1.0f, r.y) + 0.16f * smoothRamp(0.1f, -0.9f, r.y);
    float floorGlow = 0.20f - 0.13f * smoothRamp(0.0f, -0.9f, up);
    rest = floorGlow + (wall - floorGlow) * smoothRamp(-0.04f - 0.6f * rough, 0.04f + 0.6f * rough, up);
    rest += 3.0f * spread * panel(r, a.stripDir, a.stripU, a.stripV, 0.13f, 0.95f, soft * 0.8f);
    rest += 1.6f * spread * panel(r, a.backDir, a.backU, a.backV, 0.11f, 0.8f, soft * 0.8f);
    rest += 0.9f * spread * panel(r, a.topDir, a.topU, a.topV, 0.75f, 0.42f, soft);
}

// ---------------------------------------------------------------------------------------------- depth maps of the lamps

struct MapSet {
    int size = 0;
    float texel = 0;                       // metres
    std::unique_ptr<float[]> store;        // kLamps maps, size * size each
    alignas(16) float ux[kLamps], uy[kLamps], uz[kLamps], uo[kLamps];
    alignas(16) float vx[kLamps], vy[kLamps], vz[kLamps], vo[kLamps];

    const float* map(int lamp) const { return store.get() + size_t(lamp) * size * size; }
    float* map(int lamp) { return store.get() + size_t(lamp) * size * size; }

    void aim(int side, V3 lo, V3 hi) {
        const Lamps& L = lamps();
        size = side;
        store.reset(new float[size_t(kLamps) * side * side]);
        float widest = 0;
        for (int i = 0; i < kLamps; ++i) {
            float u0 = 1e30f, u1 = -1e30f, v0 = 1e30f, v1 = -1e30f;
            for (int c = 0; c < 8; ++c) {
                V3 p{c & 1 ? hi.x : lo.x, c & 2 ? hi.y : lo.y, c & 4 ? hi.z : lo.z};
                float pu = dot(p, L.u[i]), pv = dot(p, L.v[i]);
                u0 = std::min(u0, pu); u1 = std::max(u1, pu); v0 = std::min(v0, pv); v1 = std::max(v1, pv);
            }
            float room = float(side - 7);      // the outermost map pixels stay empty: points outside look there
            float su = room / std::max(u1 - u0, 1e-4f), sv = room / std::max(v1 - v0, 1e-4f);
            ux[i] = L.u[i].x * su; uy[i] = L.u[i].y * su; uz[i] = L.u[i].z * su; uo[i] = 3.0f - u0 * su;
            vx[i] = L.v[i].x * sv; vy[i] = L.v[i].y * sv; vz[i] = L.v[i].z * sv; vo[i] = 3.0f - v0 * sv;
            widest = std::max(widest, std::max(1.0f / su, 1.0f / sv));
        }
        texel = widest;
    }
    void clear(int lamp) { std::fill(map(lamp), map(lamp) + size_t(size) * size, -1e30f); }

    // Small triangles are covered by their corners alone.
    void corners(int lamp, const float* px, const float* py, const float* pz, const float* ok, int64_t n) {
        const Lamps& L = lamps();
        float* m = map(lamp);
        const float ax = ux[lamp], ay = uy[lamp], az = uz[lamp], ao = uo[lamp];
        const float bx = vx[lamp], by = vy[lamp], bz = vz[lamp], bo = vo[lamp];
        const float dx = L.dx[lamp], dy = L.dy[lamp], dz = L.dz[lamp];
        const float top = float(size - 1);
        for (int64_t i = 0; i < n; ++i) {
            if (ok[i] == kBroken) continue;
            float u = clampf(ax * px[i] + ay * py[i] + az * pz[i] + ao, 0.0f, top);
            float v = clampf(bx * px[i] + by * py[i] + bz * pz[i] + bo, 0.0f, top);
            float d = dx * px[i] + dy * py[i] + dz * pz[i];
            float& t = m[int(v) * size + int(u)];
            if (d > t) t = d;
        }
    }

    void triangle(int lamp, V3 a, V3 b, V3 c) {
        const Lamps& L = lamps();
        const V3 q[3] = {a, b, c};
        float u[3], v[3], d[3];
        for (int k = 0; k < 3; ++k) {
            u[k] = ux[lamp] * q[k].x + uy[lamp] * q[k].y + uz[lamp] * q[k].z + uo[lamp];
            v[k] = vx[lamp] * q[k].x + vy[lamp] * q[k].y + vz[lamp] * q[k].z + vo[lamp];
            d[k] = L.dx[lamp] * q[k].x + L.dy[lamp] * q[k].y + L.dz[lamp] * q[k].z;
        }
        float area = (u[1] - u[0]) * (v[2] - v[0]) - (u[2] - u[0]) * (v[1] - v[0]);
        if (!(std::fabs(area) > 1e-9f)) return;
        float gx = ((d[1] - d[0]) * (v[2] - v[0]) - (d[2] - d[0]) * (v[1] - v[0])) / area;
        float gy = ((d[2] - d[0]) * (u[1] - u[0]) - (d[1] - d[0]) * (u[2] - u[0])) / area;
        float dLo = std::min(d[0], std::min(d[1], d[2])), dHi = std::max(d[0], std::max(d[1], d[2]));
        float vLo = std::min(v[0], std::min(v[1], v[2])), vHi = std::max(v[0], std::max(v[1], v[2]));
        int y0 = std::max(0, int(std::ceil(vLo - 0.5f))), y1 = std::min(size - 1, int(std::floor(vHi - 0.5f)));
        float* m = map(lamp);
        for (int y = y0; y <= y1; ++y) {
            float yc = y + 0.5f, xl = 1e30f, xr = -1e30f;
            for (int k = 0; k < 3; ++k) {
                int n = k == 2 ? 0 : k + 1;
                if ((v[k] <= yc) == (v[n] <= yc)) continue;
                float x = u[k] + (yc - v[k]) * (u[n] - u[k]) / (v[n] - v[k]);
                xl = std::min(xl, x); xr = std::max(xr, x);
            }
            int x0 = std::max(0, int(std::ceil(clampf(xl, -1.0f, 1e6f) - 0.5f)));
            int x1 = std::min(size - 1, int(std::floor(clampf(xr, -1.0f, 1e6f) - 0.5f)));
            float* row = m + size_t(y) * size;
            float base = d[0] + gy * (yc - v[0]) + gx * (0.5f - u[0]);
            for (int x = x0; x <= x1; ++x) {
                float z = clampf(base + gx * x, dLo, dHi);
                if (z > row[x]) row[x] = z;
            }
        }
    }

    // How much of lamps i..i+3 reaches p (1 = all). Only lamps in the mask are looked up.
    __m128 see(int i, int mask, V3 p, float lift) const {
        __m128 x = _mm_set1_ps(p.x), y = _mm_set1_ps(p.y), z = _mm_set1_ps(p.z);
        const Lamps& L = lamps();
        __m128 lim = _mm_set1_ps(float(size - 2) - 0.01f), zero = _mm_setzero_ps(), half = _mm_set1_ps(0.5f);
        __m128 u = _mm_add_ps(_mm_add_ps(_mm_mul_ps(x, _mm_load_ps(ux + i)), _mm_mul_ps(y, _mm_load_ps(uy + i))),
                              _mm_add_ps(_mm_mul_ps(z, _mm_load_ps(uz + i)), _mm_load_ps(uo + i)));
        __m128 v = _mm_add_ps(_mm_add_ps(_mm_mul_ps(x, _mm_load_ps(vx + i)), _mm_mul_ps(y, _mm_load_ps(vy + i))),
                              _mm_add_ps(_mm_mul_ps(z, _mm_load_ps(vz + i)), _mm_load_ps(vo + i)));
        __m128 d = _mm_add_ps(_mm_add_ps(_mm_mul_ps(x, _mm_load_ps(L.dx + i)), _mm_mul_ps(y, _mm_load_ps(L.dy + i))),
                              _mm_add_ps(_mm_mul_ps(z, _mm_load_ps(L.dz + i)), _mm_set1_ps(lift)));
        u = _mm_sub_ps(u, half);
        v = _mm_sub_ps(v, half);
        // outside its map nothing stands before a lamp; a NaN counts as outside
        const int near = _mm_movemask_ps(_mm_and_ps(_mm_and_ps(_mm_cmpgt_ps(u, zero), _mm_cmplt_ps(u, lim)), _mm_and_ps(_mm_cmpgt_ps(v, zero), _mm_cmplt_ps(v, lim))));
        if (!(near & mask)) return _mm_set1_ps(1.0f);
        u = _mm_max_ps(_mm_min_ps(u, lim), zero);
        v = _mm_max_ps(_mm_min_ps(v, lim), zero);
        __m128i iu = _mm_cvttps_epi32(u), iv = _mm_cvttps_epi32(v);
        alignas(16) float fu[4], fv[4], dd[4], out[4];
        alignas(16) int ku[4], kv[4];
        _mm_store_ps(fu, _mm_sub_ps(u, _mm_cvtepi32_ps(iu)));
        _mm_store_ps(fv, _mm_sub_ps(v, _mm_cvtepi32_ps(iv)));
        _mm_store_ps(dd, d);
        _mm_store_si128(reinterpret_cast<__m128i*>(ku), iu);
        _mm_store_si128(reinterpret_cast<__m128i*>(kv), iv);
        const __m128 one = _mm_set1_ps(1.0f), steep = _mm_set1_ps(1.0f / (0.9f * texel));
        for (int k = 0; k < 4; ++k) {
            if (!(near & mask & (1 << k))) { out[k] = 1; continue; }
            const float* t = map(i + k) + size_t(kv[k]) * size + ku[k];
            __m128 q = _mm_loadh_pi(_mm_loadl_pi(zero, reinterpret_cast<const __m64*>(t)), reinterpret_cast<const __m64*>(t + size));
            __m128 lit = _mm_add_ps(_mm_mul_ps(_mm_sub_ps(_mm_set1_ps(dd[k]), q), steep), one);
            lit = _mm_max_ps(_mm_min_ps(lit, one), zero);
            float a = fu[k], b = fv[k];
            __m128 w = _mm_mul_ps(lit, _mm_set_ps(a * b, (1 - a) * b, a * (1 - b), (1 - a) * (1 - b)));
            w = _mm_add_ps(w, _mm_movehl_ps(w, w));
            w = _mm_add_ss(w, _mm_shuffle_ps(w, w, 1));
            out[k] = _mm_cvtss_f32(w);
        }
        return _mm_load_ps(out);
    }
};

// ---------------------------------------------------------------------------------------------- the scale figure

// A 1.9 m artist's mannequin around the joints of the Second Life skeleton, arms hanging. Here x is its front, y its
// left, z up. Shapes are distances to simple solids, melted into each other; the surface is walked once into triangles.
inline float egg(V3 p, V3 c, V3 r) {
    V3 q{(p.x - c.x) / r.x, (p.y - c.y) / r.y, (p.z - c.z) / r.z};
    float k = length(q);
    if (k < 1e-3f) return -std::min(r.x, std::min(r.y, r.z));
    V3 g{q.x / r.x, q.y / r.y, q.z / r.z};
    return k * (k - 1.0f) / length(g);
}
inline float limb(V3 p, V3 a, V3 b, float ra, float rb) {
    V3 ab = b - a, ap = p - a;
    float t = clampf(dot(ap, ab) / dot(ab, ab), 0.0f, 1.0f);
    return length(ap - ab * t) - (ra + (rb - ra) * t);
}
inline float melt(float a, float b, float k) {
    float h = std::max(k - std::fabs(a - b), 0.0f) / k;
    return std::min(a, b) - h * h * k * 0.25f;
}

float figureDistance(V3 p) {
    const V3 q{p.x, std::fabs(p.y), p.z};
    // joints: neck 1.607, head 1.683, shoulder (-.036, .164, 1.522), hip (.034, .127, 1.026), knee (.033, .081, .535),
    // ankle (.004, .082, .067), foot (.116, .082, .006); upper arm .248, lower arm .205
    float head = melt(egg(p, {-0.010f, 0, 1.786f}, {0.096f, 0.076f, 0.114f}), egg(p, {0.018f, 0, 1.722f}, {0.062f, 0.052f, 0.066f}), 0.06f);
    float neck = limb(p, {-0.030f, 0, 1.56f}, {-0.014f, 0, 1.70f}, 0.054f, 0.046f);
    float d = melt(head, neck, 0.02f);
    float trunk = egg(p, {-0.012f, 0, 1.420f}, {0.108f, 0.150f, 0.165f});
    trunk = melt(trunk, limb(q, {-0.030f, 0, 1.505f}, {-0.036f, 0.135f, 1.510f}, 0.060f, 0.050f), 0.06f);
    trunk = melt(trunk, egg(p, {-0.004f, 0, 1.225f}, {0.082f, 0.116f, 0.170f}), 0.08f);
    trunk = melt(trunk, egg(p, {0.000f, 0, 1.050f}, {0.102f, 0.152f, 0.100f}), 0.06f);
    d = melt(d, trunk, 0.03f);
    const V3 hip{0.016f, 0.088f, 0.985f}, knee{0.030f, 0.086f, 0.535f}, ankle{0.004f, 0.086f, 0.085f};
    float leg = limb(q, hip, knee, 0.082f, 0.050f);
    leg = melt(leg, egg(q, knee, {0.052f, 0.049f, 0.058f}), 0.012f);
    leg = melt(leg, limb(q, knee, ankle, 0.046f, 0.032f), 0.012f);
    leg = melt(leg, egg(q, {-0.006f, 0.088f, 0.400f}, {0.054f, 0.049f, 0.125f}), 0.04f);
    float foot = melt(limb(q, {-0.030f, 0.086f, 0.036f}, {0.150f, 0.098f, 0.018f}, 0.036f, 0.026f), egg(q, ankle, {0.038f, 0.034f, 0.042f}), 0.03f);
    foot = std::max(foot, 0.002f - q.z);
    leg = melt(leg, foot, 0.015f);
    d = melt(d, leg, 0.022f);
    const V3 shoulder{-0.036f, 0.172f, 1.508f}, elbow{-0.046f, 0.222f, 1.268f}, wrist{-0.006f, 0.244f, 1.072f};
    float arm = egg(q, shoulder, {0.056f, 0.052f, 0.058f});
    arm = melt(arm, limb(q, shoulder, elbow, 0.045f, 0.034f), 0.014f);
    arm = melt(arm, egg(q, elbow, {0.036f, 0.035f, 0.038f}), 0.010f);
    arm = melt(arm, limb(q, elbow, wrist, 0.034f, 0.023f), 0.010f);
    arm = melt(arm, egg(q, {0.010f, 0.249f, 0.985f}, {0.036f, 0.019f, 0.088f}), 0.018f);
    return melt(d, arm, 0.014f);
}

struct Figure {
    std::vector<float> pos, nrm;           // facing the viewer: studio axes, feet on z = 0
    std::vector<uint32_t> idx;
    V3 lo{1e9f, 1e9f, 1e9f}, hi{-1e9f, -1e9f, -1e9f};
    MapSet maps;

    explicit Figure(Team& team) {
        const float h = 0.015f;
        const V3 o{-0.165f, -0.33f, -0.02f};
        const int nx = 24, ny = 44, nz = 131;
        auto at = [&](int x, int y, int z) { return (size_t(z) * (ny + 1) + y) * (nx + 1) + x; };
        std::vector<float> f(at(nx, ny, nz) + 1);
        team.pieces(nz + 1, 4, [&](int64_t a, int64_t b, int) {
            for (int z = int(a); z < int(b); ++z) for (int y = 0; y <= ny; ++y) for (int x = 0; x <= nx; ++x)
                f[at(x, y, z)] = figureDistance(o + V3{x * h, y * h, z * h});
        });
        std::vector<uint32_t> cell(f.size(), kNone);
        std::vector<V3> p;
        // one corner per grid cell the surface passes through, then pulled onto the surface
        for (int z = 0; z < nz; ++z) for (int y = 0; y < ny; ++y) for (int x = 0; x < nx; ++x) {
            V3 sum{0, 0, 0}; int n = 0;
            for (int e = 0; e < 12; ++e) {
                int axis = e / 4, a = e & 1, b = (e >> 1) & 1;
                int c0[3] = {x, y, z}, c1[3];
                c0[(axis + 1) % 3] += a; c0[(axis + 2) % 3] += b;
                std::copy(c0, c0 + 3, c1); c1[axis] += 1;
                float f0 = f[at(c0[0], c0[1], c0[2])], f1 = f[at(c1[0], c1[1], c1[2])];
                if ((f0 < 0) == (f1 < 0)) continue;
                float t = f0 / (f0 - f1);
                float q[3] = {float(c0[0]), float(c0[1]), float(c0[2])};
                q[axis] += t;
                sum = sum + V3{q[0], q[1], q[2]}; ++n;
            }
            if (!n) continue;
            cell[at(x, y, z)] = uint32_t(p.size());
            p.push_back(o + sum * (h / n));
        }
        auto slope = [](V3 q) {
            const float e = 0.0015f;
            return V3{figureDistance({q.x + e, q.y, q.z}) - figureDistance({q.x - e, q.y, q.z}),
                      figureDistance({q.x, q.y + e, q.z}) - figureDistance({q.x, q.y - e, q.z}),
                      figureDistance({q.x, q.y, q.z + e}) - figureDistance({q.x, q.y, q.z - e})} * (0.5f / e);
        };
        pos.resize(p.size() * 3); nrm.resize(p.size() * 3);
        team.pieces(int64_t(p.size()), 256, [&](int64_t a, int64_t b, int) { for (int64_t i = a; i < b; ++i) {
            V3& q = p[size_t(i)];
            for (int k = 0; k < 3; ++k) {
                V3 g = slope(q);
                q = q - g * (clampf(figureDistance(q), -0.01f, 0.01f) / std::max(dot(g, g), 0.25f));
            }
            V3 n = unit(slope(q));
            float* to = &pos[size_t(i) * 3]; float* tn = &nrm[size_t(i) * 3];
            to[0] = q.y; to[1] = -q.x; to[2] = q.z;
            tn[0] = n.y; tn[1] = -n.x; tn[2] = n.z;
        } });
        for (size_t i = 0; i < pos.size(); i += 3) {
            lo = {std::min(lo.x, pos[i]), std::min(lo.y, pos[i + 1]), std::min(lo.z, pos[i + 2])};
            hi = {std::max(hi.x, pos[i]), std::max(hi.y, pos[i + 1]), std::max(hi.z, pos[i + 2])};
        }
        for (int z = 1; z < nz; ++z) for (int y = 1; y < ny; ++y) for (int x = 1; x < nx; ++x) {
            float f0 = f[at(x, y, z)];
            for (int axis = 0; axis < 3; ++axis) {
                int s[3] = {axis == 0, axis == 1, axis == 2};
                float f1 = f[at(x + s[0], y + s[1], z + s[2])];
                if ((f0 < 0) == (f1 < 0)) continue;
                int u[3] = {axis == 1, axis == 2, axis == 0}, v[3] = {axis == 2, axis == 0, axis == 1};
                uint32_t a = cell[at(x, y, z)], b = cell[at(x - u[0], y - u[1], z - u[2])];
                uint32_t c = cell[at(x - u[0] - v[0], y - u[1] - v[1], z - u[2] - v[2])], d = cell[at(x - v[0], y - v[1], z - v[2])];
                if (a == kNone || b == kNone || c == kNone || d == kNone) continue;
                if (f0 < 0) idx.insert(idx.end(), {a, c, b, a, d, c});
                else idx.insert(idx.end(), {a, b, c, a, c, d});
            }
        }
        maps.aim(176, lo, hi);
        std::vector<float> x, y, z, ok(p.size(), 1.0f);
        for (size_t i = 0; i < p.size(); ++i) { x.push_back(pos[3 * i]); y.push_back(pos[3 * i + 1]); z.push_back(pos[3 * i + 2]); }
        team.pieces(kLamps, 1, [&](int64_t first, int64_t last, int) { for (int l = int(first); l < int(last); ++l) {
            maps.clear(l);
            maps.corners(l, x.data(), y.data(), z.data(), ok.data(), int64_t(p.size()));
            for (size_t t = 0; t < idx.size(); t += 3) {
                auto q = [&](uint32_t i) { return V3{x[i], y[i], z[i]}; };
                maps.triangle(l, q(idx[t]), q(idx[t + 1]), q(idx[t + 2]));
            }
        } });
    }
};
// The first call needs a team; later calls get the finished figure.
const Figure& figure(Team* team = nullptr) {
    static std::unique_ptr<const Figure> made;
    static std::once_flag once;
    if (team) std::call_once(once, [&] { made.reset(new Figure(*team)); });
    return *made;
}

// ---------------------------------------------------------------------------------------------- the scene

struct Look {
    V3 base{0.62f, 0.62f, 0.62f};
    float alpha = 1;
    V3 glow{0, 0, 0};
    float metal = 0, rough = 0.6f, cutoff = 0.5f;
    int mode = 0;
    bool twoSided = false;
    bool tinted = false;   // an overlay with a colour of its own
    const Picture* picture = nullptr;
};

struct Surface {
    const float* nrm;
    const float* uv;
    const uint32_t* idx;
    const float* pos;
    int64_t vertexCount, triCount;
    uint32_t firstVertex, firstTri;
    double place[12];      // part space -> studio space
    float turn[9];         // for normals
    bool mirrored;
    bool overlay;
    bool isFigure;
    Look look;
};

struct Camera {
    float ey, ez, c, s, focal, cx, cy, nearest;
    V3 eye() const { return {0, ey, ez}; }
    V3 ray(float x, float y) const {   // one metre deep
        float a = (x - cx) / focal, b = (cy - y) / focal;
        return {a, c + s * b, c * b - s};
    }
};

struct Buffer {
    std::unique_ptr<float[]> p;
    void make(size_t n) { p.reset(new float[n ? n : 1]); }
    float* get() const { return p.get(); }
};

struct Scene {
    int flags = 0, width = 0, height = 0;
    int cell = 1;                          // pixels per cell side: 1 = four samples per pixel, 2 = one
    int cellsX = 0, cellsY = 0, tilesX = 0, tilesY = 0;
    double yawC = 1, yawS = 0, target[3] = {0, 0, 0};
    Camera cam{};
    std::vector<Surface> surfaces;
    std::vector<std::unique_ptr<Picture>> pictures;
    uint32_t vertices = 0, triangles = 0;
    Buffer x, y, z;                        // studio position
    Buffer sx, sy, iw;                     // pixel position and 1 / depth; 0 = behind the eye, kBroken = unusable
    Buffer heat;
    V3 lo{0, 0, 0}, hi{0, 0, 0};           // the model in the studio
    float floorZ = 0;
    V3 figureAt{0, 0, 0};
    bool hasFigure = false, hasModel = false;
    MapSet maps;
    float shadowBox[4] = {0, 0, 0, 0};     // where on the floor the model's shadow can fall
    std::vector<int> surfaceStart;
    const volatile int32_t* cancel = nullptr;
    bool stopped() const { return cancel && *cancel != 0; }
};

inline V3 studioPoint(const Scene& S, uint32_t v) { return {S.x.get()[v], S.y.get()[v], S.z.get()[v]}; }

int surfaceOf(const Scene& S, uint32_t tri, int hint) {
    const auto& v = S.surfaces;
    if (hint >= 0 && tri >= v[hint].firstTri && tri - v[hint].firstTri < uint64_t(v[hint].triCount)) return hint;
    int lo = 0, hi = int(v.size()) - 1;
    while (lo < hi) {
        int mid = (lo + hi + 1) / 2;
        if (v[mid].firstTri <= tri) lo = mid; else hi = mid - 1;
    }
    return lo;
}

void setTurn(Surface& s) {
    const double* m = s.place;
    double c[9] = {m[5] * m[10] - m[6] * m[9], m[6] * m[8] - m[4] * m[10], m[4] * m[9] - m[5] * m[8],
                   m[2] * m[9] - m[1] * m[10], m[0] * m[10] - m[2] * m[8], m[1] * m[8] - m[0] * m[9],
                   m[1] * m[6] - m[2] * m[5], m[2] * m[4] - m[0] * m[6], m[0] * m[5] - m[1] * m[4]};
    double det = m[0] * c[0] + m[1] * c[1] + m[2] * c[2];
    double big = 0;
    for (double v : c) big = std::max(big, std::fabs(v));
    double k = big > 0 ? (det < 0 ? -1.0 : 1.0) / big : 0;
    for (int i = 0; i < 9; ++i) s.turn[i] = float(c[i] * k);
    s.mirrored = det < 0;
}

// ---------------------------------------------------------------------------------------------- triangles in a tile

// Three edge functions and 1 / depth as planes over the tile, four samples at a time.
struct TileTri {
    float a[3], b[3], c[3], bias[3];
    float zx, zy, z0, zLo, zHi;
    int x0, x1, y0, y1;                    // cells, inside the tile
};

// The two triangles that share an edge compute it from the same end, so no sample is lost or taken twice.
inline void edgePlane(float ax, float ay, float bx, float by, float ox, float oy, float sign, float& A, float& B, float& C, float& bias) {
    if (!(ax < bx || (ax == bx && ay < by))) { std::swap(ax, bx); std::swap(ay, by); sign = -sign; }
    float ea = ay - by, eb = bx - ax;
    A = sign * ea; B = sign * eb;
    C = sign * (ea * (ox - ax) + eb * (oy - ay));
    bias = sign > 0 ? -1e-30f : 0.0f;
}

// Edge functions for triangles that reach behind the eye: from positions times depth, no clipping needed.
struct Behind { double e[3][3]; double w; bool front; };
bool behindPlanes(const Scene& S, const uint32_t v[3], Behind& out) {
    double h[3][3];
    for (int k = 0; k < 3; ++k) {
        V3 p = studioPoint(S, v[k]);
        double Y = double(p.y) - S.cam.ey, Z = double(p.z) - S.cam.ez;
        double up = Y * S.cam.s + Z * S.cam.c, deep = Y * S.cam.c - Z * S.cam.s;
        h[k][0] = S.cam.focal * double(p.x) + S.cam.cx * deep;
        h[k][1] = -S.cam.focal * up + S.cam.cy * deep;
        h[k][2] = deep;
    }
    for (int k = 0; k < 3; ++k) {
        const double* a = h[(k + 1) % 3];
        const double* b = h[(k + 2) % 3];
        out.e[k][0] = a[1] * b[2] - a[2] * b[1];
        out.e[k][1] = a[2] * b[0] - a[0] * b[2];
        out.e[k][2] = a[0] * b[1] - a[1] * b[0];
    }
    double det = h[0][0] * out.e[0][0] + h[0][1] * out.e[0][1] + h[0][2] * out.e[0][2];
    if (!(std::fabs(det) > 1e-12) || !std::isfinite(det)) return false;
    out.front = det < 0;
    double s = det > 0 ? 1.0 : -1.0;
    for (auto& e : out.e) for (double& q : e) q *= s;
    out.w = 1.0 / std::fabs(det);
    return true;
}

// The pixel box of the part of a triangle that is in front of the eye.
bool behindBox(const Scene& S, const uint32_t v[3], float box[4]) {
    box[0] = box[2] = 1e30f; box[1] = box[3] = -1e30f;
    auto add = [&](V3 p) {
        float Y = p.y - S.cam.ey, Z = p.z - S.cam.ez;
        float deep = Y * S.cam.c - Z * S.cam.s, up = Y * S.cam.s + Z * S.cam.c;
        deep = std::max(deep, S.cam.nearest * 0.5f);
        float x = S.cam.cx + S.cam.focal * p.x / deep, y = S.cam.cy - S.cam.focal * up / deep;
        box[0] = std::min(box[0], x); box[1] = std::max(box[1], x); box[2] = std::min(box[2], y); box[3] = std::max(box[3], y);
    };
    auto depthOf = [&](V3 p) { return (p.y - S.cam.ey) * S.cam.c - (p.z - S.cam.ez) * S.cam.s; };
    bool any = false;
    for (int k = 0; k < 3; ++k) {
        V3 a = studioPoint(S, v[k]), b = studioPoint(S, v[(k + 1) % 3]);
        float da = depthOf(a) - S.cam.nearest, db = depthOf(b) - S.cam.nearest;
        if (da >= 0) { add(a); any = true; }
        if ((da >= 0) != (db >= 0)) add(a + (b - a) * (da / (da - db)));
    }
    return any;
}

bool setupTile(const Scene& S, const uint32_t v[3], int tileX, int tileY, TileTri& t) {
    const float* sx = S.sx.get(); const float* sy = S.sy.get(); const float* iw = S.iw.get();
    const float ox = float(tileX * kTile * S.cell), oy = float(tileY * kTile * S.cell);
    float box[4];
    if (iw[v[0]] > 0 && iw[v[1]] > 0 && iw[v[2]] > 0) {
        float x0 = sx[v[0]], y0 = sy[v[0]], x1 = sx[v[1]], y1 = sy[v[1]], x2 = sx[v[2]], y2 = sy[v[2]];
        float area = (x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0);
        if (!(std::fabs(area) > 1e-12f)) return false;
        float s = area > 0 ? 1.0f : -1.0f;
        edgePlane(x1, y1, x2, y2, ox, oy, s, t.a[0], t.b[0], t.c[0], t.bias[0]);
        edgePlane(x2, y2, x0, y0, ox, oy, s, t.a[1], t.b[1], t.c[1], t.bias[1]);
        edgePlane(x0, y0, x1, y1, ox, oy, s, t.a[2], t.b[2], t.c[2], t.bias[2]);
        float w0 = iw[v[0]], d1 = (iw[v[1]] - w0) / std::fabs(area), d2 = (iw[v[2]] - w0) / std::fabs(area);
        t.zx = t.a[1] * d1 + t.a[2] * d2; t.zy = t.b[1] * d1 + t.b[2] * d2; t.z0 = w0 + t.c[1] * d1 + t.c[2] * d2;
        t.zLo = std::min(w0, std::min(iw[v[1]], iw[v[2]])); t.zHi = std::max(w0, std::max(iw[v[1]], iw[v[2]]));
        box[0] = std::min(x0, std::min(x1, x2)); box[1] = std::max(x0, std::max(x1, x2));
        box[2] = std::min(y0, std::min(y1, y2)); box[3] = std::max(y0, std::max(y1, y2));
    } else {
        Behind q;
        if (!behindPlanes(S, v, q) || !behindBox(S, v, box)) return false;
        double zx = 0, zy = 0, z0 = 0;
        for (int k = 0; k < 3; ++k) {
            double c = q.e[k][0] * ox + q.e[k][1] * oy + q.e[k][2];
            t.a[k] = float(q.e[k][0]); t.b[k] = float(q.e[k][1]); t.c[k] = float(c); t.bias[k] = 0;
            zx += q.e[k][0]; zy += q.e[k][1]; z0 += c;
        }
        t.zx = float(zx * q.w); t.zy = float(zy * q.w); t.z0 = float(z0 * q.w);
        t.zLo = -1e30f; t.zHi = 1e30f;
    }
    const float inv = 1.0f / S.cell;
    t.x0 = std::max(0, int(std::floor(clampf((box[0] - ox) * inv - 1.0f, -2.0f, 1e6f))));
    t.x1 = std::min(kTile - 1, int(std::floor(clampf((box[1] - ox) * inv, -2.0f, 1e6f))));
    t.y0 = std::max(0, int(std::floor(clampf((box[2] - oy) * inv - 1.0f, -2.0f, 1e6f))));
    t.y1 = std::min(kTile - 1, int(std::floor(clampf((box[3] - oy) * inv, -2.0f, 1e6f))));
    if (t.x0 > t.x1 || t.y0 > t.y1) return false;
    const float side = float(kTile * S.cell);
    for (int k = 0; k < 3; ++k)
        if (std::max(0.0f, t.a[k] * side) + std::max(0.0f, t.b[k] * side) + t.c[k] < 0) return false;
    return true;
}

// ---------------------------------------------------------------------------------------------- shading

// Everything about one triangle that its pixels share.
struct Shown {
    uint32_t tri = kNone;
    int surface = -1;
    uint32_t v[3];                         // vertices of the scene
    uint32_t i[3];                         // vertices of the part
    bool back = false;
    double ox = 0, oy = 0;
    float ex[3], ey[3], ec[3];             // weight of each corner as a plane over the picture
    float grad[3];                         // turns a weight into pixels from the opposite edge
    float thin = 0;                        // smallest height in pixels
    V3 flat{0, 0, 1};
    V3 p[3];
};

bool openTriangle(const Scene& S, uint32_t tri, Shown& c) {
    if (c.tri == tri) return true;
    c.surface = surfaceOf(S, tri, c.surface);
    const Surface& s = S.surfaces[c.surface];
    const uint32_t* q = s.idx + size_t(tri - s.firstTri) * 3;
    for (int k = 0; k < 3; ++k) { c.i[k] = q[k]; c.v[k] = q[k] + s.firstVertex; c.p[k] = studioPoint(S, c.v[k]); }
    const float* sx = S.sx.get(); const float* sy = S.sy.get(); const float* iw = S.iw.get();
    bool front;
    if (iw[c.v[0]] > 0 && iw[c.v[1]] > 0 && iw[c.v[2]] > 0) {
        double x0 = sx[c.v[0]], y0 = sy[c.v[0]];
        double d1x = sx[c.v[1]] - x0, d1y = sy[c.v[1]] - y0, d2x = sx[c.v[2]] - x0, d2y = sy[c.v[2]] - y0;
        double area = d1x * d2y - d2x * d1y, g = area > 0 ? 1 : -1;
        front = area < 0;
        c.ox = x0; c.oy = y0;
        double a1 = g * d2y, b1 = -g * d2x, a2 = -g * d1y, b2 = g * d1x;
        double w0 = iw[c.v[0]], w1 = iw[c.v[1]], w2 = iw[c.v[2]];
        c.ex[1] = float(a1 * w1); c.ey[1] = float(b1 * w1); c.ec[1] = 0;
        c.ex[2] = float(a2 * w2); c.ey[2] = float(b2 * w2); c.ec[2] = 0;
        c.ex[0] = float(-(a1 + a2) * w0); c.ey[0] = float(-(b1 + b2) * w0); c.ec[0] = float(std::fabs(area) * w0);
    } else {
        Behind b;
        if (!behindPlanes(S, c.v, b)) return false;
        front = b.front;
        c.ox = S.cam.cx; c.oy = S.cam.cy;
        double big = 1e-300;
        for (auto& e : b.e) big = std::max(big, std::fabs(e[0] * c.ox + e[1] * c.oy + e[2]) + std::fabs(e[0]) + std::fabs(e[1]));
        for (int k = 0; k < 3; ++k) {
            c.ex[k] = float(b.e[k][0] / big); c.ey[k] = float(b.e[k][1] / big);
            c.ec[k] = float((b.e[k][0] * c.ox + b.e[k][1] * c.oy + b.e[k][2]) / big);
        }
    }
    c.back = front == s.mirrored;
    c.thin = 1e9f;
    for (int k = 0; k < 3; ++k) {
        float g = std::sqrt(c.ex[k] * c.ex[k] + c.ey[k] * c.ey[k]);
        c.grad[k] = g > 1e-20f ? 1.0f / g : 0.0f;
        const V3& a = c.p[k]; (void)a;
    }
    {   // height over each edge: the weight at the opposite corner times its scale
        for (int k = 0; k < 3; ++k) {
            if (iw[c.v[k]] <= 0) { c.thin = 100.0f; break; }
            float at = c.ex[k] * float(sx[c.v[k]] - c.ox) + c.ey[k] * float(sy[c.v[k]] - c.oy) + c.ec[k];
            c.thin = std::min(c.thin, at * c.grad[k]);
        }
    }
    V3 n = cross(c.p[1] - c.p[0], c.p[2] - c.p[0]);
    if (s.mirrored != c.back) n = n * -1.0f;
    c.flat = unit(n);
    c.tri = tri;
    return true;
}

struct Lit { V3 diffuse; float key, sky; };

Lit gather(const Scene& S, V3 p, V3 n, bool useModel, bool useFigure) {
    const Lamps& L = lamps();
    __m128 r = _mm_setzero_ps(), g = r, b = r, key = r, keyAll = r, sky = r, skyAll = r;
    const __m128 zero = _mm_setzero_ps(), one = _mm_set1_ps(1.0f);
    const MapSet* fm = useFigure ? &figure().maps : nullptr;
    V3 pm = p + n * (1.1f * S.maps.texel);
    V3 pf = fm ? p + n * (1.3f * fm->texel) - S.figureAt : p;
    for (int i = 0; i < kLamps; i += 4) {
        __m128 nd = _mm_add_ps(_mm_add_ps(_mm_mul_ps(_mm_set1_ps(n.x), _mm_load_ps(L.dx + i)), _mm_mul_ps(_mm_set1_ps(n.y), _mm_load_ps(L.dy + i))),
                               _mm_mul_ps(_mm_set1_ps(n.z), _mm_load_ps(L.dz + i)));
        int live = _mm_movemask_ps(_mm_cmpgt_ps(nd, zero));
        if (!live) continue;
        nd = _mm_max_ps(nd, zero);
        __m128 vis = one;
        if (useModel) vis = S.maps.see(i, live, pm, 0.35f * S.maps.texel);
        if (fm) vis = _mm_mul_ps(vis, fm->see(i, live, pf, 0.35f * fm->texel));
        __m128 w = _mm_mul_ps(nd, vis);
        r = _mm_add_ps(r, _mm_mul_ps(w, _mm_load_ps(L.r + i)));
        g = _mm_add_ps(g, _mm_mul_ps(w, _mm_load_ps(L.g + i)));
        b = _mm_add_ps(b, _mm_mul_ps(w, _mm_load_ps(L.b + i)));
        if (i < kKeyLamps) { key = _mm_add_ps(key, w); keyAll = _mm_add_ps(keyAll, nd); }
        else { sky = _mm_add_ps(sky, w); skyAll = _mm_add_ps(skyAll, nd); }
    }
    auto sum = [](__m128 v) { alignas(16) float f[4]; _mm_store_ps(f, v); return f[0] + f[1] + f[2] + f[3]; };
    Lit out;
    out.diffuse = {sum(r), sum(g), sum(b)};
    float ka = sum(keyAll), sa = sum(skyAll);
    out.key = ka > 1e-4f ? sum(key) / ka : 0.0f;
    out.sky = sa > 1e-4f ? sum(sky) / sa : 0.0f;
    return out;
}

V3 heatColour(float t) {
    static const V3 stop[6] = {{0.05f, 0.10f, 0.42f}, {0.03f, 0.36f, 0.55f}, {0.10f, 0.52f, 0.20f}, {0.85f, 0.70f, 0.08f}, {0.90f, 0.28f, 0.03f}, {0.75f, 0.03f, 0.04f}};
    float x = clampf(t, 0.0f, 1.0f) * 5.0f;
    int i = std::min(int(x), 4);
    return stop[i] + (stop[i + 1] - stop[i]) * (x - i);
}

// Light and colour of a triangle at one spot of the picture. out[3] is how solid it is.
bool shade(const Scene& S, Shown& c, uint32_t tri, float x, float y, float out[4]) {
    if (!openTriangle(S, tri, c)) return false;
    const Surface& s = S.surfaces[c.surface];
    const Look& look = s.look;
    const float qx = float(x - c.ox), qy = float(y - c.oy);
    float e[3], sum = 0;
    for (int k = 0; k < 3; ++k) { e[k] = std::max(0.0f, c.ex[k] * qx + c.ey[k] * qy + c.ec[k]); sum += e[k]; }
    if (!(sum > 0)) return false;
    const float inv = 1.0f / sum;
    const float w[3] = {e[0] * inv, e[1] * inv, e[2] * inv};
    const V3 p = c.p[0] * w[0] + c.p[1] * w[1] + c.p[2] * w[2];
    const V3 toEye = unit(S.cam.eye() - p);

    V3 n = c.flat;
    if (s.nrm) {
        const float* a = s.nrm + size_t(c.i[0]) * 3; const float* b = s.nrm + size_t(c.i[1]) * 3; const float* d = s.nrm + size_t(c.i[2]) * 3;
        V3 m{a[0] * w[0] + b[0] * w[1] + d[0] * w[2], a[1] * w[0] + b[1] * w[1] + d[1] * w[2], a[2] * w[0] + b[2] * w[1] + d[2] * w[2]};
        V3 t{s.turn[0] * m.x + s.turn[1] * m.y + s.turn[2] * m.z, s.turn[3] * m.x + s.turn[4] * m.y + s.turn[5] * m.z,
             s.turn[6] * m.x + s.turn[7] * m.y + s.turn[8] * m.z};
        float l = length(t);
        if (l > 1e-12f && l < 1e12f) n = t * ((c.back ? -1.0f : 1.0f) / l);
    }
    float nv = dot(n, toEye);
    if (nv < 0.03f) { n = unit(n + toEye * (0.03f - nv)); nv = 0.03f; }

    float edge = 0;
    if ((S.flags & UPLOAD_PREVIEW_WIRE) || s.overlay) {
        float d = 1e9f;
        for (int k = 0; k < 3; ++k) d = std::min(d, e[k] * c.grad[k]);
        edge = clampf(1.0f - d, 0.0f, 1.0f) * smoothRamp(0.5f, 5.0f, c.thin);
    }
    if (s.overlay) {
        float rim = 1.0f - nv;
        V3 tint = look.tinted ? look.base : V3{0.10f, 0.42f, 0.95f};
        V3 line = look.tinted ? tint + (V3{1, 1, 1} - tint) * 0.65f : V3{0.62f, 0.84f, 1.0f};
        V3 col = tint * (0.55f + 0.5f * n.z * 0.5f + 0.35f * rim);
        col = col + (line - col) * edge;
        out[0] = col.x; out[1] = col.y; out[2] = col.z;
        out[3] = std::max((c.back ? 0.10f : 0.20f) + 0.25f * rim * rim, edge * (c.back ? 0.35f : 0.85f));
        return true;
    }

    V3 base = look.base;
    float alpha = look.alpha;
    if (look.picture && s.uv) {
        const float* a = s.uv + size_t(c.i[0]) * 2; const float* b = s.uv + size_t(c.i[1]) * 2; const float* d = s.uv + size_t(c.i[2]) * 2;
        float u = a[0] * w[0] + b[0] * w[1] + d[0] * w[2], v = a[1] * w[0] + b[1] * w[1] + d[1] * w[2];
        float sxx = c.ex[0] + c.ex[1] + c.ex[2], syy = c.ey[0] + c.ey[1] + c.ey[2];
        float ux = (a[0] * c.ex[0] + b[0] * c.ex[1] + d[0] * c.ex[2] - u * sxx) * inv, uy = (a[0] * c.ey[0] + b[0] * c.ey[1] + d[0] * c.ey[2] - u * syy) * inv;
        float vx = (a[1] * c.ex[0] + b[1] * c.ex[1] + d[1] * c.ex[2] - v * sxx) * inv, vy = (a[1] * c.ey[0] + b[1] * c.ey[1] + d[1] * c.ey[2] - v * syy) * inv;
        const float pw = float(look.picture->w), ph = float(look.picture->h);
        float lx = std::sqrt(ux * ux * pw * pw + vx * vx * ph * ph), ly = std::sqrt(uy * uy * pw * pw + vy * vy * ph * ph);
        float size = 0.5f * (std::max(lx, ly) + std::min(lx, ly));   // between sharp and quiet
        float t[4];
        lookPicture(*look.picture, u, v, clampf(size, 0.0f, 1e6f), t);
        base = {base.x * t[0], base.y * t[1], base.z * t[2]};
        alpha *= t[3];
    }
    if (look.mode != 2) alpha = 1.0f;

    // Second Life draws the front of a face only, so the flag shows every back, two-sided in the file or not
    const bool warn = c.back && ((S.flags & UPLOAD_PREVIEW_INSIDE_OUT) || !look.twoSided);
    float metal = look.metal, rough = look.rough;
    // The page about the triangles is about its dark lines. They have to be seen on black leather and on glass too. So the model is light grey there with
    // a touch of its own colours, nothing shines, and the shade is weak.
    const bool plain = (S.flags & UPLOAD_PREVIEW_WIRE) && !s.isFigure;
    if (plain) {
        base = V3{0.22f, 0.22f, 0.22f} + base * 0.5f;
        metal = 0; rough = 0.8f; alpha = std::max(alpha, 0.35f + 0.65f * edge);
    }
    if (S.flags & UPLOAD_PREVIEW_DENSITY && !s.isFigure) {
        const float* h = S.heat.get();
        base = heatColour(h[c.v[0]] * w[0] + h[c.v[1]] * w[1] + h[c.v[2]] * w[2]);
        metal = 0; rough = 0.8f; alpha = 1;
    }
    Lit l = gather(S, p, n, !s.isFigure || S.hasModel, s.isFigure);
    if (warn) {
        bool stripe = std::fmod(x + y, 12.0f * (S.cell == 1 ? 1.0f : 0.5f)) < 6.0f * (S.cell == 1 ? 1.0f : 0.5f);
        float k = 0.45f + 0.45f * l.diffuse.y;
        V3 col = (stripe ? V3{1.0f, 0.10f, 0.32f} : V3{0.72f, 0.03f, 0.18f}) * k;
        out[0] = col.x; out[1] = col.y; out[2] = col.z; out[3] = 1;
        return true;
    }
    if (plain) l.diffuse = V3{0.45f, 0.45f, 0.45f} + l.diffuse * 0.55f;
    const V3 f0{0.04f + (base.x - 0.04f) * metal, 0.04f + (base.y - 0.04f) * metal, 0.04f + (base.z - 0.04f) * metal};
    const V3 mirror = n * (2.0f * nv) - toEye;
    float glowKey, glowRest;
    studio(mirror, rough, glowKey, glowRest);
    // corners swallow reflections too, more so on rough surfaces
    float shut = clampf(l.sky + (1.0f - rough) * 0.35f * l.sky, 0.0f, 1.0f);
    float keyIn = glowKey * (rough < 0.35f ? 0.35f + 0.65f * l.key : l.key), restIn = glowRest * (0.12f + 0.88f * shut);
    const float fr = std::pow(1.0f - nv, 5.0f), top = 1.0f - rough;
    auto grazing = [&](float f) { return f + (std::max(top, f) - f) * fr; };
    const float dull = 1.0f - metal;
    V3 col;
    col.x = base.x * dull * l.diffuse.x + grazing(f0.x) * (keyIn * kKeyTint.x + restIn * kSkyTint.x) + look.glow.x;
    col.y = base.y * dull * l.diffuse.y + grazing(f0.y) * (keyIn * kKeyTint.y + restIn * kSkyTint.y) + look.glow.y;
    col.z = base.z * dull * l.diffuse.z + grazing(f0.z) * (keyIn * kKeyTint.z + restIn * kSkyTint.z) + look.glow.z;
    if (edge > 0 && !s.isFigure) col = col + (V3{0.02f, 0.025f, 0.035f} - col) * (0.62f * edge);
    col = film(col);
    out[0] = col.x; out[1] = col.y; out[2] = col.z; out[3] = clampf(alpha, 0.0f, 1.0f);
    return true;
}

// A quiet pattern that hides the steps of 8-bit gradients.
inline float grain(int x, int y) {
    float f = 0.06711056f * x + 0.00583715f * y;
    f = 52.9829189f * (f - std::floor(f));
    return f - std::floor(f) - 0.5f;
}

// From far away one sample holds many texels of a picture with holes. Averaged, a leaf that fills less than half of its picture would be a hole as a whole,
// and the tree would stand there bare. So the samples of a pixel get limits there that are spread between 0 and 1: as much of the leaf is seen as it fills.
// Each triangle has another order, so that leaves behind each other do not leave the same holes. On the page Inside out all have the same one: there the
// back of a leaf that is modelled twice would show through the holes of its front.
inline float farLimit(uint32_t tri, int px, int py, int k) {
    const uint32_t h = tri * 2654435769u;
    float shift = grain(px, py) + 0.5f + float((h << 2) >> 8) * (1.0f / 16777216.0f);
    shift -= std::floor(shift);
    return std::max(0.004f, (float((uint32_t(k) + (h >> 30)) & 3u) + shift) * 0.25f);
}

// How far a cut-out material is above its limit at one sample. Below 0 there is a hole.
float cutOver(const Scene& S, Shown& c, uint32_t tri, float x, float y, float limitFar) {
    if (!openTriangle(S, tri, c)) return -1;
    const Surface& s = S.surfaces[c.surface];
    const Look& look = s.look;
    if (!look.picture || !s.uv || look.alpha < look.cutoff) return look.alpha - look.cutoff;
    float qx = float(x - c.ox), qy = float(y - c.oy), e[3], sum = 0;
    for (int k = 0; k < 3; ++k) { e[k] = std::max(0.0f, c.ex[k] * qx + c.ey[k] * qy + c.ec[k]); sum += e[k]; }
    if (!(sum > 0)) return -1;
    const float* a = s.uv + size_t(c.i[0]) * 2; const float* b = s.uv + size_t(c.i[1]) * 2; const float* d = s.uv + size_t(c.i[2]) * 2;
    float inv = 1.0f / sum;
    float u = (a[0] * e[0] + b[0] * e[1] + d[0] * e[2]) * inv, v = (a[1] * e[0] + b[1] * e[1] + d[1] * e[2]) * inv;
    float sxx = c.ex[0] + c.ex[1] + c.ex[2];
    float ux = (a[0] * c.ex[0] + b[0] * c.ex[1] + d[0] * c.ex[2] - u * sxx) * inv, vx = (a[1] * c.ex[0] + b[1] * c.ex[1] + d[1] * c.ex[2] - v * sxx) * inv;
    float size = 0.5f * std::sqrt(ux * ux * look.picture->w * look.picture->w + vx * vx * look.picture->h * look.picture->h);
    float t[4];
    lookPicture(*look.picture, u, v, clampf(size, 0.0f, 1e6f), t);
    return t[3] * look.alpha - (look.cutoff + (limitFar * look.alpha - look.cutoff) * smoothRamp(1.0f, 2.0f, size));
}

// The studio behind the model: a soft gradient and the floor with its grid and shadows.
V3 backdrop(const Scene& S, float x, float y) {
    float v = y / float(S.height), u = x / float(S.width) - 0.5f;
    V3 top{0.0125f, 0.0135f, 0.0190f}, low{0.0340f, 0.0365f, 0.0465f};
    V3 col = top + (low - top) * smoothRamp(-0.05f, 1.05f, v);
    col = col * (1.10f - 0.55f * (u * u + (v - 0.55f) * (v - 0.55f)));
    if (!(S.flags & UPLOAD_PREVIEW_GROUND)) return col;
    V3 d = S.cam.ray(x, y);
    float high = S.cam.ez - S.floorZ;
    if (!(d.z < -1e-4f) || !(high > 0)) return col;
    float t = high / -d.z;
    V3 p{d.x * t, S.cam.ey + d.y * t, S.floorZ};
    V3 mid = (S.lo + S.hi) * 0.5f;
    float half = 0.5f * std::max(S.hi.x - S.lo.x, S.hi.y - S.lo.y);
    if (S.hasFigure) { mid.x = 0.5f * (S.lo.x + S.figureAt.x + 0.3f); half = 0.5f * (S.figureAt.x + 0.3f - S.lo.x); }
    float away = std::sqrt((p.x - mid.x) * (p.x - mid.x) + (p.y - mid.y) * (p.y - mid.y));
    float reach = half + 0.35f * (S.hi.z - S.lo.z);
    float fade = 1.0f - smoothRamp(0.9f * reach + 0.3f, 4.2f * reach + 1.6f, away);
    float open = smoothRamp(0.02f, 0.16f, -d.z);       // no floor near the horizon
    // a pool of light under the model
    col = col * (1.0f + 1.15f * fade * fade * open);
    float light = 1.0f;
    bool inModel = S.hasModel && p.x > S.shadowBox[0] && p.x < S.shadowBox[1] && p.y > S.shadowBox[2] && p.y < S.shadowBox[3];
    bool inFigure = S.hasFigure && std::fabs(p.x - S.figureAt.x) < 1.9f && std::fabs(p.y - S.figureAt.y) < 1.9f;
    if (inModel || inFigure) {
        const Lamps& L = lamps();
        const MapSet* fm = inFigure ? &figure().maps : nullptr;
        __m128 got = _mm_setzero_ps();
        for (int i = 0; i < kKeyLamps + kDomeLamps + kRimLamps; i += 4) {
            __m128 vis = _mm_set1_ps(1.0f);
            if (inModel) vis = S.maps.see(i, 15, p, -0.6f * S.maps.texel);
            if (fm) vis = _mm_mul_ps(vis, fm->see(i, 15, p - S.figureAt, -0.6f * fm->texel));
            got = _mm_add_ps(got, _mm_mul_ps(vis, _mm_mul_ps(_mm_load_ps(L.dz + i), _mm_load_ps(L.g + i))));
        }
        alignas(16) float f[4]; _mm_store_ps(f, got);
        light = clampf((f[0] + f[1] + f[2] + f[3]) / L.floorLight, 0.0f, 1.0f);
        light = 1.0f - (1.0f - light) * open;
    }
    if (fade * open > 0.003f) {
        // the grid lies along the world's axes, so it shows how the model is turned
        float dtdy = -t * (-S.cam.c / S.cam.focal) / d.z;
        V3 ax{t / S.cam.focal, 0, 0};
        V3 ay = V3{0, -S.cam.s / S.cam.focal, 0} * t + V3{d.x, d.y, 0} * dtdy;
        float c = float(S.yawC), s = float(S.yawS);
        float gx = float(S.target[0]) + p.x * c - p.y * s, gy = float(S.target[1]) + p.x * s + p.y * c;
        float dgx = std::sqrt((ax.x * c) * (ax.x * c) + (ay.x * c - ay.y * s) * (ay.x * c - ay.y * s));
        float dgy = std::sqrt((ax.x * s) * (ax.x * s) + (ay.x * s + ay.y * c) * (ay.x * s + ay.y * c));
        float line = 0;
        static const float step[3] = {0.1f, 1.0f, 10.0f}, strong[3] = {0.045f, 0.13f, 0.20f};
        for (int k = 0; k < 3; ++k) {
            for (int a = 0; a < 2; ++a) {
                float pos = a ? gy : gx, per = std::max(a ? dgy : dgx, 1e-9f);
                float gap = step[k] / per;                       // pixels between two lines
                float q = pos / step[k];
                float off = std::fabs(q - std::floor(q + 0.5f)) * gap;
                float on = clampf(1.05f - off, 0.0f, 1.0f) * smoothRamp(5.0f, 22.0f, gap) * strong[k];
                line = std::max(line, on);
            }
        }
        line *= fade * open;
        col = col + (V3{0.62f, 0.68f, 0.78f} - col) * line * (0.35f + 0.65f * light);
    }
    return col * (0.10f + 0.90f * light * light * (1.6f - 0.6f * light));
}

// ---------------------------------------------------------------------------------------------- one tile

struct Piece { uint32_t cell, tri; float z; uint8_t mask, seen; };

struct Bins { std::vector<std::vector<uint32_t>> solid, glass; };

struct TileWork {
    alignas(16) float depth[kTile * kTile * 4];
    alignas(16) uint32_t tri[kTile * kTile * 4];
    std::vector<Piece> pieces;
    Shown cut, seen;
};

const float kSpotX[2][4] = {{0.375f, 0.875f, 0.125f, 0.625f}, {0.5f, 1.5f, 0.5f, 1.5f}};
const float kSpotY[2][4] = {{0.125f, 0.375f, 0.625f, 0.875f}, {0.5f, 0.5f, 1.5f, 1.5f}};

void coverTriangle(const Scene& S, TileWork& T, int tx, int ty, uint32_t tri, const Surface& s, bool glass) {
    const uint32_t* q = s.idx + size_t(tri - s.firstTri) * 3;
    const uint32_t v[3] = {q[0] + s.firstVertex, q[1] + s.firstVertex, q[2] + s.firstVertex};
    TileTri t;
    if (!setupTile(S, v, tx, ty, t)) return;
    const int kind = S.cell == 1 ? 0 : 1;
    const float cell = float(S.cell);
    const __m128 px = _mm_loadu_ps(kSpotX[kind]), py = _mm_loadu_ps(kSpotY[kind]);
    __m128 A[3], bias[3];
    for (int k = 0; k < 3; ++k) { A[k] = _mm_set1_ps(t.a[k]); bias[k] = _mm_set1_ps(t.bias[k]); }
    const __m128 zx = _mm_set1_ps(t.zx), zLo = _mm_set1_ps(t.zLo), zHi = _mm_set1_ps(t.zHi), zNear = _mm_set1_ps(1.0f / S.cam.nearest);
    const __m128i id = _mm_set1_epi32(int(tri));
    const bool cutOut = s.look.mode == 1 && s.look.cutoff > 0, noDepth = (S.flags & UPLOAD_PREVIEW_TEST_NO_DEPTH) != 0;
    // The physics shape of a crate lies exactly on its sides and has to be seen there, so a shape may lie 2 mm behind the model for each metre of distance
    const __m128 nearer = _mm_set1_ps(s.overlay ? 1.002f : 1.0f);
    const float ox = float(tx * kTile * S.cell), oy = float(ty * kTile * S.cell);
    const bool wide = t.x1 - t.x0 > 5;
    for (int cy = t.y0; cy <= t.y1; ++cy) {
        __m128 y = _mm_add_ps(_mm_set1_ps(cy * cell), py);
        __m128 row[3];
        for (int k = 0; k < 3; ++k) row[k] = _mm_add_ps(_mm_mul_ps(_mm_set1_ps(t.b[k]), y), _mm_set1_ps(t.c[k]));
        __m128 zRow = _mm_add_ps(_mm_mul_ps(_mm_set1_ps(t.zy), y), _mm_set1_ps(t.z0));
        int xa = t.x0, xb = t.x1;
        if (wide) {
            float lo = float(xa), hi = float(xb);
            for (int k = 0; k < 3; ++k) {
                float most = std::max(t.b[k] * (cy * cell), t.b[k] * (cy * cell + cell)) + t.c[k];
                if (t.a[k] > 0) lo = std::max(lo, -most / (t.a[k] * cell) - 1.5f);
                else if (t.a[k] < 0) hi = std::min(hi, -most / (t.a[k] * cell) + 0.5f);
            }
            if (!(lo <= hi)) continue;
            xa = std::max(xa, int(lo)); xb = std::min(xb, int(hi) + 1);
        }
        for (int cx = xa; cx <= xb; ++cx) {
            __m128 x = _mm_add_ps(_mm_set1_ps(cx * cell), px);
            __m128 in = _mm_cmpgt_ps(_mm_add_ps(_mm_mul_ps(A[0], x), row[0]), bias[0]);
            in = _mm_and_ps(in, _mm_cmpgt_ps(_mm_add_ps(_mm_mul_ps(A[1], x), row[1]), bias[1]));
            in = _mm_and_ps(in, _mm_cmpgt_ps(_mm_add_ps(_mm_mul_ps(A[2], x), row[2]), bias[2]));
            if (!_mm_movemask_ps(in)) continue;
            __m128 z = _mm_add_ps(_mm_mul_ps(zx, x), zRow);
            z = _mm_min_ps(_mm_max_ps(z, zLo), zHi);
            in = _mm_and_ps(in, _mm_cmple_ps(z, zNear));
            const int at = cy * kTile + cx;
            __m128 old = _mm_load_ps(T.depth + at * 4);
            __m128 won = noDepth ? in : _mm_and_ps(in, _mm_cmpgt_ps(_mm_mul_ps(z, nearer), old));
            int bits = _mm_movemask_ps(won);
            if (glass) {
                int all = _mm_movemask_ps(in);
                if (s.overlay ? all : bits) {
                    alignas(16) float zz[4]; _mm_store_ps(zz, z);
                    float zs = 0; int n = 0;
                    for (int k = 0; k < 4; ++k) if (all & (1 << k)) { zs += zz[k]; ++n; }
                    T.pieces.push_back({uint32_t(at), tri, zs / n, uint8_t(s.overlay ? all : bits), uint8_t(bits)});
                }
                continue;
            }
            if (!bits) continue;
            if (cutOut) {
                for (int k = 0; k < 4; ++k)
                    if (bits & (1 << k))
                        if (cutOver(S, T.cut, tri, ox + cx * cell + kSpotX[kind][k], oy + cy * cell + kSpotY[kind][k], farLimit(S.flags & UPLOAD_PREVIEW_INSIDE_OUT ? 0u : tri, tx * kTile + cx, ty * kTile + cy, k)) < 0)
                            bits &= ~(1 << k);
                if (!bits) continue;
                won = _mm_castsi128_ps(_mm_set_epi32(bits & 8 ? -1 : 0, bits & 4 ? -1 : 0, bits & 2 ? -1 : 0, bits & 1 ? -1 : 0));
            }
            _mm_store_ps(T.depth + at * 4, _mm_or_ps(_mm_and_ps(won, z), _mm_andnot_ps(won, old)));
            __m128i m = _mm_castps_si128(won);
            __m128i* slot = reinterpret_cast<__m128i*>(T.tri + at * 4);
            _mm_store_si128(slot, _mm_or_si128(_mm_and_si128(m, id), _mm_andnot_si128(m, _mm_load_si128(slot))));
        }
    }
}

struct Pixel { float r, g, b, a; };

void storePixel(const Scene& S, uint8_t* rgba, int x, int y, Pixel p) {
    if (x >= S.width || y >= S.height) return;
    const Tables& t = tables();
    uint8_t* o = rgba + (size_t(y) * S.width + x) * 4;
    float n = grain(x, y);
    if (S.flags & UPLOAD_PREVIEW_CUTOUT) {
        float k = p.a > 1e-4f ? 1.0f / p.a : 0.0f;
        p.r *= k; p.g *= k; p.b *= k; n = 0;
    }
    o[0] = uint8_t(clampf(toScreen(t, p.r) + n + 0.5f, 0.0f, 255.0f));
    o[1] = uint8_t(clampf(toScreen(t, p.g) + n + 0.5f, 0.0f, 255.0f));
    o[2] = uint8_t(clampf(toScreen(t, p.b) + n + 0.5f, 0.0f, 255.0f));
    o[3] = S.flags & UPLOAD_PREVIEW_CUTOUT ? uint8_t(clampf(p.a, 0.0f, 1.0f) * 255.0f + 0.5f) : 255;
}

inline void over(Pixel& p, const float c[4], float k) {
    p.r += (c[0] - p.r) * k; p.g += (c[1] - p.g) * k; p.b += (c[2] - p.b) * k; p.a += (1.0f - p.a) * k;
}

void drawTile(const Scene& S, const std::vector<Bins>& bins, TileWork& T, int tx, int ty, uint8_t* rgba) {
    const int tile = ty * S.tilesX + tx;
    std::memset(T.depth, 0, sizeof T.depth);
    std::memset(T.tri, 0xFF, sizeof T.tri);
    T.pieces.clear();
    int hint = 0;
    uint32_t count = 0;
    auto stopNow = [&] { return (++count & 1023) == 0 && S.stopped(); };   // one tile can hold a million triangles
    for (const Bins& b : bins) for (uint32_t tri : b.solid[tile]) {
        if (stopNow()) return;
        hint = surfaceOf(S, tri, hint); coverTriangle(S, T, tx, ty, tri, S.surfaces[hint], false);
    }
    for (const Bins& b : bins) for (uint32_t tri : b.glass[tile]) {
        if (stopNow()) return;
        if (T.pieces.size() > kMostPieces) break;
        hint = surfaceOf(S, tri, hint); coverTriangle(S, T, tx, ty, tri, S.surfaces[hint], true);
    }
    std::sort(T.pieces.begin(), T.pieces.end(), [](const Piece& a, const Piece& b) {
        return a.cell != b.cell ? a.cell < b.cell : a.z != b.z ? a.z < b.z : a.tri < b.tri;
    });
    size_t piece = 0;
    const int kind = S.cell == 1 ? 0 : 1;
    const bool clear = (S.flags & UPLOAD_PREVIEW_CUTOUT) != 0;
    for (int cy = 0; cy < kTile; ++cy) {
        int gy = ty * kTile + cy;
        if (gy >= S.cellsY) break;
        for (int cx = 0; cx < kTile; ++cx) {
            int gx = tx * kTile + cx, at = cy * kTile + cx;
            if (gx >= S.cellsX) break;
            const uint32_t* id = T.tri + at * 4;
            const float x0 = float(gx * S.cell), y0 = float(gy * S.cell);
            size_t end = piece;
            while (end < T.pieces.size() && T.pieces[end].cell == uint32_t(at)) ++end;
            auto colourAt = [&](uint32_t tri, float x, float y) {
                float c[4];
                if (tri != kNone && shade(S, T.seen, tri, x, y, c)) return Pixel{c[0], c[1], c[2], 1.0f};
                if (clear) return Pixel{0, 0, 0, 0};
                V3 b = backdrop(S, x, y);
                return Pixel{b.x, b.y, b.z, 1.0f};
            };
            if (kind == 0) {
                Pixel sum{0, 0, 0, 0}, four[4];
                int done = 0;
                for (int k = 0; k < 4; ++k) {
                    if (done & (1 << k)) continue;
                    float x = 0, y = 0; int n = 0;
                    for (int j = k; j < 4; ++j) if (id[j] == id[k]) { done |= 1 << j; x += kSpotX[0][j]; y += kSpotY[0][j]; ++n; }
                    Pixel c = colourAt(id[k], x0 + x / n, y0 + y / n);
                    for (int j = k; j < 4; ++j) if (id[j] == id[k]) four[j] = c;
                    float w = 0.25f * n;
                    sum.r += c.r * w; sum.g += c.g * w; sum.b += c.b * w; sum.a += c.a * w;
                }
                // A pane consists of two triangles. Where they meet, each covers some of the four spots, and together they close the pixel. Laid over the
                // whole pixel one after the other they would leave a line there through which one looks.
                const bool glassy = piece < end;
                for (; piece < end; ++piece) {
                    const Piece& f = T.pieces[piece];
                    float x = 0, y = 0, c[4]; int n = 0;
                    for (int j = 0; j < 4; ++j) if (f.mask & (1 << j)) { x += kSpotX[0][j]; y += kSpotY[0][j]; ++n; }
                    if (!shade(S, T.seen, f.tri, x0 + x / n, y0 + y / n, c)) continue;
                    for (int j = 0; j < 4; ++j)
                        if (f.mask & (1 << j)) over(four[j], c, c[3] * (f.seen & (1 << j) ? 1.0f : 0.35f));
                }
                if (glassy) {
                    sum = Pixel{0, 0, 0, 0};
                    for (const Pixel& p : four) { sum.r += 0.25f * p.r; sum.g += 0.25f * p.g; sum.b += 0.25f * p.b; sum.a += 0.25f * p.a; }
                }
                storePixel(S, rgba, gx, gy, sum);
            } else {
                Pixel four[4];
                for (int k = 0; k < 4; ++k) four[k] = colourAt(id[k], x0 + kSpotX[1][k], y0 + kSpotY[1][k]);
                for (; piece < end; ++piece) {
                    const Piece& f = T.pieces[piece];
                    for (int j = 0; j < 4; ++j) {
                        float c[4];
                        if ((f.mask & (1 << j)) && shade(S, T.seen, f.tri, x0 + kSpotX[1][j], y0 + kSpotY[1][j], c))
                            over(four[j], c, c[3] * (f.seen & (1 << j) ? 1.0f : 0.35f));
                    }
                }
                for (int k = 0; k < 4; ++k) storePixel(S, rgba, gx * 2 + (k & 1), gy * 2 + (k >> 1), four[k]);
            }
        }
    }
}

// ---------------------------------------------------------------------------------------------- preparing a scene

double nowMs() {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now().time_since_epoch()).count();
}

int checkParts(const UploadPreviewPart* parts, int32_t partCount) {
    if (partCount < 0 || partCount > 1000000 || (partCount > 0 && !parts)) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    int64_t v = 0, t = 0;
    for (int32_t i = 0; i < partCount; ++i) {
        const UploadPreviewPart& p = parts[i];
        if (p.vertexCount < 0 || p.triangleCount < 0 || p.vertexCount > kMaxTotal || p.triangleCount > kMaxTotal) return UPLOAD_PREVIEW_BAD_ARGUMENT;
        if (p.triangleCount > 0 && (!p.positions || !p.indices)) return UPLOAD_PREVIEW_BAD_ARGUMENT;
        v += p.vertexCount; t += p.triangleCount;
        if (v > kMaxTotal || t > kMaxTotal) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    }
    return UPLOAD_PREVIEW_OK;
}

bool goodView(const UploadPreviewView& v) {
    const double all[] = {v.yaw, v.pitch, v.distance, v.target[0], v.target[1], v.target[2], v.fieldOfView, v.focalPixels};
    for (double d : all) if (!std::isfinite(d) || std::fabs(d) > kFar) return false;
    return v.width > 0 && v.height > 0 && v.width <= kMaxSide && v.height <= kMaxSide && (v.samples == 1 || v.samples == 4) &&
           v.threads >= 0 && v.threads <= 256 && (v.focalPixels > 0 || (v.fieldOfView > 0.01 && v.fieldOfView < 3.0));
}

void placeCamera(Scene& S, const UploadPreviewView& v) {
    S.flags = v.flags; S.width = v.width; S.height = v.height;
    S.cell = v.samples == 4 ? 1 : 2;
    S.cellsX = (v.width + S.cell - 1) / S.cell; S.cellsY = (v.height + S.cell - 1) / S.cell;
    S.tilesX = (S.cellsX + kTile - 1) / kTile; S.tilesY = (S.cellsY + kTile - 1) / kTile;
    S.yawC = std::cos(v.yaw); S.yawS = std::sin(v.yaw);
    for (int i = 0; i < 3; ++i) S.target[i] = v.target[i];
    double pitch = std::min(1.5533, std::max(-1.5533, v.pitch)), dist = std::max(1e-3, v.distance);
    S.cam.c = float(std::cos(pitch)); S.cam.s = float(std::sin(pitch));
    S.cam.ey = float(-dist * std::cos(pitch)); S.cam.ez = float(dist * std::sin(pitch));
    S.cam.focal = float(v.focalPixels > 0 ? v.focalPixels : 0.5 * v.height / std::tan(0.5 * v.fieldOfView));
    S.cam.cx = 0.5f * v.width; S.cam.cy = 0.5f * v.height;
    S.cam.nearest = float(std::max(1e-4, 0.01 * dist));
}

// world -> studio: around the target, turned so the camera looks along +Y
void toStudio(const Scene& S, const double w[12], double out[12]) {
    const double r[3][3] = {{S.yawC, S.yawS, 0}, {-S.yawS, S.yawC, 0}, {0, 0, 1}};
    for (int i = 0; i < 3; ++i) for (int j = 0; j < 4; ++j) {
        double s = 0;
        for (int k = 0; k < 3; ++k) s += r[i][k] * (w[k * 4 + j] - (j == 3 ? S.target[k] : 0.0));
        out[i * 4 + j] = s;
    }
}

int addParts(Scene& S, const UploadPreviewPart* parts, int32_t partCount) {
    for (int32_t i = 0; i < partCount; ++i) {
        const UploadPreviewPart& p = parts[i];
        if (p.triangleCount == 0 || p.vertexCount == 0) {
            if (p.triangleCount > 0) return UPLOAD_PREVIEW_BAD_INDEX;
            continue;
        }
        for (double d : p.world) if (!std::isfinite(d) || std::fabs(d) > kFar) return UPLOAD_PREVIEW_BAD_ARGUMENT;
        Surface s{};
        s.pos = p.positions; s.nrm = p.normals; s.uv = p.uvs; s.idx = p.indices;
        s.vertexCount = p.vertexCount; s.triCount = p.triangleCount;
        s.firstVertex = S.vertices; s.firstTri = S.triangles;
        toStudio(S, p.world, s.place);
        setTurn(s);
        s.overlay = p.overlay != 0;
        s.look.twoSided = s.overlay;
        S.vertices += uint32_t(p.vertexCount); S.triangles += uint32_t(p.triangleCount);
        S.surfaces.push_back(s);
    }
    return UPLOAD_PREVIEW_OK;
}

// Checks indices, moves vertices, finds the model's box. Loose vertices are left out of everything.
bool moveVertices(Scene& S, Team& team, size_t firstSurface) {
    std::atomic<bool> bad{false};
    std::mutex boxMutex;
    V3 lo{1e30f, 1e30f, 1e30f}, hi{-1e30f, -1e30f, -1e30f};
    float *X = S.x.get(), *Y = S.y.get(), *Z = S.z.get(), *W = S.iw.get();
    for (size_t si = firstSurface; si < S.surfaces.size(); ++si) {
        const Surface& s = S.surfaces[si];
        team.pieces(s.triCount, 1 << 16, [&](int64_t a, int64_t b, int) {
            uint32_t most = 0;
            for (const uint32_t *i = s.idx + a * 3, *e = s.idx + b * 3; i != e; ++i) most = std::max(most, *i);
            if (most >= uint64_t(s.vertexCount)) bad = true;
        });
        if (bad) return false;
        std::vector<uint8_t> used(size_t(s.vertexCount), 0);
        for (const uint32_t *i = s.idx, *e = s.idx + s.triCount * 3; i != e; ++i) used[*i] = 1;
        float m[12];
        for (int k = 0; k < 12; ++k) m[k] = float(s.place[k]);
        team.pieces(s.vertexCount, 1 << 14, [&](int64_t a, int64_t b, int) {
            V3 l{1e30f, 1e30f, 1e30f}, h{-1e30f, -1e30f, -1e30f};
            const uint32_t f = s.firstVertex;
            const float limit = float(kFar);
            for (int64_t i = a; i < b; ++i) {
                const float* p = s.pos + i * 3;
                float x = m[0] * p[0] + m[1] * p[1] + m[2] * p[2] + m[3];
                float y = m[4] * p[0] + m[5] * p[1] + m[6] * p[2] + m[7];
                float z = m[8] * p[0] + m[9] * p[1] + m[10] * p[2] + m[11];
                bool ok = used[size_t(i)] && std::fabs(x) < limit && std::fabs(y) < limit && std::fabs(z) < limit;
                X[f + i] = ok ? x : 0; Y[f + i] = ok ? y : 0; Z[f + i] = ok ? z : 0;
                W[f + i] = ok ? 1.0f : kBroken;
                if (!ok) continue;
                l = {std::min(l.x, x), std::min(l.y, y), std::min(l.z, z)};
                h = {std::max(h.x, x), std::max(h.y, y), std::max(h.z, z)};
            }
            if (s.isFigure) return;
            std::lock_guard<std::mutex> g(boxMutex);
            lo = {std::min(lo.x, l.x), std::min(lo.y, l.y), std::min(lo.z, l.z)};
            hi = {std::max(hi.x, h.x), std::max(hi.y, h.y), std::max(hi.z, h.z)};
        });
    }
    if (firstSurface == 0) {
        S.hasModel = lo.x <= hi.x;
        S.lo = S.hasModel ? lo : V3{0, 0, 0};
        S.hi = S.hasModel ? hi : V3{0, 0, 0};
        S.floorZ = S.lo.z;
    }
    return true;
}

// The figure stands to the right of the model, wherever the camera is.
V3 figurePlace(const Scene& S) { return {S.hi.x + 0.42f, 0.5f * (S.lo.y + S.hi.y), S.lo.z}; }

void project(Scene& S, Team& team) {
    float *X = S.x.get(), *Y = S.y.get(), *Z = S.z.get(), *W = S.iw.get(), *SX = S.sx.get(), *SY = S.sy.get();
    const Camera& c = S.cam;
    team.pieces(S.vertices, 1 << 14, [&](int64_t a, int64_t b, int) {
        for (int64_t i = a; i < b; ++i) {
            if (W[i] == kBroken) { SX[i] = SY[i] = 0; continue; }
            float dy = Y[i] - c.ey, dz = Z[i] - c.ez;
            float deep = dy * c.c - dz * c.s, up = dy * c.s + dz * c.c;
            float w = deep > c.nearest ? 1.0f / deep : 0.0f;
            float x = c.cx + c.focal * X[i] * w, y = c.cy - c.focal * up * w;
            if (!(std::fabs(x) < 60000.0f && std::fabs(y) < 60000.0f)) w = 0;
            SX[i] = x; SY[i] = y; W[i] = w;
        }
    });
}

void lightMaps(Scene& S, Team& team) {
    if (!S.hasModel) { S.maps.aim(8, {0, 0, 0}, {1, 1, 1}); for (int i = 0; i < kLamps; ++i) S.maps.clear(i); return; }
    std::vector<std::vector<uint32_t>> large;
    std::vector<uint8_t> casts(S.surfaces.size());
    for (size_t i = 0; i < S.surfaces.size(); ++i) {
        const Surface& s = S.surfaces[i];
        casts[i] = !s.isFigure && !s.overlay && !(s.look.mode == 2 && s.look.alpha < 0.6f);
    }
    // Triangles longer than a map pixel are drawn, for the rest the corners are enough. A dense model gets coarser
    // maps, so that most of its triangles are of the second kind.
    const bool atRest = S.cell == 1;
    for (int side = atRest ? 192 : 112;; side = side * 5 / 8) {
        S.maps.aim(side, S.lo, S.hi);
        const float limit = 0.75f * S.maps.texel;
        large.assign(size_t(team.size()), {});
        for (size_t si = 0; si < S.surfaces.size(); ++si) {
            if (!casts[si]) continue;
            const Surface& s = S.surfaces[si];
            team.pieces(s.triCount, 1 << 13, [&](int64_t a, int64_t b, int t) {
                const float* W = S.iw.get();
                for (int64_t i = a; i < b; ++i) {
                    const uint32_t* q = s.idx + i * 3;
                    uint32_t v0 = q[0] + s.firstVertex, v1 = q[1] + s.firstVertex, v2 = q[2] + s.firstVertex;
                    if (W[v0] == kBroken || W[v1] == kBroken || W[v2] == kBroken) continue;
                    V3 p0 = studioPoint(S, v0), p1 = studioPoint(S, v1), p2 = studioPoint(S, v2);
                    V3 e0 = p1 - p0, e1 = p2 - p1, e2 = p0 - p2;
                    if (std::max(dot(e0, e0), std::max(dot(e1, e1), dot(e2, e2))) > limit * limit) {
                        auto& out = large[size_t(t)];
                        out.push_back(v0); out.push_back(v1); out.push_back(v2);
                    }
                }
            });
        }
        size_t count = 0;
        for (const auto& list : large) count += list.size() / 3;
        if (count < (atRest ? 60000u : 12000u) || side < 125) break;
    }
    team.pieces(kLamps, 1, [&](int64_t a, int64_t b, int) {
        for (int64_t l = a; l < b; ++l) {
            S.maps.clear(int(l));
            for (size_t si = 0; si < S.surfaces.size(); ++si) {
                const Surface& s = S.surfaces[si];
                if (casts[si]) S.maps.corners(int(l), S.x.get() + s.firstVertex, S.y.get() + s.firstVertex, S.z.get() + s.firstVertex, S.iw.get() + s.firstVertex, s.vertexCount);
            }
            for (const auto& list : large)
                for (size_t i = 0; i + 2 < list.size(); i += 3) {
                    if (i % 3072 == 0 && S.stopped()) return;   // each of a million triangles can fill the whole map
                    S.maps.triangle(int(l), studioPoint(S, list[i]), studioPoint(S, list[i + 1]), studioPoint(S, list[i + 2]));
                }
        }
    });
    // where the shadow can reach on the floor
    const Lamps& L = lamps();
    S.shadowBox[0] = S.shadowBox[2] = 1e30f; S.shadowBox[1] = S.shadowBox[3] = -1e30f;
    for (int i = 0; i < kKeyLamps + kDomeLamps + kRimLamps; ++i) for (int c = 0; c < 8; ++c) {
        V3 p{c & 1 ? S.hi.x : S.lo.x, c & 2 ? S.hi.y : S.lo.y, c & 4 ? S.hi.z : S.lo.z};
        float t = (p.z - S.floorZ) / std::max(L.dz[i], 0.03f), x = p.x - L.dx[i] * t, y = p.y - L.dy[i] * t;
        S.shadowBox[0] = std::min(S.shadowBox[0], x); S.shadowBox[1] = std::max(S.shadowBox[1], x);
        S.shadowBox[2] = std::min(S.shadowBox[2], y); S.shadowBox[3] = std::max(S.shadowBox[3], y);
    }
}

// Triangles per area around each vertex against the model's average, 16 times less .. 16 times more = 0 .. 1.
void density(Scene& S) {
    S.heat.make(S.vertices);
    std::vector<float> area(S.vertices, 0.0f), count(S.vertices, 0.0f);
    double all = 0; int64_t n = 0;
    for (const Surface& s : S.surfaces) {
        if (s.isFigure || s.overlay) continue;
        for (int64_t i = 0; i < s.triCount; ++i) {
            const uint32_t* q = s.idx + i * 3;
            uint32_t v[3] = {q[0] + s.firstVertex, q[1] + s.firstVertex, q[2] + s.firstVertex};
            float a = 0.5f * length(cross(studioPoint(S, v[1]) - studioPoint(S, v[0]), studioPoint(S, v[2]) - studioPoint(S, v[0])));
            all += a; ++n;
            for (uint32_t k : v) { area[k] += a; count[k] += 1.0f; }
        }
    }
    float mean = all > 0 ? float(double(n) / all) : 1.0f;
    float* h = S.heat.get();
    for (uint32_t i = 0; i < S.vertices; ++i) {
        float d = area[i] > 1e-12f ? count[i] / area[i] / mean : (count[i] > 0 ? 16.0f : 1.0f);
        h[i] = clampf(0.5f + std::log2(std::max(d, 1e-6f)) * 0.125f, 0.0f, 1.0f);
    }
}

// A triangle stands in the list of every tile that its box touches. In a normal model that is one tile or a few, but in a file made for it a million triangles can
// each fill the whole picture, and their lists would take gigabytes. So all lists together get 256 MB, which no model comes near that somebody could look at:
// in a picture of 3840 x 2160 the worst of 25 real ones takes 45 MB (a machine of long thin triangles), and Lumberyard's Bistro with 4 million triangles 24 MB.
constexpr int64_t kMostEntries = int64_t(1) << 26;

int sortTriangles(const Scene& S, Team& team, std::vector<Bins>& bins, int64_t& seen, int64_t& skipped) {
    bins.resize(size_t(team.size()));
    std::atomic<int64_t> seenAll{0}, skippedAll{0}, room{kMostEntries};
    const int64_t n = S.triangles, T = team.size();
    team.all([&](int t) {
        Bins& b = bins[size_t(t)];
        b.solid.resize(size_t(S.tilesX) * S.tilesY); b.glass.resize(size_t(S.tilesX) * S.tilesY);
        int64_t begin = n * t / T, end = n * (t + 1) / T, drawn = 0, lost = 0;   // fixed shares keep the order the same for any thread count
        const float *sx = S.sx.get(), *sy = S.sy.get(), *iw = S.iw.get();
        const float inv = 1.0f / float(kTile * S.cell);
        int hint = 0;
        int64_t added = 0;   // to the lists, since the last look at the room
        for (int64_t i = begin; i < end; ++i) {
            if ((i & 1023) == 0 || added > 65536) {   // 65,536 is one triangle over the largest picture
                if ((room -= added) < 0 || S.stopped()) return;
                added = 0;
            }
            hint = surfaceOf(S, uint32_t(i), hint);
            const Surface& s = S.surfaces[hint];
            const uint32_t* q = s.idx + (i - s.firstTri) * 3;
            const uint32_t v[3] = {q[0] + s.firstVertex, q[1] + s.firstVertex, q[2] + s.firstVertex};
            float w0 = iw[v[0]], w1 = iw[v[1]], w2 = iw[v[2]], box[4];
            bool front;
            if (w0 > 0 && w1 > 0 && w2 > 0) {
                float x0 = sx[v[0]], y0 = sy[v[0]], x1 = sx[v[1]], y1 = sy[v[1]], x2 = sx[v[2]], y2 = sy[v[2]];
                float area = (x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0);
                if (!(std::fabs(area) > 1e-12f)) continue;
                front = (area < 0) != s.mirrored;
                box[0] = std::min(x0, std::min(x1, x2)); box[1] = std::max(x0, std::max(x1, x2));
                box[2] = std::min(y0, std::min(y1, y2)); box[3] = std::max(y0, std::max(y1, y2));
            } else {
                if (w0 == kBroken || w1 == kBroken || w2 == kBroken) { ++lost; continue; }
                Behind p;
                if (!behindBox(S, v, box) || !behindPlanes(S, v, p)) continue;
                front = p.front != s.mirrored;
            }
            if (!front && !s.look.twoSided && !(S.flags & UPLOAD_PREVIEW_INSIDE_OUT)) continue;
            if (!front && s.isFigure) continue;
            if (!(box[1] >= 0 && box[3] >= 0 && box[0] <= S.width && box[2] <= S.height)) continue;
            ++drawn;
            int tx0 = std::max(0, int(clampf(box[0] * inv, 0, 1e6f))), tx1 = std::min(S.tilesX - 1, int(clampf(box[1] * inv, 0, 1e6f)));
            int ty0 = std::max(0, int(clampf(box[2] * inv, 0, 1e6f))), ty1 = std::min(S.tilesY - 1, int(clampf(box[3] * inv, 0, 1e6f)));
            added += int64_t(tx1 - tx0 + 1) * (ty1 - ty0 + 1);
            auto& lists = s.overlay || s.look.mode == 2 ? b.glass : b.solid;
            for (int ty = ty0; ty <= ty1; ++ty) for (int tx = tx0; tx <= tx1; ++tx) lists[size_t(ty) * S.tilesX + tx].push_back(uint32_t(i));
        }
        room -= added;
        seenAll += drawn; skippedAll += lost;
    });
    seen = seenAll; skipped = skippedAll;
    if (S.stopped()) return UPLOAD_PREVIEW_CANCELLED;
    return room < 0 ? UPLOAD_PREVIEW_TOO_HEAVY : UPLOAD_PREVIEW_OK;   // the same answer for any number of threads
}

int takeMaterials(Scene& S, const UploadPreviewPart* parts, int32_t partCount, const UploadPreviewMaterial* mats, int32_t matCount) {
    if (matCount < 0 || matCount > 1000000 || (matCount > 0 && !mats)) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    size_t si = 0;
    for (int32_t i = 0; i < partCount; ++i) {
        const UploadPreviewPart& p = parts[i];
        if (p.triangleCount == 0) continue;
        Surface& s = S.surfaces[si++];
        if (p.material < -1 || p.material >= matCount) return UPLOAD_PREVIEW_BAD_MATERIAL;
        if (p.material < 0) continue;
        const UploadPreviewMaterial& m = mats[p.material];
        Look& k = s.look;
        k.base = {clampf(m.baseColour[0], 0, 1), clampf(m.baseColour[1], 0, 1), clampf(m.baseColour[2], 0, 1)};
        if (s.overlay) { k.tinted = true; continue; }   // of its material only the colour counts
        k.alpha = clampf(m.baseColour[3], 0, 1);
        k.glow = {clampf(m.emissive[0], 0, 50), clampf(m.emissive[1], 0, 50), clampf(m.emissive[2], 0, 50)};
        k.metal = clampf(m.metallic, 0, 1); k.rough = clampf(m.roughness, 0, 1);
        k.cutoff = clampf(m.alphaCutoff, 0, 1);
        k.mode = m.alphaMode == 1 || m.alphaMode == 2 ? m.alphaMode : 0;
        k.twoSided = m.doubleSided != 0;
        if (!m.picture) continue;
        if (m.pictureWidth <= 0 || m.pictureHeight <= 0 || m.pictureWidth > kMaxPicture || m.pictureHeight > kMaxPicture) return UPLOAD_PREVIEW_BAD_MATERIAL;
        Picture* found = nullptr;
        for (auto& q : S.pictures) if (q->source == m.picture && q->w == m.pictureWidth && q->h == m.pictureHeight && q->useAlpha == (k.mode != 0)) found = q.get();
        if (!found) {
            S.pictures.emplace_back(new Picture);
            found = S.pictures.back().get();
            found->source = m.picture; found->w = m.pictureWidth; found->h = m.pictureHeight; found->useAlpha = k.mode != 0;
        }
        k.picture = found;
    }
    return UPLOAD_PREVIEW_OK;
}

int threadsFor(const UploadPreviewView& v) { return v.threads > 0 ? std::min(v.threads, 64) : 4; }

int draw(const UploadPreviewPart* parts, int32_t partCount, const UploadPreviewMaterial* mats, int32_t matCount, const UploadPreviewView& view,
         const volatile int32_t* cancel, uint8_t* rgba, UploadPreviewStats& st) {
    auto stop = [&] { return cancel && *cancel != 0; };
    const double t0 = nowMs();
    int rc = checkParts(parts, partCount);
    if (rc != UPLOAD_PREVIEW_OK) return rc;
    Scene S;
    S.cancel = cancel;
    placeCamera(S, view);
    if ((rc = addParts(S, parts, partCount)) != UPLOAD_PREVIEW_OK) return rc;
    if ((rc = takeMaterials(S, parts, partCount, mats, matCount)) != UPLOAD_PREVIEW_OK) return rc;
    Team team(threadsFor(view));
    const bool wantFigure = (view.flags & UPLOAD_PREVIEW_FIGURE) && !(view.flags & UPLOAD_PREVIEW_CUTOUT);
    const Figure* fig = wantFigure ? &figure(&team) : nullptr;
    const size_t room = size_t(S.vertices) + (fig ? fig->pos.size() / 3 : 0);
    S.x.make(room); S.y.make(room); S.z.make(room); S.sx.make(room); S.sy.make(room); S.iw.make(room);
    if (!moveVertices(S, team, 0)) return UPLOAD_PREVIEW_BAD_INDEX;
    if (fig) {
        S.hasFigure = true;
        S.figureAt = figurePlace(S);
        Surface s{};
        s.pos = fig->pos.data(); s.nrm = fig->nrm.data(); s.idx = fig->idx.data();
        s.vertexCount = int64_t(fig->pos.size() / 3); s.triCount = int64_t(fig->idx.size() / 3);
        s.firstVertex = S.vertices; s.firstTri = S.triangles;
        const double place[12] = {1, 0, 0, S.figureAt.x, 0, 1, 0, S.figureAt.y, 0, 0, 1, S.figureAt.z};
        std::copy(place, place + 12, s.place);
        setTurn(s);
        s.isFigure = true;
        s.look.base = {0.43f, 0.44f, 0.46f}; s.look.rough = 0.60f;
        S.vertices += uint32_t(s.vertexCount); S.triangles += uint32_t(s.triCount);
        S.surfaces.push_back(s);
        if (!moveVertices(S, team, S.surfaces.size() - 1)) return UPLOAD_PREVIEW_BAD_INDEX;
    }
    for (auto& p : S.pictures) { if (stop()) return UPLOAD_PREVIEW_CANCELLED; makeLevels(*p, team); }
    const double t1 = nowMs();
    if (stop()) return UPLOAD_PREVIEW_CANCELLED;
    lightMaps(S, team);
    const double t2 = nowMs();
    if (stop()) return UPLOAD_PREVIEW_CANCELLED;
    project(S, team);
    if (view.flags & UPLOAD_PREVIEW_DENSITY) density(S);
    std::vector<Bins> bins;
    rc = sortTriangles(S, team, bins, st.trianglesSeen, st.trianglesSkipped);
    const double t3 = nowMs();
    if (team.failed()) return UPLOAD_PREVIEW_NO_MEMORY;
    if (rc != UPLOAD_PREVIEW_OK) return rc;
    std::atomic<bool> stopped{false};
    std::vector<std::unique_ptr<TileWork>> work(size_t(team.size()));
    for (auto& w : work) w.reset(new TileWork);
    team.pieces(int64_t(S.tilesX) * S.tilesY, 1, [&](int64_t a, int64_t b, int t) {
        for (int64_t i = a; i < b; ++i) {
            if (stopped || stop()) { stopped = true; return; }
            drawTile(S, bins, *work[size_t(t)], int(i % S.tilesX), int(i / S.tilesX), rgba);
        }
    });
    const double t4 = nowMs();
    st.totalMs = t4 - t0; st.prepareMs = t1 - t0; st.lightMs = t2 - t1; st.sortMs = t3 - t2; st.drawMs = t4 - t3;
    st.low[0] = S.lo.x; st.low[1] = S.lo.y; st.low[2] = S.lo.z + S.target[2];
    st.high[0] = S.hi.x; st.high[1] = S.hi.y; st.high[2] = S.hi.z + S.target[2];
    if (stopped || stop()) return UPLOAD_PREVIEW_CANCELLED;   // the last tile may have stopped in its middle
    return team.failed() ? UPLOAD_PREVIEW_NO_MEMORY : UPLOAD_PREVIEW_OK;
}

int fit(const UploadPreviewPart* parts, int32_t partCount, UploadPreviewView& view) {
    int rc = checkParts(parts, partCount);
    if (rc != UPLOAD_PREVIEW_OK) return rc;
    for (double& d : view.target) d = 0;
    view.distance = 1;
    Scene S;
    placeCamera(S, view);
    if ((rc = addParts(S, parts, partCount)) != UPLOAD_PREVIEW_OK) return rc;
    Team team(threadsFor(view));
    S.x.make(S.vertices); S.y.make(S.vertices); S.z.make(S.vertices); S.iw.make(S.vertices);
    if (!moveVertices(S, team, 0)) return UPLOAD_PREVIEW_BAD_INDEX;
    if (!S.hasModel) return UPLOAD_PREVIEW_OK;
    std::vector<V3> corner;
    auto box = [&](V3 lo, V3 hi) { for (int c = 0; c < 8; ++c) corner.push_back({c & 1 ? hi.x : lo.x, c & 2 ? hi.y : lo.y, c & 4 ? hi.z : lo.z}); };
    box(S.lo, S.hi);
    if (view.flags & UPLOAD_PREVIEW_FIGURE) { V3 at = figurePlace(S); box(at + V3{-0.27f, -0.17f, 0}, at + V3{0.27f, 0.09f, 1.90f}); }
    V3 lo = corner[0], hi = corner[0];
    for (V3 p : corner) { lo = {std::min(lo.x, p.x), std::min(lo.y, p.y), std::min(lo.z, p.z)}; hi = {std::max(hi.x, p.x), std::max(hi.y, p.y), std::max(hi.z, p.z)}; }
    V3 mid = (lo + hi) * 0.5f;
    const float c = S.cam.c, s = S.cam.s, tx = 0.5f * view.width / S.cam.focal * 0.86f, ty = 0.5f * view.height / S.cam.focal * 0.86f;
    float dist = 0.01f;
    for (int round = 0; round < 8; ++round) {
        dist = 0.01f;
        for (V3 p : corner) {
            V3 q = p - mid;
            float up = q.y * s + q.z * c, deep = q.y * c - q.z * s;
            dist = std::max(dist, std::max(std::fabs(q.x) / tx, std::fabs(up) / ty) - deep);
        }
        float x0 = 1e30f, x1 = -1e30f, y0 = 1e30f, y1 = -1e30f;
        for (V3 p : corner) {
            V3 q = p - mid;
            float w = 1.0f / (q.y * c - q.z * s + dist), x = q.x * w, y = (q.y * s + q.z * c) * w;
            x0 = std::min(x0, x); x1 = std::max(x1, x); y0 = std::min(y0, y); y1 = std::max(y1, y);
        }
        float mx = 0.5f * (x0 + x1) * dist, my = 0.5f * (y0 + y1) * dist;
        mid = mid + V3{mx, my * s, my * c};
    }
    view.distance = dist;
    view.target[0] = double(mid.x) * S.yawC - double(mid.y) * S.yawS;
    view.target[1] = double(mid.x) * S.yawS + double(mid.y) * S.yawC;
    view.target[2] = mid.z;
    return UPLOAD_PREVIEW_OK;
}

} // namespace

extern "C" int upload_preview_draw(const UploadPreviewPart* parts, int32_t partCount, const UploadPreviewMaterial* materials, int32_t materialCount,
                                   const UploadPreviewView* view, const volatile int32_t* cancel, uint8_t* rgba, int64_t rgbaBytes, UploadPreviewStats* stats) {
    UploadPreviewStats local{};
    if (stats) *stats = local;
    if (!view || !rgba || !goodView(*view) || rgbaBytes < int64_t(view->width) * view->height * 4) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    try {
        int rc = draw(parts, partCount, materials, materialCount, *view, cancel, rgba, local);
        if (stats) *stats = local;
        return rc;
    } catch (...) {
        return UPLOAD_PREVIEW_NO_MEMORY;
    }
}

extern "C" int upload_preview_fit(const UploadPreviewPart* parts, int32_t partCount, UploadPreviewView* view) {
    if (!view) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    UploadPreviewView v = *view;
    v.distance = 1; v.target[0] = v.target[1] = v.target[2] = 0;
    if (!goodView(v)) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    try {
        int rc = fit(parts, partCount, v);
        if (rc == UPLOAD_PREVIEW_OK) *view = v;
        return rc;
    } catch (...) {
        return UPLOAD_PREVIEW_NO_MEMORY;
    }
}

extern "C" int upload_preview_read_picture(const uint8_t* bytes, int64_t length, int32_t width, int32_t height, const volatile int32_t* cancel,
                                           uint8_t* rgba, int64_t rgbaBytes) {
    if (!bytes || !rgba || length <= 0 || length > kMostReadBytes || width <= 0 || height <= 0 || width > kMaxPicture || height > kMaxPicture) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    const int64_t pixels = int64_t(width) * height;
    if (pixels > kMostRead || rgbaBytes != 4 * pixels) return UPLOAD_PREVIEW_BAD_ARGUMENT;
    // Only a file that was made to take for ever should come near this limit.
    unsigned char* found = stbi_load_rgba_untrusted(bytes, int(length), width, height, 2.0 + 2.0e-6 * double(pixels), cancel);
    if (!found) return UPLOAD_PREVIEW_BAD_PICTURE;
    std::memcpy(rgba, found, size_t(rgbaBytes));
    std::free(found);
    return UPLOAD_PREVIEW_OK;
}
