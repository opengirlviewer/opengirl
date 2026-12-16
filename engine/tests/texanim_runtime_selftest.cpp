// [TEXANIM] runtime selftest (lane D 2026-10-01): engine/texanim_runtime.h over stub materials.
// Covers intake/apply, the restart rule counters (resend vs restart), copy minting and reuse, restore on clear,
// localId reuse (orphan, never a wrong face), the copy bound (overflow -> base), HUD sweep, TP world retire,
// epoch reset, and continuity across re-lookups (frustum re-entry / LOD change re-resolve the same copy).
// Build: clang++ -std=c++17 -O2 -Iengine engine/tests/texanim_runtime_selftest.cpp
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <map>
#include <vector>
#include <algorithm>

#define RENDERER_API
struct TextureTransform { float offset[2] = {0, 0}; float scale[2] = {1, 1}; float rotation = 0; };
struct TexAnimBaseInfo { TextureTransform uv[4]; bool khr[4]; bool pbr; uint64_t publishSerial; };
typedef struct TextureAtlasRowV1 { uint8_t uuid[16]; uint32_t localId; int32_t face; uint32_t frameIndex, sizeX, sizeY, reserved; uint64_t revision; } TextureAtlasRowV1;
inline bool textureAtlasGridSupported(uint32_t x, uint32_t y) { return (x == 4 && y == 4) || (x == 2 && y == 3) || (x == 4 && y == 2); }

// Stub material store.
struct Mat { TextureTransform uv[4]; bool pbr = false; uint64_t serial = 0; bool alive = true; std::vector<int> slotsWritten; };
static std::map<uint64_t, Mat> mats;
static uint64_t nextHandle = 100, nextSerial = 1;
static int curSlot = 0;
static std::vector<uint64_t> destroyed;
static uint64_t newBase(bool pbr = false) { Mat m; m.pbr = pbr; m.serial = nextSerial++; mats[nextHandle] = m; return nextHandle++; }
bool Renderer_TexAnimReadBase(uint64_t base, TexAnimBaseInfo* out) {
    auto it = mats.find(base); if (it == mats.end() || !it->second.alive) return false;
    for (int i = 0; i < 4; ++i) { out->uv[i] = it->second.uv[i]; out->khr[i] = false; }
    out->pbr = it->second.pbr; out->publishSerial = it->second.serial; return true;
}
uint64_t Renderer_TexAnimCreateCopy(uint64_t base, const TextureTransform uv[4]) {
    auto it = mats.find(base); if (it == mats.end()) return 0;
    Mat m = it->second; for (int i = 0; i < 4; ++i) m.uv[i] = uv[i]; m.serial = nextSerial++; mats[nextHandle] = m; return nextHandle++;
}
bool Renderer_TexAnimRefreshCopy(uint64_t copy, uint64_t base, const TextureTransform uv[4]) {
    auto c = mats.find(copy), b = mats.find(base); if (c == mats.end() || b == mats.end()) return false;
    c->second = b->second; for (int i = 0; i < 4; ++i) c->second.uv[i] = uv[i]; return true;
}
bool Renderer_TexAnimWriteUV(uint64_t copy, const TextureTransform uv[4]) {
    auto c = mats.find(copy); if (c == mats.end() || !c->second.alive) return false;
    for (int i = 0; i < 4; ++i) c->second.uv[i] = uv[i]; c->second.slotsWritten.push_back(curSlot); return true;
}
int Renderer_TexAnimCurrentSlot() { return curSlot; }
extern "C" void renderer_queue_material_destroy_batch(const uint64_t* h, uint32_t n) {
    for (uint32_t i = 0; i < n; ++i) { destroyed.push_back(h[i]); mats[h[i]].alive = false; }
}
void (*g_materialFrameHook)() = nullptr;

#include "texanim_runtime.h"

static int fails = 0, checks = 0;
static void truth(const char* what, bool ok) { ++checks; if (!ok) { ++fails; std::printf("FAIL %s\n", what); } }
static void block(uint8_t* b, uint8_t mode, int8_t face, uint8_t sx, uint8_t sy, float st, float ln, float rt) {
    std::memset(b, 0, 16); b[0] = mode; b[1] = uint8_t(face); b[2] = sx; b[3] = sy;
    std::memcpy(b + 4, &st, 4); std::memcpy(b + 8, &ln, 4); std::memcpy(b + 12, &rt, 4);
}
static void frame() { renderer_texanim_frame(); g_materialFrameHook(); curSlot ^= 1; }
static uint8_t U1[16] = {1}, U2[16] = {2}, U3[16] = {3};

int main() {
    truth("hook registered", g_materialFrameHook == &texanim_rt::evaluateFrame);
    uint8_t flip[16], flip2[16], scroll[16];
    block(flip, 0x03, -1, 8, 8, 0, 0, 12);
    block(flip2, 0x03, -1, 4, 4, 0, 0, 12);
    block(scroll, 0x13, 0, 1, 1, 1, 1, -0.25f);
    const uint64_t epoch = 1;

    // Intake + apply: unknown lid draws its base until the table has it.
    const uint64_t baseA = newBase();
    truth("no source -> base", texanim_rt::lookup(10, U1, 0, baseA, false) == baseA);
    truth("set ok", renderer_texanim_set(10, U1, flip, epoch) == 0);
    truth("frame reports change", renderer_texanim_frame() == 1);
    truth("quiet frame", renderer_texanim_frame() == 0);
    const uint64_t cA = texanim_rt::lookup(10, U1, 0, baseA, false);
    truth("copy minted", cA != baseA && cA != 0);
    truth("copy reused", texanim_rt::lookup(10, U1, 0, baseA, false) == cA);
    truth("other face gets own copy", texanim_rt::lookup(10, U1, 1, baseA, false) != cA);
    truth("uuid mismatch -> base", texanim_rt::lookup(10, U2, 0, baseA, false) == baseA);
    truth("copy has cell scale", std::fabs(mats[cA].uv[0].scale[0] - 0.125f) < 1e-7);

    // Restart rule: identical resends never restart; a byte change does.
    for (int i = 0; i < 5; ++i) renderer_texanim_set(10, U1, flip, epoch);
    truth("resends not a change", renderer_texanim_frame() == 0);
    truth("resend counted", texanim_rt::n.resends == 5 && texanim_rt::n.restarts == 0);
    renderer_texanim_set(10, U1, flip2, epoch);
    truth("byte change is a change", renderer_texanim_frame() == 1);
    truth("restart counted", texanim_rt::n.restarts == 1);

    // Evaluation writes the current slot of live copies; an unchanged value is written once per slot only.
    block(flip, 0x03, -1, 8, 8, 0, 0, 0);   // rate 0: constant value
    renderer_texanim_set(20, U2, flip, epoch);
    renderer_texanim_frame();
    const uint64_t baseB = newBase();
    const uint64_t cB = texanim_rt::lookup(20, U2, 0, baseB, false);
    for (int i = 0; i < 6; ++i) frame();
    truth("static value: no per-frame writes", mats[cB].slotsWritten.size() <= 2);

    // Smooth scroll writes every frame.
    renderer_texanim_set(30, U3, scroll, epoch); renderer_texanim_frame();
    const uint64_t baseC = newBase();
    const uint64_t cC = texanim_rt::lookup(30, U3, 0, baseC, false);
    truth("face filter: face 1 not animated", texanim_rt::lookup(30, U3, 1, baseC, false) == baseC);
    truth("addressed face disables collapse", texanim_rt::addressesSingleFace(30, U3) && !texanim_rt::addressesSingleFace(10, U1));
    const size_t w0 = mats[cC].slotsWritten.size();
    for (int i = 0; i < 4; ++i) { frame(); std::this_thread::sleep_for(std::chrono::milliseconds(2)); }
    truth("smooth writes each frame", mats[cC].slotsWritten.size() >= w0 + 4);

    // Continuity: a re-lookup (frustum re-entry, LOD band change re-resolving the face) returns the same copy and
    // does not touch the source clock.
    const double dBefore = texanim_rt::distanceAt(texanim_rt::table[30], texanim_rt::nowNs());
    truth("re-entry same copy", texanim_rt::lookup(30, U3, 0, baseC, false) == cC);
    const double dAfter = texanim_rt::distanceAt(texanim_rt::table[30], texanim_rt::nowNs());
    truth("re-entry no restart", dAfter <= dBefore + 1e-6 && texanim_rt::table[30].restarts == 0);

    // Base change: the copy re-derives from the new base on the next frame (handle kept).
    const uint64_t baseC2 = newBase(); mats[baseC2].uv[1].rotation = 0.5f;
    truth("base change keeps copy", texanim_rt::lookup(30, U3, 0, baseC2, false) == cC);
    const uint64_t refreshes0 = texanim_rt::n.refreshes;
    frame();
    truth("base change refreshes", texanim_rt::n.refreshes == refreshes0 + 1);

    // Clear restores the base look once; the copy is kept (retained draws may still name it).
    const float animatedOx = mats[cC].uv[0].offset[0];
    renderer_texanim_clear(30, epoch);
    truth("clear is a change", renderer_texanim_frame() == 1);
    g_materialFrameHook(); curSlot ^= 1;
    truth("restored to base uv", mats[cC].uv[0].offset[0] == mats[baseC2].uv[0].offset[0] && mats[cC].uv[0].scale[0] == 1.0f);
    (void)animatedOx;
    truth("cleared -> base", texanim_rt::lookup(30, U3, 0, baseC2, false) == baseC2);
    truth("copy not destroyed on clear", mats[cC].alive);

    // localId reuse by another object: old copy orphaned (never re-pointed), new copy for the new UUID.
    renderer_texanim_set(10, U3, flip2, epoch); renderer_texanim_frame();
    const uint64_t cA2 = texanim_rt::lookup(10, U3, 0, baseA, false);
    truth("reused lid new copy", cA2 != cA && cA2 != baseA);
    truth("old copy orphaned, alive", mats[cA].alive && texanim_rt::orphans.size() >= 1);

    // HUD copies: swept by the next HUD rebuild that does not name them; survive the TP world retire.
    const uint64_t baseH = newBase();
    renderer_texanim_set(40, U1, flip2, epoch); renderer_texanim_frame();
    renderer_texanim_hud_build(0);
    const uint64_t cH = renderer_texanim_hud_material(40, U1, 0, baseH);
    renderer_texanim_hud_build(1);
    truth("hud copy minted", cH != baseH && mats[cH].alive);
    renderer_texanim_hud_build(0);
    truth("hud reuse", renderer_texanim_hud_material(40, U1, 0, baseH) == cH);
    renderer_texanim_hud_build(1);
    truth("named hud copy kept", mats[cH].alive);
    texanim_rt::retireWorld();
    truth("TP retires world copies", !mats[cA2].alive && !mats[cC].alive && !mats[cA].alive);
    truth("TP keeps hud copy", mats[cH].alive);
    renderer_texanim_hud_build(0); renderer_texanim_hud_build(1);
    truth("unnamed hud copy retired", !mats[cH].alive);
    for (int i = 0; i < 3; ++i) frame();   // pending retire drained; evaluator tolerates dead handles
    truth("no failures from retired copies", texanim_rt::n.failures == 0);

    // Epoch: an older epoch is ignored; a newer one resets the table.
    renderer_texanim_set(50, U1, flip2, epoch - 1 + 0); renderer_texanim_frame();
    renderer_texanim_set(51, U1, flip2, 0); renderer_texanim_frame();
    truth("stale epoch ignored", texanim_rt::table.count(51) == 0 && texanim_rt::n.staleEpoch >= 1);
    renderer_texanim_set(52, U1, flip2, epoch + 1); renderer_texanim_frame();
    truth("new epoch resets table", texanim_rt::table.count(10) == 0 && texanim_rt::table.count(52) == 1);

    // [TEXANIM-LEGACYMAPS] a legacy (Blinn-Phong) face's normal and specular maps take the animated diffuse
    // transform (public llSetTextureAnim caveat); slot 3 keeps its own; a PBR face animates each slot from its own.
    {   uint8_t fl[16]; block(fl, 0x03, -1, 4, 4, 5, 0, 0);   // rate 0: holds cell 5 (col 1, row 1)
        renderer_texanim_set(60, U1, fl, epoch + 1); renderer_texanim_set(61, U2, fl, epoch + 1); renderer_texanim_frame();
        const uint64_t baseL = newBase(false), baseP = newBase(true);
        mats[baseL].uv[1].scale[0] = 2; mats[baseL].uv[1].rotation = 0.4f; mats[baseL].uv[2].offset[0] = 0.3f; mats[baseL].uv[3].offset[1] = 0.7f;
        mats[baseP].uv[1].rotation = 0.4f;
        const uint64_t cL = texanim_rt::lookup(60, U1, 0, baseL, false), cP = texanim_rt::lookup(61, U2, 0, baseP, false);
        auto eq = [](const TextureTransform& a, const TextureTransform& b) { return std::memcmp(&a, &b, sizeof a) == 0; };
        truth("legacy normal follows diffuse", eq(mats[cL].uv[1], mats[cL].uv[0]) && mats[cL].uv[1].scale[0] == 0.25f);
        truth("legacy specular follows diffuse", eq(mats[cL].uv[2], mats[cL].uv[0]));
        truth("legacy slot 3 keeps its own", mats[cL].uv[3].offset[1] == 0.7f);
        truth("pbr slot 1 keeps its rotation", mats[cP].uv[1].rotation == 0.4f && mats[cP].uv[1].scale[0] == 0.25f);
        frame(); frame();
        truth("legacy maps still follow after evaluation", eq(mats[cL].uv[1], mats[cL].uv[0]) && eq(mats[cL].uv[2], mats[cL].uv[0])); }

    // Bound: past kMaxCopies a face draws its base and overflow counts; never another object's copy.
    for (uint32_t lid = 1000; lid < 1000 + texanim_rt::kMaxCopies + 10; ++lid) renderer_texanim_set(lid, U2, flip2, epoch + 1);
    renderer_texanim_frame();
    const uint64_t baseO = newBase();
    uint64_t overflowBase = 0;
    for (uint32_t lid = 1000; lid < 1000 + texanim_rt::kMaxCopies + 10; ++lid)
        if (texanim_rt::lookup(lid, U2, 0, baseO, false) == baseO) ++overflowBase;
    truth("overflow draws base", overflowBase >= 10 && texanim_rt::n.overflow >= 10);
    truth("bound held", texanim_rt::copies.size() + texanim_rt::orphans.size() <= texanim_rt::kMaxCopies);

    // Malformed block rejected at intake.
    uint8_t bad[16]; block(bad, 0x03, -1, 4, 4, 0, 0, 1); const float nan = NAN; std::memcpy(bad + 12, &nan, 4);
    truth("nan rejected", renderer_texanim_set(77, U1, bad, epoch + 1) == -1);

    std::printf("[TEXANIM-RUNTIME-SELFTEST] checks=%d fails=%d minted=%llu restarts=%llu resends=%llu overflow=%llu %s\n",
        checks, fails, (unsigned long long)texanim_rt::n.minted, (unsigned long long)texanim_rt::n.restarts,
        (unsigned long long)texanim_rt::n.resends, (unsigned long long)texanim_rt::n.overflow, fails ? "FAIL" : "PASS");
    return fails ? 1 : 0;
}
