// material_sweep_selftest.cpp - [MATSWEEP] (2026-12-22). A part that keeps changing its colour must not use up the card's
// pool of materials (131,072), and nothing on the screen may notice the clean-up. Three steps:
//   1 the rule (material_sweep.h), pure;
//   2 the real engine: one part takes 240,000 colours, 400 a frame, through the viewer's own per-frame call; a still part
//     stands beside it, and the second time 25,000 more, made between the colours (a full club that fills up meanwhile).
//     "info memory" lines before and after: the freed materials' small buffers come from 4 MB blocks ("[UBOPool] New
//     block" lines), and a block is used again only when nothing in it is alive;
//   3 every holder of a material number: a sweep leaves the number alone while the holder has it, and frees it when not.
// draw_builder.cpp is part of this file, so that its own tables can be filled and read. Needs a Vulkan device and the
// "shaders" folder in the current directory; the window stays hidden. Exit 0 = PASS, 1 = FAIL, 2 = no engine (nothing tested).
#include "../draw_builder.cpp"

#include <windows.h>
#ifndef PSAPI_VERSION
#define PSAPI_VERSION 2   /* GetProcessMemoryInfo from kernel32 */
#endif
#include <psapi.h>
#include <cstdarg>
#include <functional>

namespace {

int g_rows = 0, g_failed = 0;

void row(bool ok, const char* fmt, ...) {
    ++g_rows;
    if (!ok) ++g_failed;
    printf("MATERIAL-SWEEP %s ", ok ? "ok  " : "FAIL");
    va_list ap;
    va_start(ap, fmt);
    vprintf(fmt, ap);
    va_end(ap);
    printf("\n");
    fflush(stdout);
}

// ---- 1: the rule --------------------------------------------------------------------------------------------------
#ifndef MATSWEEP_OLD_CODE
void ruleRows() {
    using namespace matsweep;
    row(!due(kCap, 1u << 30, kCap), "rule: a list at the cap is left alone");
    row(due(kCap + 1, kCap / 8, kCap), "rule: over the cap, an eighth of it new: swept");
    row(!due(kCap + 1, kCap / 8 - 1, kCap), "rule: over the cap but little new: not swept again at once");

    struct Ent { uint64_t mat; };
    std::unordered_map<uint64_t, Ent> list{ { 1, { 11 } }, { 2, { 12 } }, { 3, { 0 } }, { 4, { 99 } }, { 5, { 15 } } };
    std::vector<uint64_t> out;
    const Result r = sweep(list, std::unordered_set<uint64_t>{ 12, 0 }, 99, out);
    row(r.before == 5 && r.kept == 2 && r.freed == 2 && r.empty == 1 && out.size() == 2 &&
            list.size() == 2 && list.count(2) && list[2].mat == 12 && list.count(4) && list[4].mat == 99,
        "rule: a used number and the shared one stay as they are, unused ones and empty entries go");
}
#endif

// ---- the engine ---------------------------------------------------------------------------------------------------
constexpr uint32_t kChanging = 1, kStill = 2, kOther = 100, kAvatar = 101, kCrowd = 1000;
CameraParams g_cam;
BufferHandle g_vb = INVALID_BUFFER, g_ib = INVALID_BUFFER;
uint32_t     g_frame = 0;

MaterialHandle_C colour(uint32_t i) {
    CTextureEntry te{};
    te.teID[0] = 0x51;
    te.teID[15] = 0x01;
    te.colorR = (float)(i & 255) / 255.0f;
    te.colorG = (float)((i >> 8) & 255) / 255.0f;
    te.colorB = (float)((i >> 16) & 255) / 255.0f;
    te.colorA = te.scaleS = te.scaleT = 1.0f;
    return getOrCreateMaterial(te.teID, &te, true, false);
}

bool alive(MaterialHandle_C m) {
    TexAnimBaseInfo info{};
    return m != 0 && Renderer_TexAnimReadBase(m, &info);
}

DrawCommand part(MaterialHandle_C m, float x) {
    DrawCommand d;
    d.vertexBuffer = g_vb;
    d.indexBuffer = g_ib;
    d.indexCount = 6;
    d.material = m;
    d.modelMatrix[0] = d.modelMatrix[5] = d.modelMatrix[10] = d.modelMatrix[15] = 1.0f;
    d.modelMatrix[12] = x;
    d.worldCenter[0] = x;
    d.worldRadius = 1.0f;
    return d;
}

bool startEngine(HWND& hwnd) {
    WNDCLASSW wc{};
    wc.lpfnWndProc = DefWindowProcW;
    wc.hInstance = GetModuleHandleW(nullptr);
    wc.lpszClassName = L"OpenGirlMaterialSweepSelftest";
    RegisterClassW(&wc);
    hwnd = CreateWindowExW(0, wc.lpszClassName, L"material sweep", WS_POPUP, 0, 0, 640, 360, nullptr, nullptr, wc.hInstance, nullptr);
    if (!hwnd) return false;
    RendererConfig config;
    config.windowHandle = hwnd;
    config.width = 640;
    config.height = 360;
    Renderer_Init(config);
    if (Renderer_GetDescriptorSetMax() == 0) return false;
    Renderer_SetHasExternalUI(true);

    // From (0, 0, 10) towards the origin, 50 degrees, near 0.1, far 100 (reversed depth, y down: math_types.h; its Vec3
    // and draw_builder.cpp's own cannot stand in one file).
    g_cam.viewMatrix[0] = g_cam.viewMatrix[5] = g_cam.viewMatrix[10] = g_cam.viewMatrix[15] = 1.0f;
    g_cam.viewMatrix[14] = -10.0f;
    g_cam.projMatrix[0] = 2.1445f * 360.0f / 640.0f;
    g_cam.projMatrix[5] = -2.1445f;
    g_cam.projMatrix[10] = 0.1f / 99.9f;
    g_cam.projMatrix[11] = -1.0f;
    g_cam.projMatrix[14] = 10.0f / 99.9f;
    g_cam.position[2] = 10.0f;

    const PBRVertex v[4] = { { { -0.5f, -0.5f, 0 }, { 0, 0, 1 }, { 0, 1 }, { 1, 0, 0, 1 } },
                             { { 0.5f, -0.5f, 0 }, { 0, 0, 1 }, { 1, 1 }, { 1, 0, 0, 1 } },
                             { { 0.5f, 0.5f, 0 }, { 0, 0, 1 }, { 1, 0 }, { 1, 0, 0, 1 } },
                             { { -0.5f, 0.5f, 0 }, { 0, 0, 1 }, { 0, 0 }, { 1, 0, 0, 1 } } };
    const uint16_t idx[6] = { 0, 1, 2, 2, 3, 0 };
    g_vb = Renderer_CreateBuffer(BufferType::Vertex, sizeof(v), v);
    g_ib = Renderer_CreateBuffer(BufferType::Index, sizeof(idx), idx);

    engine_draw_builder_init(Renderer_CreateMaterial(MaterialParams{}));
    const unsigned char white[4] = { 255, 255, 255, 255 };
    UUID128 tex{};
    tex.d[0] = 0x51;
    tex.d[15] = 0x01;
    g_textureCache[tex] = Renderer_CreateTexture(1, 1, white);
    Renderer_SceneSetEnabled(true);
    return true;
}

// One frame in the viewer's order. `ask` = what the draw builder asks for in this frame, after its per-frame call.
void frame(const std::function<void()>& ask = nullptr) {
    MSG msg;
    while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) DispatchMessageW(&msg);
    Renderer_PrepareFrame();
    Renderer_BeginFrame();
    Renderer_SetHasExternalUI(true);
    Renderer_ClearDraws();
    Renderer_SetCamera(g_cam);
    Renderer_SetEnvironment(EnvironmentParams{});
    Renderer_SetLights(nullptr, 0);
    engine_build_nonrigged_draws_add_to_graph(0, 0, 0, 128.0f, 0, ++g_frame);
    if (ask) ask();
    Renderer_EndFrame();
}

// ---- 2: 240,000 colours beside still parts ---------------------------------------------------------------------------
void memoryLine(const char* when) {
    PROCESS_MEMORY_COUNTERS_EX pmc{};
    pmc.cb = sizeof(pmc);
    const bool ok = GetProcessMemoryInfo(GetCurrentProcess(), (PROCESS_MEMORY_COUNTERS*)&pmc, sizeof(pmc));
    printf("MATERIAL-SWEEP info memory %s: process %.1f MB%s\n", when, (double)pmc.PrivateUsage / 1048576.0, ok ? "" : " (not read)");
    fflush(stdout);
}

// `crowd` = still parts made between the colours, evenly, so that every 4 MB block gets some of them.
void colourRows(const char* name, uint32_t firstColour, uint32_t crowd) {
    constexpr uint32_t kColours = 240000, kPerFrame = 400, kStillColour = 0x7F2010, kCrowdColour = 0x900000;
    printf("MATERIAL-SWEEP info %s\n", name);
    memoryLine("before");
    std::vector<MaterialHandle_C> crowdMat;
    const uint32_t start = renderer_get_descriptor_set_count();
    const MaterialHandle_C still = colour(kStillColour);
    const DrawCommand stillPart = part(still, 1.0f);
    Renderer_SceneAdd(kStill, &stillPart);

    uint32_t none = 0, sweeps = 0, most = 0, dead = 0, lookedLeast = ~0u, stillGone = 0;
    MaterialHandle_C first = 0, last = 0;
    size_t before = 0;
    for (uint32_t i = 0; i < kColours; i += kPerFrame) {
        frame([&] {
            if (g_materialCache.size() < before) ++sweeps;
            for (uint32_t k = i; k < i + kPerFrame; ++k) {
                last = colour(firstColour + k);
                if (last == 0) ++none;
                if (k == 0) first = last;
                while (crowdMat.size() < (uint64_t)(k + 1) * crowd / kColours) {
                    const uint32_t n = (uint32_t)crowdMat.size();
                    crowdMat.push_back(colour(kCrowdColour + n));
                    const DrawCommand c = part(crowdMat.back(), (float)(n % 100) * 0.1f - 5.0f);
                    Renderer_SceneAdd(kCrowd + n, &c);
                }
            }
            before = g_materialCache.size();
            const DrawCommand d = part(last, -1.0f);
            Renderer_SceneAdd(kChanging, &d);
            most = std::max(most, renderer_get_descriptor_set_count());
        });
        Renderer_CallerMutationBarrier("selftest");
        uint32_t looked = 0;
        dead += Renderer_CountDeadDrawnMaterials(&looked, nullptr);
        if (i != 0) lookedLeast = std::min(lookedLeast, looked);
        if (!alive(still)) ++stillGone;
    }
    memoryLine("after");
    row(none == 0, "%u colours on one part: colours without a material %u", kColours, none);
    row(most < 110000, "the pool of 131072 never got near its end: most %u", most);
    row(sweeps >= 2, "the list was cleaned up on the way: %u times", sweeps);
    row(stillGone == 0 && colour(kStillColour) == still,
        "the still part beside it kept its number (%llu): frames without it %u", (unsigned long long)still, stillGone);
    row(dead == 0 && lookedLeast >= 2, "draws that name a freed material %u (draws looked at per frame: %u or more)", dead, lookedLeast);
    row(last != 0 && alive(last) && colour(firstColour + kColours - 1) == last, "the changing part shows its last colour");
    row(first != 0 && !alive(first), "its first colour was freed");
    if (crowd != 0) {
        uint32_t same = 0;
        for (uint32_t n = 0; n < crowdMat.size(); ++n) same += alive(crowdMat[n]) && colour(kCrowdColour + n) == crowdMat[n];
        row(crowdMat.size() == crowd && same == crowd, "still parts that kept their number: %u of %u", same, crowd);
        for (uint32_t n = 0; n < crowdMat.size(); ++n) Renderer_SceneRemove(kCrowd + n);
    }
    printf("MATERIAL-SWEEP info pool at the start %u, now %u, list %zu\n", start, renderer_get_descriptor_set_count(),
           g_materialCache.size());
}

// ---- 3: every holder ------------------------------------------------------------------------------------------------
#ifndef MATSWEEP_OLD_CODE
bool inList(MaterialHandle_C m) {
    for (const auto& kv : g_materialCache)
        if (kv.second.mat == m) return true;
    return false;
}

void holderRows() {
    uint32_t next = 0x800000;
    // A number stays while the holder has it, and the same number goes at the next sweep: so it was this holder.
    auto holder = [&](const char* name, const std::function<void(MaterialHandle_C)>& put, const std::function<void()>& takeOut) {
        const MaterialHandle_C m = colour(next++);
        put(m);
        matSweepRun(0);
        const bool kept = inList(m) && alive(m);
        takeOut();
        matSweepRun(0);
        row(m != 0 && kept && !inList(m), "holder: %s: %s, afterwards %s", name, kept ? "kept" : "LOST", inList(m) ? "STILL THERE" : "freed");
    };
    auto records = [&](const char* name, std::vector<SkinInputRec>& list) {
        const size_t n = list.size();
        holder(name, [&](MaterialHandle_C m) { list.emplace_back(SkinInputRec{}); list.back().faceMaterial[A2_MAX_FACES - 1] = m; },
               [&, n] { list.resize(n); });
    };
    holder("a static part", [](MaterialHandle_C m) { const DrawCommand d = part(m, 0); Renderer_SceneAdd(kOther, &d); },
           [] { Renderer_SceneRemove(kOther); });
    holder("a worn part", [](MaterialHandle_C m) { SkinnedDrawCommand d; d.material = m; Renderer_SceneAddSkinned(kAvatar, 1, &d); },
           [] { Renderer_SceneRemoveSkinned(kAvatar); });
    holder("a part taken out since the last frame",
           [](MaterialHandle_C m) {
               const DrawCommand d = part(m, 0);
               frame([&] { Renderer_SceneAdd(kOther, &d); });
               Renderer_SceneRemove(kOther);
           },
           [] { frame(); });
    records("worn records of this frame", g_skinInputs);
    records("worn records awaiting their splice", g_skPending);
    records("worn records put aside", g_skOvlKeep);
    records("worn records of the shadow build", g_shadowSkinInputs);
    records("worn records of the own list", g_skinInputsOwn);
    holder("an avatar that does not change",
           [](MaterialHandle_C m) { SkinInputRec r{}; r.faceMaterial[0] = m; g_skRetainRecs[77].emplace_back(r, UUID128{}, (uint8_t)0); },
           [] { g_skRetainRecs.erase(77); });
    holder("the decision for a worn mesh", [](MaterialHandle_C m) { g_riggedDecisions[77].faceMaterial[A2_MAX_FACES - 1] = m; },
           [] { g_riggedDecisions.erase(77); });
    holder("the shadow feed's own draws", [](MaterialHandle_C m) { DrawCommand_C d{}; d.material = m; g_shadowSourceDraws.push_back(d); },
           [] { g_shadowSourceDraws.pop_back(); });
    holder("an animated copy", [](MaterialHandle_C m) { texanim_rt::copies[77].base = m; }, [] { texanim_rt::copies.erase(77); });

    // The tables that follow the list.
    const MaterialHandle_C drawn = colour(next++), loose = colour(next++);
    const DrawCommand d = part(drawn, 0);
    Renderer_SceneAdd(kOther, &d);
    g_skMatCache[1].handle = drawn;
    g_skMatCache[2].handle = loose;
    g_skMatCache[3].handle = 0;
    g_skMatCache[4].handle = g_fallbackMaterial;
    const uint32_t emptyColour = next++;
    colour(emptyColour);
    for (auto& kv : g_materialCache)
        if (kv.second.mat != drawn && kv.second.mat != loose) kv.second.mat = 0;   /* as if the pool had been full */
    g_shadowSourceDraws.push_back(DrawCommand_C{});   /* a part drawn with "none": zeros must go all the same */
    matSweepRun(0);
    g_shadowSourceDraws.pop_back();
    row(g_skMatCache.count(1) && !g_skMatCache.count(2) && !g_skMatCache.count(3) && g_skMatCache.count(4),
        "part -> number: a drawn one and the shared one stay, a loose one and a zero go");
    row(colour(emptyColour) != 0, "a colour that got no material (pool full) gets one after the sweep");
    size_t keys = 0;
    for (const auto& kv : g_matByTex) keys += kv.second.size();
    row(keys == g_materialCache.size(), "texture -> colours holds what the list holds: %zu of %zu", keys, g_materialCache.size());
    g_skMatCache.clear();
    Renderer_SceneRemove(kOther);
}
#endif

}  // namespace

int main() {
    _putenv_s("OPENGIRL_EVICT_HOLD", "0");   /* the test's texture has no entry in the texture manager */
    _putenv_s("OPENGIRL_MATCACHE_CAP", "100000");   /* the normal size; being set, it turns the engine's own witness on */
#ifndef MATSWEEP_OLD_CODE
    ruleRows();
#endif
    HWND hwnd = nullptr;
    if (!startEngine(hwnd)) {
        printf("MATERIAL-SWEEP-SELFTEST REFUSED: no engine (Vulkan device, shaders folder?)\n");
        return 2;
    }
    for (int i = 0; i < 4; ++i) frame();
    colourRows("one still part", 0, 0);
#ifndef MATSWEEP_OLD_CODE
    row(matsweep::kCap + matsweep::kCap / 8 < renderer_get_descriptor_set_max(),
        "the card's pool (%u) has room for the cap and the eighth", renderer_get_descriptor_set_max());
    colourRows("25,000 still parts, made between the colours", 0x100000, 25000);
    holderRows();
#endif
    printf("MATERIAL-SWEEP-SELFTEST %s (%d rows, %d failed)\n", g_failed ? "FAIL" : "PASS", g_rows, g_failed);
    fflush(stdout);
    TerminateProcess(GetCurrentProcess(), g_failed ? 1 : 0);   /* row 92: no exit through loaded drivers */
    return 1;
}
