// material_pool_full_selftest.cpp - [POOLFULL] (2026-12-22). The card's pool holds 131,072 materials. When it is full, a
// request gets "none" and the part stays invisible until there is room again: the viewer does not close, the refusals use
// nothing up, and nobody keeps "none" as a finished material. The rows:
//   A the rules, pure: which answers of a driver mean "the pool is full", and how the descriptors of a layout are counted;
//   B the pool holds exactly as many materials as it says (a driver that counts exactly shows it, AMD's does);
//   C 1,000 refusals take nothing;   D one log line per filling, not one per part;   G freed places can be used again;
//   E parts in the world (a texture; a PBR face with a plain colour, which has no texture to go by; a moving texture, which
//     stands still meanwhile), F a worn part: not drawn while the pool is full, asked again and drawn once there is room;
//   H a driver that says "full" long before our own count does.
// draw_builder.cpp is part of this file, so that its own tables can be read. Needs a Vulkan device and the "shaders" folder
// in the current directory; the window stays hidden. stderr goes to the file named below, row D counts its lines.
// Exit 0 = PASS, 1 = FAIL, 2 = no engine (nothing tested). The code before the fix ends in B: "Vulkan error -1000069000".
#include "../draw_builder.cpp"
#include "../scene_descriptor_budget.h"

#include <windows.h>
#include <cstdarg>
#include <set>

// The driver's answer, or "full" when a row wants that: a driver may say so before our own count is at its end.
static bool g_driverSaysFull = false;
extern "C" VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice device, const VkDescriptorSetAllocateInfo* info,
                                                                   VkDescriptorSet* sets) {
    static const auto real = reinterpret_cast<PFN_vkAllocateDescriptorSets>(
        reinterpret_cast<void*>(GetProcAddress(GetModuleHandleW(L"vulkan-1.dll"), "vkAllocateDescriptorSets")));
    return g_driverSaysFull ? VK_ERROR_OUT_OF_POOL_MEMORY : real(device, info, sets);
}

namespace {

const char* const kErrFile = "material_pool_full_stderr.txt";
int g_rows = 0, g_failed = 0;

void row(bool ok, const char* fmt, ...) {
    ++g_rows;
    if (!ok) ++g_failed;
    printf("POOLFULL %s ", ok ? "ok  " : "FAIL");
    va_list ap;
    va_start(ap, fmt);
    vprintf(fmt, ap);
    va_end(ap);
    printf("\n");
    fflush(stdout);
}

uint32_t errLines(const char* what) {
    fflush(stderr);
    uint32_t n = 0;
    char line[1024];
    FILE* f = fopen(kErrFile, "r");
    while (f && fgets(line, sizeof(line), f)) n += strstr(line, what) != nullptr;
    if (f) fclose(f);
    return n;
}

struct Counts { uint64_t alive, sets, places, refused; };
Counts counts() {
    uint64_t n[4] = {};
    Renderer_MaterialPoolCounts(n);
    return { n[0], n[1], n[2], n[3] };
}
bool level(const Counts& a, const Counts& b) { return a.alive == b.alive && a.sets == b.sets && a.places == b.places; }

// ---- A ------------------------------------------------------------------------------------------------------------
void ruleRows() {
    row(descriptorPoolSaysFull(VK_ERROR_OUT_OF_POOL_MEMORY) && descriptorPoolSaysFull(VK_ERROR_FRAGMENTED_POOL),
        "A the two answers about the pool mean \"full\"");
    row(!descriptorPoolSaysFull(VK_SUCCESS) && !descriptorPoolSaysFull(VK_ERROR_DEVICE_LOST) &&
            !descriptorPoolSaysFull(VK_ERROR_OUT_OF_HOST_MEMORY) && !descriptorPoolSaysFull(VK_ERROR_OUT_OF_DEVICE_MEMORY),
        "A a lost card and no memory are not \"full\": they still stop the viewer");
    VkDescriptorSetLayoutBinding b[4] = {};
    b[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    b[1].descriptorType = b[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    b[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    b[0].descriptorCount = b[2].descriptorCount = 1;
    b[1].descriptorCount = 4;
    b[3].descriptorCount = 16;
    row(layoutDescriptorCount(b, 4, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER) == 20 &&
            layoutDescriptorCount(b, 4, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER) == 1 &&
            layoutDescriptorCount(b, 4, VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE) == 0,
        "A a layout is counted with its arrays, one type at a time");
}

// ---- the engine ---------------------------------------------------------------------------------------------------
CameraParams g_cam;
BufferHandle g_vb = INVALID_BUFFER, g_ib = INVALID_BUFFER;
UUID128      g_worldTex{}, g_wornTex{}, g_movingTex{}, g_plainMat{};
CSceneObject g_part{}, g_plain{}, g_moving{};   // parts 7, 8 and 9 of the world
uint32_t     g_frame = 0;

bool startEngine(HWND& hwnd) {
    WNDCLASSW wc{};
    wc.lpfnWndProc = DefWindowProcW;
    wc.hInstance = GetModuleHandleW(nullptr);
    wc.lpszClassName = L"OpenGirlMaterialPoolFullSelftest";
    RegisterClassW(&wc);
    hwnd = CreateWindowExW(0, wc.lpszClassName, L"material pool full", WS_POPUP, 0, 0, 640, 360, nullptr, nullptr, wc.hInstance, nullptr);
    if (!hwnd) return false;
    RendererConfig config;
    config.windowHandle = hwnd;
    config.width = 640;
    config.height = 360;
    Renderer_Init(config);
    if (Renderer_GetDescriptorSetMax() == 0) return false;
    Renderer_SetHasExternalUI(true);

    // From (0, 0, 10) towards the origin, 50 degrees, near 0.1, far 100 (reversed depth, y down).
    g_cam.viewMatrix[0] = g_cam.viewMatrix[5] = g_cam.viewMatrix[10] = g_cam.viewMatrix[15] = 1.0f;
    g_cam.viewMatrix[14] = -10.0f;
    g_cam.projMatrix[0] = 2.1445f * 360.0f / 640.0f;
    g_cam.projMatrix[5] = -2.1445f;
    g_cam.projMatrix[10] = 0.1f / 99.9f;
    g_cam.projMatrix[11] = -1.0f;
    g_cam.projMatrix[14] = 10.0f / 99.9f;
    g_cam.position[2] = 10.0f;

    const PBRVertex v[3] = { { { -0.5f, -0.5f, 0 }, { 0, 0, 1 }, { 0, 1 }, { 1, 0, 0, 1 } },
                             { { 0.5f, -0.5f, 0 }, { 0, 0, 1 }, { 1, 1 }, { 1, 0, 0, 1 } },
                             { { 0.5f, 0.5f, 0 }, { 0, 0, 1 }, { 1, 0 }, { 1, 0, 0, 1 } } };
    const uint16_t idx[3] = { 0, 1, 2 };
    g_vb = Renderer_CreateBuffer(BufferType::Vertex, sizeof(v), v);
    g_ib = Renderer_CreateBuffer(BufferType::Index, sizeof(idx), idx);

    engine_draw_builder_init(Renderer_CreateMaterial(MaterialParams{}));
    const unsigned char white[4] = { 255, 255, 255, 255 };
    g_worldTex.d[0] = 0x51;
    g_wornTex.d[0] = 0x52;
    g_movingTex.d[0] = 0x53;
    g_plainMat.d[0] = 0x54;
    g_worldTex.d[15] = g_wornTex.d[15] = g_movingTex.d[15] = g_plainMat.d[15] = 0x01;
    g_textureCache[g_movingTex] = Renderer_CreateTexture(1, 1, white);
    g_textureCache[g_worldTex] = Renderer_CreateTexture(1, 1, white);
    g_textureCache[g_wornTex] = Renderer_CreateTexture(1, 1, white);
    Renderer_SceneSetEnabled(true);
    return true;
}

// One frame in the viewer's order.
void frame() {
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
    Renderer_EndFrame();
    Renderer_CallerMutationBarrier("selftest");
}

// ---- the parts of E ------------------------------------------------------------------------------------------------
CTextureEntry face(const UUID128& tex, float red) {
    CTextureEntry te{};
    memcpy(te.teID, tex.d, 16);
    te.colorR = red;
    te.colorG = te.colorB = te.colorA = te.scaleS = te.scaleT = 1.0f;
    return te;
}

// What the static build does with a one-face part: 1 = a draw, 0 = skipped.
uint32_t drawPart(const CSceneObject& part, DrawCommand_C& dc) {
    float model[16] = {};
    model[0] = model[5] = model[10] = model[15] = 1.0f;
    uint32_t n = 0;
    emitSingleDraw(&dc, n, 1, g_vb, g_ib, 3, part, model, 0.0f, 0.0f, 0.0f, 1.0f, StaticLinkSnapshot{});
    return n;
}

// One prim with one face, far outside the drawing distance: only the rows draw it (drawPart), not frame().
CSceneObject worldPart(uint32_t lid, const UUID128& tex, float red) {
    CSceneObject part{};
    part.localId = lid;
    part.fullId[0] = (uint8_t)lid;
    part.fullId[15] = 0x77;
    part.pcode = 9;
    part.posX = part.posY = part.posZ = 5000.0f;
    part.faceCount = part.texIdCount = 1;
    memcpy(part.textureIDs[0], tex.d, 16);
    part.faceData[0] = face(tex, red);
    return part;
}

void makeParts() {
    g_part = worldPart(7, g_worldTex, 0.25f);
    g_moving = worldPart(9, g_movingTex, 0.75f);
    g_plain = worldPart(8, UUID128{}, 1.0f);   // no texture at all: the PBR material below is a plain colour
    g_plain.renderMaterialCount = 1;
    memcpy(g_plain.renderMaterialUUIDs[0], g_plainMat.d, 16);
    GltfMatC plain{};
    plain.core.baseColorFactor[0] = 0.8f;
    plain.core.baseColorFactor[3] = plain.core.roughnessFactor = 1.0f;
    plain.core.alphaCutoff = 0.5f;
    g_gltfMatTable[g_plainMat] = plain;
    scene_insert(&g_part);
    scene_insert(&g_plain);
    scene_insert(&g_moving);
}

// The part's texture begins to move (llSetTextureAnim: on, loop, smooth, all faces).
void startMoving(const CSceneObject& part) {
    texanim_rt::Op op;
    op.lid = part.localId;
    memcpy(op.uuid, part.fullId, 16);
    const float slow = 0.1f, whole = 1.0f;
    op.bytes[0] = texanim::ON | texanim::LOOP | texanim::SMOOTH;
    op.bytes[1] = 0xFF;
    op.bytes[2] = op.bytes[3] = 1;
    memcpy(op.bytes + 8, &whole, 4);
    memcpy(op.bytes + 12, &slow, 4);
    op.epoch = texanim_rt::tableEpoch;
    op.ns = texanim_rt::nowNs();
    std::vector<texanim_rt::Op> ops{ op };
    std::lock_guard<std::mutex> lk(texanim_rt::mu);
    texanim_rt::applyIntakeLocked(ops);
}

// ---- B, C, D, G ---------------------------------------------------------------------------------------------------
// Materials until the engine says "none" (or twice the pool, so that a pool without an end shows as a wrong number).
void fill(std::vector<MaterialHandle>& made) {
    for (uint32_t i = 0; i < 2 * Renderer_GetDescriptorSetMax(); ++i) {
        const MaterialHandle m = Renderer_CreateMaterial(MaterialParams{});
        if (m == INVALID_MATERIAL) return;
        made.push_back(m);
    }
}

void freeSome(std::vector<MaterialHandle>& made, size_t n) {
    Renderer_CallerMutationBarrier("selftest");
    for (; n > 0 && !made.empty(); --n) {
        Renderer_DestroyMaterial(made.back(), true);
        made.pop_back();
    }
}

void poolRows(std::vector<MaterialHandle>& made) {
    const uint32_t max = Renderer_GetDescriptorSetMax();
    const Counts start = counts();
    fill(made);
    const Counts full = counts();
    row(max == 131072 && start.sets + made.size() == max && full.sets == max,
        "B the pool says %u: %llu were in use, %zu came, then none", max, (unsigned long long)start.sets, made.size());

    uint32_t some = 0;
    for (int i = 0; i < 1000; ++i) some += Renderer_CreateMaterial(MaterialParams{}) != INVALID_MATERIAL;
    const Counts after = counts();
    row(some == 0 && after.refused == full.refused + 1000, "C 1,000 more requests: %u got a material, %llu refusals counted", some,
        (unsigned long long)(after.refused - full.refused));
    row(level(after, full), "C they took nothing: materials %+lld, sets %+lld, places in the uniform buffers %+lld",
        (long long)(after.alive - full.alive), (long long)(after.sets - full.sets), (long long)(after.places - full.places));
    row(errLines("[POOLFULL] no room") == 1 && errLines("90% full") == 1,
        "D log lines so far: \"no room\" %u, \"90%% full\" %u (one each)", errLines("[POOLFULL] no room"), errLines("90% full"));

    freeSome(made, 100);
    const size_t had = made.size();
    fill(made);
    row(made.size() == had + 100 && level(counts(), full), "G 100 freed, %zu new ones came, then none again", made.size() - had);
}

// ---- E, F ---------------------------------------------------------------------------------------------------------
bool alive(MaterialHandle_C m) {
    TexAnimBaseInfo info{};
    return m != 0 && Renderer_TexAnimReadBase(m, &info);
}

uint32_t zerosInList() {
    uint32_t n = 0;
    for (const auto& kv : g_materialCache) n += kv.second.mat == 0;
    return n;
}

// The parts the viewer is told to build again, asked the way it asks once a frame (this empties the list).
std::set<uint32_t> toldToBuild() {
    uint32_t lids[256] = {}, total = 0;
    const uint32_t n = std::min(engine_nr_ready_fan_owners(lids, 256, &total), 256u);
    return std::set<uint32_t>(lids, lids + n);
}

void partRows(std::vector<MaterialHandle>& made, MaterialHandle_C movingStill) {
    SkinnedMaterialRecipe worn{};
    memcpy(worn.selectedUUID, g_wornTex.d, 16);
    memcpy(worn.effectiveUUID, g_wornTex.d, 16);
    worn.te = face(g_wornTex, 0.5f);
    worn.hasTE = 1;
    worn.canonicalKey = worn.internKey = 0x0F011F0110ULL;
    DrawCommand_C dc{};

    // The pool is full.
    const size_t before = g_materialCache.size();
    const uint32_t drawnFull = drawPart(g_part, dc);
    row(drawnFull == 0 && g_materialCache.size() == before && zerosInList() == 0,
        "E full pool, a part in the world with a new colour: draws %u, kept in the list %zu (as \"none\": %u)", drawnFull,
        g_materialCache.size() - before, zerosInList());
    const uint32_t plainFull = drawPart(g_plain, dc);
    row(plainFull == 0 && g_materialCache.size() == before, "E full pool, a part with a plain PBR colour: draws %u", plainFull);
    startMoving(g_moving);
    const uint32_t movingFull = drawPart(g_moving, dc);
    row(movingFull == 1 && dc.material == movingStill, "E full pool, a part whose texture begins to move: draws %u, %s", movingFull,
        dc.material == movingStill ? "it stands still" : "NOT its still picture");
    const size_t before2 = g_materialCache.size();
    const uint32_t zeros2 = zerosInList();
    const MaterialHandle_C wornFull = materializeSkinnedMaterialProduction(worn, g_part, 0);
    row(wornFull == 0 && g_materialCache.size() == before2 && zerosInList() == zeros2,
        "F full pool, a worn part: material %llu, kept in the list %zu (as \"none\": %u)", (unsigned long long)wornFull,
        g_materialCache.size() - before2, zerosInList() - zeros2);
    g_skMatCache[1].handle = 0;   /* the worn part's own memo of the answer, and that of another part */
    g_skMatCache[2].handle = made.front();
    toldToBuild();
    g_skMatEventInbox.clear();
    frame();
    frame();
    // Not part 7: a part that is not drawn and has a texture asks every second frame, as it did before (g_texSkipPending;
    // it does not here, the texture manager does not know the test's textures).
    const std::set<uint32_t> quiet = toldToBuild();
    row(!quiet.count(8) && !quiet.count(9) && g_skMatEventInbox.empty(),
        "E F as long as there is no room the plain colour, the moving texture and the avatar are not asked again");

    // 100 materials are freed.
    freeSome(made, 100);
    std::set<uint32_t> asked;
    uint32_t frames = 0;
    while (frames < 5 && !(asked.count(7) && asked.count(8) && asked.count(9))) {
        frame();
        ++frames;
        const std::set<uint32_t> now = toldToBuild();
        asked.insert(now.begin(), now.end());
    }
    row(asked.count(7) && frames <= 2, "E room again: the part with a texture is asked again: %s, after %u frame(s)",
        asked.count(7) ? "yes" : "NO", frames);
    row(asked.count(8), "E room again: the part with a plain PBR colour is asked again: %s", asked.count(8) ? "yes" : "NO");
    row(asked.count(9), "E room again: the part with the moving texture is asked again: %s", asked.count(9) ? "yes" : "NO");
    const uint32_t drawnRoom = drawPart(g_part, dc);
    row(drawnRoom == 1 && alive(dc.material), "E it is drawn again: draws %u, material %llu", drawnRoom, (unsigned long long)dc.material);
    const uint32_t plainRoom = drawPart(g_plain, dc);
    row(plainRoom == 1 && alive(dc.material), "E the plain colour is drawn again: draws %u, material %llu", plainRoom,
        (unsigned long long)dc.material);
    const uint32_t movingRoom = drawPart(g_moving, dc);
    row(movingRoom == 1 && alive(dc.material) && dc.material != movingStill, "E the texture moves: draws %u, material %llu, still %llu",
        movingRoom, (unsigned long long)dc.material, (unsigned long long)movingStill);
    const auto event = g_skMatEventInbox.find(SkMatAssetEvent{ g_wornTex, SKMA_TEXTURE });
    const bool told = event != g_skMatEventInbox.end() && (event->second.reasons & SKMR_MATERIAL_MINT) != 0;
    row(told && !g_skMatCache.count(1) && g_skMatCache.count(2),
        "F room again: the avatar is told: %s; the memo of \"none\" is %s, the other one is %s", told ? "yes" : "NO",
        g_skMatCache.count(1) ? "STILL THERE" : "gone", g_skMatCache.count(2) ? "kept" : "LOST");
    const MaterialHandle_C wornRoom = materializeSkinnedMaterialProduction(worn, g_part, 0);
    row(alive(wornRoom), "F the worn part has a material: %llu", (unsigned long long)wornRoom);
    matNoteRefused(g_worldTex.d);   // "none" for another reason: the pool has refused nobody since
    frame();
    frame();
    row(!toldToBuild().count(7), "E a part that gets \"none\" for another reason is not asked in every frame from now on");
    g_matRefused.clear();
    g_skMatCache.clear();
}

// ---- D once more --------------------------------------------------------------------------------------------------
void secondFilling(std::vector<MaterialHandle>& made) {
    row(errLines("[POOLFULL] no room") == 1 && errLines("[POOLFULL] room again") == 0,
        "D still the same filling: \"no room\" %u, \"room again\" %u", errLines("[POOLFULL] no room"), errLines("[POOLFULL] room again"));
    freeSome(made, Renderer_GetDescriptorSetMax() / 10 + 200);   /* below the 90 % */
    fill(made);
    row(errLines("[POOLFULL] no room") == 2 && errLines("[POOLFULL] room again") == 1,
        "D below 90 %% and full once more: \"no room\" %u, \"room again\" %u", errLines("[POOLFULL] no room"),
        errLines("[POOLFULL] room again"));
}

// ---- H ------------------------------------------------------------------------------------------------------------
void earlyDriver(std::vector<MaterialHandle>& made) {
    freeSome(made, Renderer_GetDescriptorSetMax() / 2);
    const uint32_t full = errLines("[POOLFULL] no room"), room = errLines("[POOLFULL] room again");
    const Counts half = counts();
    uint32_t some = 0;
    g_driverSaysFull = true;
    for (int i = 0; i < 100; ++i) some += Renderer_CreateMaterial(MaterialParams{}) != INVALID_MATERIAL;
    g_driverSaysFull = false;
    row(some == 0 && level(counts(), half), "H the driver says \"full\" at %llu of %u: 100 requests, %u got a material, nothing taken",
        (unsigned long long)half.sets, Renderer_GetDescriptorSetMax(), some);
    row(errLines("[POOLFULL] no room") == full + 1 && errLines("[POOLFULL] room again") == room + 1,
        "H log lines for the 100: \"no room\" %u, \"room again\" (from the filling before) %u",
        errLines("[POOLFULL] no room") - full, errLines("[POOLFULL] room again") - room);
    const MaterialHandle m = Renderer_CreateMaterial(MaterialParams{});
    row(m != INVALID_MATERIAL, "H the driver has room again: material %llu", (unsigned long long)m);
    if (m != INVALID_MATERIAL) made.push_back(m);
}

}  // namespace

int main() {
    _putenv_s("OPENGIRL_EVICT_HOLD", "0");   /* the test's textures have no entry in the texture manager */
    if (!freopen(kErrFile, "w", stderr)) {
        printf("POOLFULL-SELFTEST REFUSED: cannot write %s\n", kErrFile);
        return 2;
    }
    setvbuf(stderr, nullptr, _IONBF, 0);
    ruleRows();
    HWND hwnd = nullptr;
    if (!startEngine(hwnd)) {
        printf("POOLFULL-SELFTEST REFUSED: no engine (Vulkan device, shaders folder?)\n");
        return 2;
    }
    for (int i = 0; i < 4; ++i) frame();
    makeParts();
    DrawCommand_C still{};
    const bool standing = drawPart(g_moving, still) == 1 && alive(still.material);
    row(standing, "E before: the part whose texture will move is drawn, material %llu", (unsigned long long)still.material);
    std::vector<MaterialHandle> made;
    poolRows(made);
    partRows(made, still.material);
    secondFilling(made);
    earlyDriver(made);
    printf("POOLFULL-SELFTEST %s (%d rows, %d failed)\n", g_failed ? "FAIL" : "PASS", g_rows, g_failed);
    fflush(stdout);
    TerminateProcess(GetCurrentProcess(), g_failed ? 1 : 0);   /* row 92: no exit through loaded drivers */
    return 1;
}
