// [UITEX] lane-HUNTC 2026-12-21: when the UI's descriptor pool is full, ImGui_ImplVulkan_AddTexture must return no
// texture and write nothing. Unpatched ImGui writes into the null set, which crashed the AMD driver (e530cfa1a), and the
// World Map could fill the pool in one session. Also checks that a freed set can be used again, and the engine's list of
// UI pictures (ui_pictures.h): which set a picture is drawn with, and when a destroyed one is freed.
// No GPU and no window: ImGui's Vulkan backend gets its functions from the stubs below.
// Run anywhere: ui-texture-pool-selftest.exe -> "ui-texture-pool-selftest: PASS", exit 0.
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <map>
#include "handle_pool.h"
#include "ui_pictures.h"

static uint32_t g_setsLeft = 4;
static uint64_t g_lastSet = 0x1000;
static int g_nullWrites = 0;
static std::map<VkDescriptorSet, VkImageView> g_viewOf;   // what each set shows; a freed set is gone

static VKAPI_ATTR VkResult VKAPI_CALL okStub() { return VK_SUCCESS; }

static VKAPI_ATTR VkResult VKAPI_CALL allocateSets(VkDevice, const VkDescriptorSetAllocateInfo*, VkDescriptorSet* out) {
    if (g_setsLeft == 0) {
        *out = VK_NULL_HANDLE;   // the Vulkan spec: on failure every returned set is null
        return VK_ERROR_OUT_OF_POOL_MEMORY;
    }
    --g_setsLeft;
    *out = (VkDescriptorSet)(g_lastSet += 0x10);
    return VK_SUCCESS;
}

static VKAPI_ATTR void VKAPI_CALL updateSets(VkDevice, uint32_t n, const VkWriteDescriptorSet* w, uint32_t,
                                             const VkCopyDescriptorSet*) {
    for (uint32_t i = 0; i < n; ++i) {
        if (w[i].dstSet == VK_NULL_HANDLE) ++g_nullWrites;   // the real driver reads through it here
        else g_viewOf[w[i].dstSet] = w[i].pImageInfo->imageView;
    }
}

static VKAPI_ATTR VkResult VKAPI_CALL freeSets(VkDevice, VkDescriptorPool, uint32_t n, const VkDescriptorSet* sets) {
    g_setsLeft += n;
    for (uint32_t i = 0; i < n; ++i) g_viewOf.erase(sets[i]);
    return VK_SUCCESS;
}

static PFN_vkVoidFunction loadStub(const char* name, void*) {
    if (!strcmp(name, "vkAllocateDescriptorSets")) return (PFN_vkVoidFunction)allocateSets;
    if (!strcmp(name, "vkUpdateDescriptorSets")) return (PFN_vkVoidFunction)updateSets;
    if (!strcmp(name, "vkFreeDescriptorSets")) return (PFN_vkVoidFunction)freeSets;
    return (PFN_vkVoidFunction)okStub;
}

static int g_failed = 0;
static void check(bool ok, const char* what) {
    printf("%s %s\n", ok ? "ok  " : "FAIL", what);
    if (!ok) ++g_failed;
}

int main() {
    ImGui::CreateContext();
    ImGui_ImplVulkan_LoadFunctions(VK_API_VERSION_1_2, loadStub);
    ImGui_ImplVulkan_InitInfo info = {};
    info.ApiVersion = VK_API_VERSION_1_2;
    info.Instance = (VkInstance)(uintptr_t)1;
    info.PhysicalDevice = (VkPhysicalDevice)(uintptr_t)1;
    info.Device = (VkDevice)(uintptr_t)1;
    info.Queue = (VkQueue)(uintptr_t)1;
    info.DescriptorPool = (VkDescriptorPool)(uintptr_t)1;
    info.MinImageCount = info.ImageCount = 2;
    info.PipelineInfoMain.RenderPass = (VkRenderPass)(uintptr_t)1;
    ImGui_ImplVulkan_Init(&info);

    auto add = [] {
        return ImGui_ImplVulkan_AddTexture((VkSampler)(uintptr_t)1, (VkImageView)(uintptr_t)1,
                                           VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
    };
    const uint32_t room = g_setsLeft;
    VkDescriptorSet first = VK_NULL_HANDLE;
    bool all = room > 0;
    for (uint32_t i = 0; i < room; ++i) {
        VkDescriptorSet s = add();
        if (i == 0) first = s;
        all = all && s != VK_NULL_HANDLE;
    }
    check(all, "every texture gets a set while the pool has room");
    check(add() == VK_NULL_HANDLE, "a full pool gives no texture");
    check(g_nullWrites == 0, "a full pool never writes into a null set");
    ImGui_ImplVulkan_RemoveTexture(first);
    check(add() != VK_NULL_HANDLE, "a freed set is used again");

    // ui_pictures.h: `load` is what the viewer does with a new picture, `draw` what UI_DRAW_IMAGE does with its id.
    g_setsLeft = 40;
    UiPictures pictures;
    HandlePool<int, HandleType::Texture> textures;   // the engine's own handle numbers
    uint64_t recording = 100, completed = 98;        // the frame stamps: two frames in flight
    std::map<TextureHandle, VkImageView> viewOfTexture;
    uint64_t nextView = 0x9000;
    auto load = [&] {
        TextureHandle h = textures.allocate();
        viewOfTexture[h] = (VkImageView)(nextView += 0x10);
        pictures.add(h);
        return h;
    };
    auto draw = [&](TextureHandle h) {
        VkImageView view = textures.get(h) ? viewOfTexture[h] : VK_NULL_HANDLE;
        return pictures.setFor(h, view, (VkSampler)(uintptr_t)1, recording);
    };
    int destroyed = 0;
    auto freeSome = [&](uint32_t max) {
        return pictures.freeFinished(completed, max, [&](TextureHandle h) { textures.free(h); ++destroyed; });
    };

    TextureHandle a = load();
    VkDescriptorSet setA = draw(a);
    check(setA != VK_NULL_HANDLE && g_viewOf[setA] == viewOfTexture[a], "a picture is drawn with its own view");
    check(draw(a) == setA, "drawn again, it keeps its set");

    // Envy's case: another path destroys the texture, and its number comes back for a new one.
    textures.free(a);
    check(draw(a) == VK_NULL_HANDLE, "a texture destroyed behind our back is not drawn");
    TextureHandle b = load();
    const VkDescriptorSet setB = draw(b);
    const VkImageView viewB = viewOfTexture[b];
    textures.free(b);
    int uses = 0;
    TextureHandle again;
    do {   // the slot's 16-bit generation runs through until the same number returns
        again = textures.allocate();
        ++uses;
        if (again != b) textures.free(again);
    } while (again != b && uses < 200000);
    check(again == b && uses == 65536, "a handle number returns after 65536 uses of its slot");
    viewOfTexture[again] = (VkImageView)(nextView += 0x10);
    pictures.add(again);
    const VkDescriptorSet setAgain = draw(again);
    check(setAgain != VK_NULL_HANDLE && setAgain != setB && g_viewOf[setAgain] == viewOfTexture[again] &&
              g_viewOf[setAgain] != viewB, "a used-again number gets a fresh set for the new view");
    check(g_viewOf.count(setA) && g_viewOf.count(setB), "the old sets stay while the GPU may use them");
    completed = recording;
    freeSome(20);
    check(!g_viewOf.count(setA) && !g_viewOf.count(setB) && draw(again) == setAgain, "then they are given back");

    // A trim of the map: 30 tiles go. The viewer still resubmits its old list with them.
    std::vector<TextureHandle> tiles;
    for (int i = 0; i < 30; ++i) tiles.push_back(load());
    for (TextureHandle h : tiles) draw(h);
    recording = 200; completed = 198;
    int taken = 0, drawn = 0;
    for (TextureHandle h : tiles) taken += pictures.retire(h, recording);
    check(taken == 30, "a destroyed picture is taken over");
    for (TextureHandle h : tiles) drawn += draw(h) != VK_NULL_HANDLE;
    check(drawn == 0, "an old list draws no destroyed picture");
    destroyed = 0;
    completed = 199;
    check(freeSome(20) == 0 && destroyed == 0, "nothing is freed before the GPU has finished the last frame with it");
    completed = 200;
    check(freeSome(20) == 20 && destroyed == 20, "at most 20 a frame");
    check(freeSome(20) == 10 && destroyed == 30 && !pictures.waiting(), "the rest the next frame");
    check(!pictures.retire(textures.allocate(), recording), "a texture that is no picture stays with the caller");

    // A full pool: not drawn, and the same id draws as soon as a set is free.
    while (g_setsLeft > 0) draw(load());
    const TextureHandle late = load();
    check(draw(late) == VK_NULL_HANDLE && g_nullWrites == 0, "with a full pool a picture is not drawn");
    pictures.retire(again, recording);
    freeSome(20);
    check(draw(late) != VK_NULL_HANDLE, "it is drawn once a set is free");

    printf("ui-texture-pool-selftest: %s\n", g_failed ? "FAIL" : "PASS");
    fflush(stdout);
    return g_failed ? 1 : 0;
}
