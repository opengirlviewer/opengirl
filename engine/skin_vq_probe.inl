#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
// skin_vq_probe.inl -- VQUANT pixel probe. DIAGNOSTIC, default OFF (OPENGIRL_SKIN_VQ_PROBE=1),
// under CLAUDE.md's diagnostic exception; it never runs in a play kit. Included once, at the end
// of vk_engine.cpp, like skin_pos16_pixel_probe.inl (whose re-render loop this reuses).
//
// WHAT IT MEASURES. One frozen frame, re-rendered in the same process:
//   A   production       -- skinned VBs hold the packed GPU record (skin_vertex_gpu.h)
//   B   reference        -- every drawn skinned VB rebound to its TWIN (the decoded 84 B records,
//                           kept CPU-side by the probe and uploaded to host-visible buffers for
//                           this sample) and drawn with the legacy-input pipeline clones
//   A2  production again -- A/A: must be 0 px, or the frame is not re-renderable and B is void
//   N   NEGCTL           -- the reference arm with every twin bound ONE RECORD LATE (vertex i reads
//                           record i+1 of its own mesh; a zeroed pad record follows each twin): must
//                           differ, or no skinned pixel was exercised. Every read stays in bounds.
//                           (v1, 84 B twins at the packed stride, faulted BoxName's iGPU -- lane M 10-02.)
//   A3  production       -- restores the image that is then presented
// B vs A is the gate: differing pixels (any channel >= 1 LSB) and pixels at CIEDE2000 >= 1, as
// a fraction of the frame. Same frame, same state, same process: the ONLY difference between A
// and B is the vertex format. The probe also prints the load gate (AVWAIT census) and refuses
// to count a sample in which any drawn skinned VB lacks a twin (never a silent subset).
//
// COST. Twins are CPU memory (84 B per live skinned vertex), never atlas bytes, so a probe leg
// carries production atlas pressure. Probe legs run with OPENGIRL_VBMERGE forced 0 (a bind
// offset alone selects a twin); both arms render unmerged.

void avatarWaitLastCensus(uint64_t& frame, uint32_t& waiting, uint32_t& total, uint32_t& notreq, uint32_t& drawn);

// lane M 10-02: twin binds actually performed, per probe mode (1 reference, 2 NEGCTL). On 10-02 the NEGCTL arm
// read 0 differing px on every BoxName sample (it fired ~2 M px on 09-22); these counts say whether mode 2 reached the
// bind at all. Render thread only (the probe's own inline re-render).
static uint64_t g_vqTwinBindsByMode[3] = {0, 0, 0};

bool VulkanEngine::vqProbeTwinBind(BufferHandle h, VkBuffer& buf, VkDeviceSize& off) {
    const int mode = skinVqProbeMode().load(std::memory_order_relaxed);
    if (mode == 0) return false;
    auto it = _vqProbeBinds.find(h);
    if (it == _vqProbeBinds.end()) { ++_vqProbeMissingBinds; return false; }
    if (mode >= 1 && mode <= 2) ++g_vqTwinBindsByMode[mode];
    // lane M 10-02, NEGCTL v2: the twin bound ONE RECORD LATE (vertex i reads record i+1 of the same mesh; the last
    // reads the zeroed pad record) under the legacy-input pipeline (skinVqSelect picks it for modes 1 and 2). Every
    // fetch stays inside valid twin data, so the arm cannot fault a GPU. The v1 NEGCTL (84 B twins at the packed
    // stride) read garbage joint indices; on BoxName's iGPU that arm's submission was silently dropped (its readback held
    // the poison pattern: maxAbs 165 = 0xA5 on every pixel, sidebar UI included).
    if (mode == 2) { buf = it->second.first; off = it->second.second + sizeof(SkinnedPBRVertex); return true; }
    buf = it->second.first;
    off = it->second.second;
    return true;
}

namespace vqprobe {
inline uint64_t envU(const char* name, uint64_t fallback) {
    const char* e = og_getenv(name);
    return (e && *e) ? std::strtoull(e, nullptr, 10) : fallback;
}
struct Lab { double L, a, b; };
inline double srgbToLinear(double c) { return c <= 0.04045 ? c / 12.92 : std::pow((c + 0.055) / 1.055, 2.4); }
inline double labF(double t) { return t > 216.0 / 24389.0 ? std::cbrt(t) : (24389.0 / 27.0 * t + 16.0) / 116.0; }
// Display-encoded sRGB in [0,1] -> CIELAB (D65).
inline Lab toLab(double r, double g, double b) {
    r = srgbToLinear(r); g = srgbToLinear(g); b = srgbToLinear(b);
    const double X = (0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.95047;
    const double Y = (0.2126729 * r + 0.7151522 * g + 0.0721750 * b);
    const double Z = (0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.08883;
    const double fx = labF(X), fy = labF(Y), fz = labF(Z);
    return {116.0 * fy - 16.0, 500.0 * (fx - fy), 200.0 * (fy - fz)};
}
// CIEDE2000 (Sharma, Wu, Dalal 2005), kL = kC = kH = 1.
inline double ciede2000(const Lab& x, const Lab& y) {
    const double pi = 3.14159265358979323846, d2r = pi / 180.0;
    const double C1 = std::hypot(x.a, x.b), C2 = std::hypot(y.a, y.b), Cm = 0.5 * (C1 + C2);
    const double Cm7 = std::pow(Cm, 7.0), G = 0.5 * (1.0 - std::sqrt(Cm7 / (Cm7 + 6103515625.0)));
    const double a1 = (1.0 + G) * x.a, a2 = (1.0 + G) * y.a;
    const double C1p = std::hypot(a1, x.b), C2p = std::hypot(a2, y.b);
    auto hue = [&](double bb, double aa) { if (bb == 0.0 && aa == 0.0) return 0.0; double h = std::atan2(bb, aa) / d2r; return h < 0 ? h + 360.0 : h; };
    const double h1 = hue(x.b, a1), h2 = hue(y.b, a2);
    const double dL = y.L - x.L, dC = C2p - C1p;
    double dh = 0.0;
    if (C1p * C2p != 0.0) { dh = h2 - h1; if (dh > 180.0) dh -= 360.0; else if (dh < -180.0) dh += 360.0; }
    const double dH = 2.0 * std::sqrt(C1p * C2p) * std::sin(dh * d2r / 2.0);
    const double Lm = 0.5 * (x.L + y.L), Cpm = 0.5 * (C1p + C2p);
    double hm = h1 + h2;
    if (C1p * C2p != 0.0) { if (std::fabs(h1 - h2) > 180.0) hm = (h1 + h2 < 360.0) ? hm + 360.0 : hm - 360.0; hm *= 0.5; }
    const double T = 1.0 - 0.17 * std::cos((hm - 30.0) * d2r) + 0.24 * std::cos(2.0 * hm * d2r)
                   + 0.32 * std::cos((3.0 * hm + 6.0) * d2r) - 0.20 * std::cos((4.0 * hm - 63.0) * d2r);
    const double dTheta = 30.0 * std::exp(-std::pow((hm - 275.0) / 25.0, 2.0));
    const double Cpm7 = std::pow(Cpm, 7.0), Rc = 2.0 * std::sqrt(Cpm7 / (Cpm7 + 6103515625.0));
    const double Sl = 1.0 + 0.015 * (Lm - 50.0) * (Lm - 50.0) / std::sqrt(20.0 + (Lm - 50.0) * (Lm - 50.0));
    const double Sc = 1.0 + 0.045 * Cpm, Sh = 1.0 + 0.015 * Cpm * T, Rt = -std::sin(2.0 * dTheta * d2r) * Rc;
    const double tl = dL / Sl, tc = dC / Sc, th = dH / Sh;
    return std::sqrt(tl * tl + tc * tc + th * th + Rt * tc * th);
}
// Swapchain texel -> display-encoded RGB in [0,1]. Returns false for formats it cannot read.
inline bool texel(VkFormat f, const uint8_t* p, double& r, double& g, double& b) {
    switch (f) {
    case VK_FORMAT_B8G8R8A8_UNORM: case VK_FORMAT_B8G8R8A8_SRGB:
        b = p[0] / 255.0; g = p[1] / 255.0; r = p[2] / 255.0; return true;
    case VK_FORMAT_R8G8B8A8_UNORM: case VK_FORMAT_R8G8B8A8_SRGB:
        r = p[0] / 255.0; g = p[1] / 255.0; b = p[2] / 255.0; return true;
    case VK_FORMAT_A2B10G10R10_UNORM_PACK32: {
        uint32_t v; std::memcpy(&v, p, 4);
        r = (v & 1023u) / 1023.0; g = ((v >> 10) & 1023u) / 1023.0; b = ((v >> 20) & 1023u) / 1023.0; return true; }
    case VK_FORMAT_A2R10G10B10_UNORM_PACK32: {
        uint32_t v; std::memcpy(&v, p, 4);
        b = (v & 1023u) / 1023.0; g = ((v >> 10) & 1023u) / 1023.0; r = ((v >> 20) & 1023u) / 1023.0; return true; }
    default: return false;
    }
}
} // namespace vqprobe

void VulkanEngine::runSkinVqPixelProbe(uint32_t imageIndex) {
    if (!skinVqProbeEnabled()) return;
    static const uint64_t maxSamples = vqprobe::envU("OPENGIRL_SKIN_VQ_PROBE_MAX", 4);
    static const uint64_t fromFrame  = vqprobe::envU("OPENGIRL_SKIN_VQ_PROBE_FROM", 1800);
    static const uint64_t spacing    = vqprobe::envU("OPENGIRL_SKIN_VQ_PROBE_EVERY", 600);
    static const uint64_t voidAt     = vqprobe::envU("OPENGIRL_SKIN_VQ_PROBE_VOID_AT", 7200);
    static const bool saveAll = [] { const char* e = og_getenv("OPENGIRL_SKIN_VQ_PROBE_SAVE"); return e && e[0] == '1'; }();
    static const std::string dir = [] { const char* e = og_getenv("OPENGIRL_SKIN_VQ_PROBE_DIR"); return std::string(e && *e ? e : "."); }();
    const uint64_t frame = _frameCount.load(std::memory_order_relaxed);
    if (_vqProbeSamples >= maxSamples || frame < fromFrame) return;
    if (_vqProbeLastFrame && frame < _vqProbeLastFrame + spacing) return;

    // Load gate (owner rule 09-22): count a sample only after the scene has fully loaded --
    // the last AVWAIT census has no avatar waiting. After OPENGIRL_SKIN_VQ_PROBE_VOID_AT the probe
    // still samples, but labels the sample loadgate=VOID.
    uint64_t censusF = 0; uint32_t waiting = 0, total = 0, notreq = 0, drawnAv = 0;
    avatarWaitLastCensus(censusF, waiting, total, notreq, drawnAv);
    const bool gateOk = censusF != 0 && waiting == 0 && total > 0;
    if (!gateOk && frame < voidAt) return;
    _vqProbeLastFrame = frame;

    VK_CHECK(vkWaitForFences(_ctx.device, 1, &_inFlightFences[_currentFrame], VK_TRUE, UINT64_MAX));

    // Every skinned VB this frame draws, and its twin.
    std::unordered_map<BufferHandle, ResourceManager::SkinVqTwin> twins;
    uint64_t skinnedDraws = 0, twinless = 0, countMismatch = 0;
    auto note = [&](BufferHandle h) {
        auto* b = _resources.getBuffer(h);
        if (!b) return;                       // unresolvable VB: the draw paths skip it too
        ++skinnedDraws;
        if (twins.count(h)) return;
        auto t = _resources.skinVqTwin(h);
        if (!t) { ++twinless; twins.emplace(h, nullptr); return; }
        if (t->size() != b->skinnedVerts) ++countMismatch;
        twins.emplace(h, std::move(t));
    };
    for (const auto& b : _skinnedOpaqueBatches) note(b.vertexBuffer);
    for (const auto& b : _skinnedTransparentBatches) note(b.vertexBuffer);
    for (const auto& b : _skinnedShadowBatches) note(b.vertexBuffer);
    for (const auto& b : _shadowFeedSkinnedBatches) note(b.vertexBuffer);   // lane M 10-02: master's shadow feed (post 09-22)

    // Upload the drawn twins into host-visible vertex buffers (<= 256 MiB each).
    struct Chunk { VkBuffer b{}; VkDeviceMemory m{}; void* p{}; VkDeviceSize used{}, cap{}; };
    std::vector<Chunk> chunks;
    const VkDeviceSize chunkCap = 256ull << 20;
    uint64_t twinBytes = 0;
    const auto uploadStart = std::chrono::steady_clock::now();
    _vqProbeBinds.clear();
    for (const auto& [h, t] : twins) {
        if (!t) continue;
        const VkDeviceSize bytes = VkDeviceSize(t->size()) * sizeof(SkinnedPBRVertex);
        const VkDeviceSize pad = sizeof(SkinnedPBRVertex);   // one ZERO record after each twin: the NEGCTL's shifted read stays in bounds
        if (chunks.empty() || chunks.back().used + bytes + pad > chunks.back().cap) {
            Chunk c; c.cap = std::max(chunkCap, bytes);
            _ctx.createVkBuffer(c.cap, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT,
                VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, c.b, c.m);
            VK_CHECK(vkMapMemory(_ctx.device, c.m, 0, c.cap, 0, &c.p));
            chunks.push_back(c);
        }
        Chunk& c = chunks.back();
        std::memcpy(static_cast<uint8_t*>(c.p) + c.used, t->data(), size_t(bytes));
        std::memset(static_cast<uint8_t*>(c.p) + c.used + bytes, 0, size_t(pad));
        _vqProbeBinds[h] = {c.b, c.used};
        c.used += (bytes + pad + 255) & ~VkDeviceSize(255);
        twinBytes += bytes;
    }
    const double uploadMs = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - uploadStart).count();
    const auto releaseChunks = [&] {
        _vqProbeBinds.clear();
        for (auto& c : chunks) { vkUnmapMemory(_ctx.device, c.m); vkDestroyBuffer(_ctx.device, c.b, nullptr); vkFreeMemory(_ctx.device, c.m, nullptr); }
        chunks.clear();
    };
    std::printf("[VQ-PROBE] f=%llu loadgate=%s census_f=%llu waiting=%u avatars=%u drawnAvatars=%u notreq=%u "
                "skinnedDraws=%llu skinnedVBs=%zu twinless=%llu countMismatch=%llu twinMB=%.1f uploadMs=%.1f fmt=%u stride=%u\n",
        (unsigned long long)frame, gateOk ? "OK" : "VOID", (unsigned long long)censusF, waiting, total, drawnAv, notreq,
        (unsigned long long)skinnedDraws, twins.size(), (unsigned long long)twinless, (unsigned long long)countMismatch,
        double(twinBytes) / 1048576.0, uploadMs, kSkinGpuFormat, skinnedGpuStride());
    if (twinless || countMismatch || twins.empty()) {
        std::printf("[VQ-PROBE] f=%llu REFUSED: %s -- a probe never tests a silent subset\n", (unsigned long long)frame,
                    twins.empty() ? "no skinned draws" : "a drawn skinned VB has no (or a mismatched) twin");
        releaseChunks(); std::fflush(stdout); return;
    }
    ++_vqProbeSamples;

    // Skinned-pixel census from the real G-buffer mesh-hash IDs (as the pos16 probe does).
    const auto idExtent = _swapchain.renderExtent();
    const size_t idBytes = size_t(idExtent.width) * idExtent.height * 4;
    VkBuffer idBuffer{}; VkDeviceMemory idMemory{}; void* idMap = nullptr;
    _ctx.createVkBuffer(idBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, idBuffer, idMemory);
    VK_CHECK(vkMapMemory(_ctx.device, idMemory, 0, idBytes, 0, &idMap));
    const auto readIds = [&]() {
        auto c = _ctx.beginSingleTimeCommands(); VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};
        b.image = _deferred.gbufMeshHashImagePrev(); b.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL; b.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        b.srcQueueFamilyIndex = b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED; b.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        b.srcAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT; b.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, nullptr, 0, nullptr, 1, &b);
        VkBufferImageCopy cp{}; cp.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1}; cp.imageExtent = {idExtent.width, idExtent.height, 1};
        vkCmdCopyImageToBuffer(c, b.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, idBuffer, 1, &cp);
        b.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL; b.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL; b.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT; b.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0, 0, nullptr, 0, nullptr, 1, &b);
        VkMemoryBarrier host{VK_STRUCTURE_TYPE_MEMORY_BARRIER}; host.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT; host.dstAccessMask = VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &host, 0, nullptr, 0, nullptr); _ctx.endSingleTimeCommands(c);
        std::vector<uint32_t> ids(idBytes / 4); std::memcpy(ids.data(), idMap, idBytes); return ids; };
    std::unordered_set<uint32_t> skinnedIds;
    const auto* hashes = static_cast<const uint32_t*>(_resources.uuidHashSSBOMapped());
    for (const auto& b : _skinnedOpaqueBatches) if (hashes && hashes[b.firstInstance]) skinnedIds.insert(hashes[b.firstInstance]);
    for (const auto& b : _skinnedTransparentBatches) if (hashes && hashes[b.firstInstance]) skinnedIds.insert(hashes[b.firstInstance]);

    // Re-render machinery (pos16 probe pattern).
    const auto ext = _swapchain.presentExtent();
    const VkFormat fmt = _swapchain.format();
    const size_t bpp = (fmt == VK_FORMAT_R16G16B16A16_SFLOAT) ? 8 : 4;
    const size_t pixels = size_t(ext.width) * ext.height, pixelBytes = pixels * bpp;
    VkBuffer px{}; VkDeviceMemory pxMem{}; void* pxMap = nullptr;
    _ctx.createVkBuffer(pixelBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, px, pxMem);
    VK_CHECK(vkMapMemory(_ctx.device, pxMem, 0, pixelBytes, 0, &pxMap));
    const auto barrierAll = [&](VkCommandBuffer c, VkAccessFlags src, VkAccessFlags dst) { VkMemoryBarrier b{VK_STRUCTURE_TYPE_MEMORY_BARRIER}; b.srcAccessMask = src; b.dstAccessMask = dst;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 1, &b, 0, nullptr, 0, nullptr); };
    const auto imageBarrier = [&](VkCommandBuffer c, VkImageLayout old, VkImageLayout next) { VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER}; b.oldLayout = old; b.newLayout = next;
        b.srcQueueFamilyIndex = b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED; b.image = _swapchain.images()[imageIndex]; b.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        b.srcAccessMask = VK_ACCESS_MEMORY_WRITE_BIT | VK_ACCESS_MEMORY_READ_BIT; b.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, nullptr, 0, nullptr, 1, &b); };
    auto cmd = _ctx.beginSingleTimeCommands(); imageBarrier(cmd, VK_IMAGE_LAYOUT_PRESENT_SRC_KHR, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL); _ctx.endSingleTimeCommands(cmd);
    // lane M 10-02: an arm whose submission failed must not read back the previous arm's pixels as its own (the
    // readback buffer is shared): poison it first, and record a device-lost raised during the arm.
    bool armFailed = false;
    const auto render = [&](int mode) {
        std::memset(pxMap, 0xA5, pixelBytes);
        const bool lost0 = _ctx.deviceLostSeen.load(std::memory_order_acquire);
        skinVqProbeMode().store(mode, std::memory_order_relaxed);
        auto c = _ctx.beginSingleTimeCommands();
        if (_ctx.timestampsSupported && _timestampPools[_currentFrame]) vkCmdResetQueryPool(c, _timestampPools[_currentFrame], 0, TIMESTAMP_COUNT);
        const auto passes = _renderGraph.getPassesForParallelExec();
        for (uint32_t i = 0; i < passes.size(); ++i) { const auto& p = passes[i]; _renderGraph.insertBarriersForPass(c, i);
            if (p.hasRenderPass) { VkRenderPassBeginInfo rp{VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO}; rp.renderPass = p.renderPass; rp.framebuffer = p.framebuffer; rp.renderArea = {{0, 0}, p.extent};
                rp.clearValueCount = uint32_t(p.clearValues.size()); rp.pClearValues = p.clearValues.data(); vkCmdBeginRenderPass(c, &rp, VK_SUBPASS_CONTENTS_INLINE); }
            if (p.callback) p.callback(c); if (p.hasRenderPass) vkCmdEndRenderPass(c); }
        imageBarrier(c, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
        VkBufferImageCopy cp{}; cp.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1}; cp.imageExtent = {ext.width, ext.height, 1};
        vkCmdCopyImageToBuffer(c, _swapchain.images()[imageIndex], VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, px, 1, &cp);
        imageBarrier(c, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL); barrierAll(c, VK_ACCESS_TRANSFER_WRITE_BIT, VK_ACCESS_HOST_READ_BIT);
        _ctx.endSingleTimeCommands(c);
        skinVqProbeMode().store(0, std::memory_order_relaxed);
        if (!lost0 && _ctx.deviceLostSeen.load(std::memory_order_acquire)) {
            armFailed = true;
            std::printf("[VQ-PROBE] f=%llu ARM-FAILED mode=%d: device lost during the arm's submission\n", (unsigned long long)frame, mode);
        }
        std::vector<uint8_t> out(pixelBytes); std::memcpy(out.data(), pxMap, pixelBytes); return out; };

    _vqProbeMissingBinds = 0;
    g_vqTwinBindsByMode[1] = g_vqTwinBindsByMode[2] = 0;
    const auto a = render(0);
    const auto ids = readIds();
    uint64_t skinnedPixels = 0; for (uint32_t h : ids) skinnedPixels += skinnedIds.count(h) != 0;
    const auto b = render(1);
    const uint64_t missingRef = _vqProbeMissingBinds;
    const auto a2 = render(0);
    const auto n = render(2);
    const auto a3 = render(0);

    const auto compare = [&](const char* arm, const std::vector<uint8_t>& o) {
        uint64_t diff = 0, de1 = 0, de05 = 0; uint32_t maxAbs = 0; double deMax = 0.0; bool deOk = true;
        for (size_t i = 0; i < pixels; ++i) {
            const uint8_t* p = a.data() + i * bpp; const uint8_t* q = o.data() + i * bpp;
            bool any = false; for (size_t k = 0; k < bpp; ++k) { const uint32_t d = uint32_t(std::abs(int(p[k]) - int(q[k]))); any |= d != 0; maxAbs = std::max(maxAbs, d); }
            if (!any) continue;
            ++diff;
            double r0, g0, b0, r1, g1, b1;
            if (!vqprobe::texel(fmt, p, r0, g0, b0) || !vqprobe::texel(fmt, q, r1, g1, b1)) { deOk = false; continue; }
            const double de = vqprobe::ciede2000(vqprobe::toLab(r0, g0, b0), vqprobe::toLab(r1, g1, b1));
            de05 += de >= 0.5; de1 += de >= 1.0; deMax = std::max(deMax, de);
        }
        std::printf("[VQ-PIXEL] f=%llu arm=%s w=%u h=%u fmt=%d pixels=%zu differing=%llu diffFrac=%.6f%% maxAbs=%u "
                    "dE2000ge1=%llu dEge1Frac=%.6f%% dE2000ge05=%llu dEmax=%.3f dEvalid=%d skinnedPixels=%llu skinnedFrac=%.2f%% loadgate=%s\n",
            (unsigned long long)frame, arm, ext.width, ext.height, int(fmt), pixels, (unsigned long long)diff, 100.0 * double(diff) / double(pixels), maxAbs,
            (unsigned long long)de1, 100.0 * double(de1) / double(pixels), (unsigned long long)de05, deMax, deOk ? 1 : 0,
            (unsigned long long)skinnedPixels, ids.empty() ? 0.0 : 100.0 * double(skinnedPixels) / double(ids.size()), gateOk ? "OK" : "VOID");
        return diff; };
    const uint64_t dRef = compare("reference_legacy84", b);
    const uint64_t dAA = compare("aa_repeat", a2);
    const uint64_t dNeg = compare("NEGCTL_twin_shifted_one_record", n);
    const uint64_t dFin = compare("aa_final_restore", a3);
    // lane M 10-02: a failed arm or a missing reference bind voids the sample BEFORE the NEGCTL is judged (a missing
    // bind used to hide behind VOID_NEGCTL_BLIND); twinBinds1/2 = binds actually done by the reference / NEGCTL arms.
    std::printf("[VQ-PROBE] f=%llu RESULT verdict=%s refDiffering=%llu aa=%llu aaFinal=%llu negctl=%llu missingRefBinds=%llu"
                " twinBinds1=%llu twinBinds2=%llu armFailed=%d sample=%u/%llu\n",
        (unsigned long long)frame,
        armFailed ? "VOID_ARM_FAILED" : (dAA || dFin) ? "VOID_NOT_RERENDERABLE" : missingRef ? "VOID_MISSING_BINDS"
            : (dNeg == 0 ? "VOID_NEGCTL_BLIND" : (dRef == 0 ? "IDENTICAL" : "DIFFERS")),
        (unsigned long long)dRef, (unsigned long long)dAA, (unsigned long long)dFin, (unsigned long long)dNeg, (unsigned long long)missingRef,
        (unsigned long long)g_vqTwinBindsByMode[1], (unsigned long long)g_vqTwinBindsByMode[2], armFailed ? 1 : 0,
        _vqProbeSamples, (unsigned long long)maxSamples);
    const auto save = [&](const char* arm, const std::vector<uint8_t>& data) {
        char name[512]; std::snprintf(name, sizeof(name), "%s\\vq_%llu_%lu_%s.raw", dir.c_str(), (unsigned long long)frame, GetCurrentProcessId(), arm);
        if (FILE* f = std::fopen(name, "wb")) { const uint32_t hdr[4] = {ext.width, ext.height, uint32_t(fmt), uint32_t(bpp)}; std::fwrite(hdr, 4, 4, f); std::fwrite(data.data(), 1, data.size(), f); std::fclose(f); }
        else std::printf("[VQ-PROBE] could not write %s\n", name); };
    if (saveAll || dRef) { save("production", a); save("reference", b); }
    if (saveAll) save("negctl", n);
    std::fflush(stdout);

    cmd = _ctx.beginSingleTimeCommands(); imageBarrier(cmd, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, VK_IMAGE_LAYOUT_PRESENT_SRC_KHR); _ctx.endSingleTimeCommands(cmd);
    vkUnmapMemory(_ctx.device, pxMem); vkDestroyBuffer(_ctx.device, px, nullptr); vkFreeMemory(_ctx.device, pxMem, nullptr);
    vkUnmapMemory(_ctx.device, idMemory); vkDestroyBuffer(_ctx.device, idBuffer, nullptr); vkFreeMemory(_ctx.device, idMemory, nullptr);
    releaseChunks();
}
