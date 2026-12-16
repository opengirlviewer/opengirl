#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
// decim_pixel_probe.inl -- DECIMATOR pixel probe (coordinator 09-23). DIAGNOSTIC, default OFF (OPENGIRL_DECIM_PROBE=1),
// under CLAUDE.md's diagnostic exception; it never runs in a play kit. Included once, at the end of vk_engine.cpp, like
// skin_pos16_pixel_probe.inl, whose re-render pattern it reuses (the vquant lane's skin_vq_probe.inl is the model).
//
// WHAT IT MEASURES. One frozen frame, re-rendered in the same process at the same animation time, at the native
// PRESENTED resolution (the owner's budget is per final output frame):
//   A   production   -- the budget selector's levels, as the frame was built
//   B   reference    -- every skinned draw of a ladder LANE rewritten to the HIGH (level 0) range of the same mesh and
//                       face: same VB (lanes are identity index lists over it), same material, same instance
//   A2  production   -- A/A: must be 0 px, or the frame is not re-renderable and the sample is VOID
//   N   NEGCTL       -- every HIGH draw of a ladder mesh rewritten to its COARSEST lane: must differ (> 0 px), or no
//                       ladder mesh is on screen and the sample proves nothing
//   A3  production   -- restores the image that is then presented
// The gate is B vs A: pixels at CIEDE2000 >= 1 (and any-LSB differences), against the frame budget (0.005 % of the
// presented pixels: 415 at 3840x2160, 103 at 1920x1080). Rewrites touch only the frame's skinned batch lists and the
// host-mapped indirect commands, and are undone before A2/A3. The probe runs on the production path, residency
// included: a TRIMMED mesh (main slot = its coarsest level, trimmed only while that level costs 0 px even at half its
// distance) draws the same geometry in both arms, so its error is NOT in B vs A. Each sample reports the trimmed
// ladder handles (trimmedExcluded=) so a reader sees exactly what the measurement leaves out.
// Env: _MAX (6) samples, _FROM (900) first frame, _EVERY (600) spacing, _VOID_AT (7200: sample even if the load gate
// never held, labelled VOID), _DIR (.), _SAVE=1 (write production/reference/diff .raw for every sample; otherwise only
// samples that differ), _AVATARS (comma-separated full UUIDs: the owner's named avatars; each sample reports whether
// they are in the scene, their distance, and whether the camera is above their feet).

void avatarWaitLastCensus(uint64_t& frame, uint32_t& waiting, uint32_t& total);

namespace decimprobe {
inline uint64_t envU(const char* name, uint64_t fallback) {
    const char* e = og_getenv(name);
    return (e && *e) ? std::strtoull(e, nullptr, 10) : fallback;
}
struct Lab { double L, a, b; };
inline double srgbToLinear(double c) { return c <= 0.04045 ? c / 12.92 : std::pow((c + 0.055) / 1.055, 2.4); }
inline double labF(double t) { return t > 216.0 / 24389.0 ? std::cbrt(t) : (24389.0 / 27.0 * t + 16.0) / 116.0; }
inline Lab toLab(double r, double g, double b) {                       // display-encoded sRGB [0,1] -> CIELAB (D65)
    r = srgbToLinear(r); g = srgbToLinear(g); b = srgbToLinear(b);
    const double X = (0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.95047;
    const double Y = (0.2126729 * r + 0.7151522 * g + 0.0721750 * b);
    const double Z = (0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.08883;
    const double fx = labF(X), fy = labF(Y), fz = labF(Z);
    return {116.0 * fy - 16.0, 500.0 * (fx - fy), 200.0 * (fy - fz)};
}
inline double ciede2000(const Lab& x, const Lab& y) {                  // Sharma, Wu, Dalal 2005; kL = kC = kH = 1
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
inline bool texel(VkFormat f, const uint8_t* p, double& r, double& g, double& b) {
    switch (f) {
    case VK_FORMAT_B8G8R8A8_UNORM: case VK_FORMAT_B8G8R8A8_SRGB: b = p[0] / 255.0; g = p[1] / 255.0; r = p[2] / 255.0; return true;
    case VK_FORMAT_R8G8B8A8_UNORM: case VK_FORMAT_R8G8B8A8_SRGB: r = p[0] / 255.0; g = p[1] / 255.0; b = p[2] / 255.0; return true;
    case VK_FORMAT_A2B10G10R10_UNORM_PACK32: { uint32_t v; std::memcpy(&v, p, 4);
        r = (v & 1023u) / 1023.0; g = ((v >> 10) & 1023u) / 1023.0; b = ((v >> 20) & 1023u) / 1023.0; return true; }
    case VK_FORMAT_A2R10G10B10_UNORM_PACK32: { uint32_t v; std::memcpy(&v, p, 4);
        b = (v & 1023u) / 1023.0; g = ((v >> 10) & 1023u) / 1023.0; r = ((v >> 20) & 1023u) / 1023.0; return true; }
    default: return false;
    }
}
inline bool parseUuid(const std::string& s, uint8_t out[16]) {
    std::string h; for (char c : s) if (std::isxdigit((unsigned char)c)) h.push_back(c);
    if (h.size() != 32) return false;
    for (int i = 0; i < 16; ++i) out[i] = (uint8_t)std::strtoul(h.substr(2 * i, 2).c_str(), nullptr, 16);
    return true;
}
}  // namespace decimprobe

bool VulkanEngine::decimProbeDue(uint64_t frame) const {
    if (!ladder_probe_armed()) return false;
    const uint64_t maxSamples = decimprobe::envU("OPENGIRL_DECIM_PROBE_MAX", 6);
    const uint64_t fromFrame  = decimprobe::envU("OPENGIRL_DECIM_PROBE_FROM", 900);
    const uint64_t spacing    = decimprobe::envU("OPENGIRL_DECIM_PROBE_EVERY", 600);
    const uint64_t voidAt     = decimprobe::envU("OPENGIRL_DECIM_PROBE_VOID_AT", 7200);
    if (_decimProbeSamples >= maxSamples || frame < fromFrame) return false;
    if (_decimProbeLastFrame && frame < _decimProbeLastFrame + spacing) return false;
    uint64_t censusF = 0; uint32_t waiting = 0, total = 0;
    avatarWaitLastCensus(censusF, waiting, total);
    return (censusF != 0 && waiting == 0 && total > 0) || frame >= voidAt;
}

void VulkanEngine::runDecimPixelProbe(uint32_t imageIndex) {
    if (!ladder_probe_armed()) return;
    static const uint64_t maxSamples = decimprobe::envU("OPENGIRL_DECIM_PROBE_MAX", 6);
    static const uint64_t fromFrame  = decimprobe::envU("OPENGIRL_DECIM_PROBE_FROM", 900);
    static const uint64_t spacing    = decimprobe::envU("OPENGIRL_DECIM_PROBE_EVERY", 600);
    static const uint64_t voidAt     = decimprobe::envU("OPENGIRL_DECIM_PROBE_VOID_AT", 7200);
    static const bool saveAll = [] { const char* e = og_getenv("OPENGIRL_DECIM_PROBE_SAVE"); return e && e[0] == '1'; }();
    static const std::string dir = [] {
        const char* e = og_getenv("OPENGIRL_DECIM_PROBE_DIR"); std::string d(e && *e ? e : ".");
        std::error_code ec; std::filesystem::create_directories(d, ec);   /* fopen never creates it (dlW1 10-02 saved nothing) */
        if (ec) std::printf("[DECIM-PROBE] could not create dir %s: %s\n", d.c_str(), ec.message().c_str());
        return d; }();
    static const std::vector<std::array<uint8_t, 16>> named = [] {
        std::vector<std::array<uint8_t, 16>> v; const char* e = og_getenv("OPENGIRL_DECIM_PROBE_AVATARS");
        std::string s = e ? e : "", cur;
        for (size_t i = 0; i <= s.size(); ++i) {
            if (i == s.size() || s[i] == ',' || s[i] == ' ') { std::array<uint8_t, 16> u{}; if (decimprobe::parseUuid(cur, u.data())) v.push_back(u); cur.clear(); }
            else cur.push_back(s[i]);
        }
        return v; }();
    const uint64_t frame = _frameCount.load(std::memory_order_relaxed);
    if (_decimProbeSamples >= maxSamples || frame < fromFrame) return;
    if (_decimProbeLastFrame && frame < _decimProbeLastFrame + spacing) return;
    uint64_t censusF = 0; uint32_t waiting = 0, total = 0;
    avatarWaitLastCensus(censusF, waiting, total);
    const bool gateOk = censusF != 0 && waiting == 0 && total > 0;
    if (!gateOk && frame < voidAt) return;
    _decimProbeLastFrame = frame;

    VK_CHECK(vkWaitForFences(_ctx.device, 1, &_inFlightFences[_currentFrame], VK_TRUE, UINT64_MAX));

    // The lane -> HIGH and HIGH -> coarsest index-range maps over every live, untrimmed ladder handle.
    std::vector<LadderRangeMap> toHigh, toCoarse;
    uint32_t ladderHandles = 0, trimmedHandles = 0;
    mesh_cache_ladder_range_maps(toHigh, toCoarse, ladderHandles, trimmedHandles);
    auto keyOf = [](uint32_t first, uint32_t count) { return (uint64_t(first) << 32) | count; };
    std::unordered_map<uint64_t, std::pair<uint32_t, uint32_t>> mHigh, mCoarse;
    for (const auto& r : toHigh) mHigh[keyOf(r.fromFirst, r.fromCount)] = {r.toFirst, r.toCount};
    for (const auto& r : toCoarse) mCoarse[keyOf(r.fromFirst, r.fromCount)] = {r.toFirst, r.toCount};

    // Rewrite / restore the frame's skinned draws: the three batch lists and the host-mapped indirect commands.
    auto* cmds = static_cast<VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());
    const uint32_t nCmds = cmds ? _indirectCommandCount : 0;
    struct Saved { uint32_t* first; uint32_t* count; uint32_t f, c; };
    std::vector<Saved> saved;
    const auto apply = [&](const std::unordered_map<uint64_t, std::pair<uint32_t, uint32_t>>& m, uint64_t& nCmd, uint64_t& nBatch) {
        nCmd = nBatch = 0; saved.clear();
        for (uint32_t i = 0; i < nCmds; ++i) {
            auto it = m.find(keyOf(cmds[i].firstIndex, cmds[i].indexCount));
            if (it == m.end()) continue;
            saved.push_back({&cmds[i].firstIndex, &cmds[i].indexCount, cmds[i].firstIndex, cmds[i].indexCount});
            cmds[i].firstIndex = it->second.first; cmds[i].indexCount = it->second.second; ++nCmd;
        }
        for (auto* list : {&_skinnedOpaqueBatches, &_skinnedTransparentBatches, &_skinnedShadowBatches})
            for (auto& b : *list) {
                auto it = m.find(keyOf(b.firstIndex, b.indexCount));
                if (it == m.end()) continue;
                saved.push_back({&b.firstIndex, &b.indexCount, b.firstIndex, b.indexCount});
                b.firstIndex = it->second.first; b.indexCount = it->second.second; ++nBatch;
            }
    };
    const auto restore = [&]() { for (auto it = saved.rbegin(); it != saved.rend(); ++it) { *it->first = it->f; *it->count = it->c; } saved.clear(); };

    // Re-render machinery (the pos16 probe's pattern).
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
    const auto render = [&]() {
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
        std::vector<uint8_t> out(pixelBytes); std::memcpy(out.data(), pxMap, pixelBytes); return out; };

    // [DECIM-LAYER] (lane M, 10-02, M3): the G-buffer mesh-hash ID image after the production and the HIGH-reference
    // renders. If the dE>=1 pixels show a DIFFERENT object in A and B, the difference is a VISIBILITY swap between
    // worn meshes (layered bodies / skin / tight clothing 1-2 mm apart, each decimated independently by more than the
    // gap), not shading. Same readback as the SKIN_VQ probe (skin_vq_probe.inl readIds).
    const auto idExtent = _swapchain.renderExtent();
    const size_t idBytes = size_t(idExtent.width) * idExtent.height * 4;
    VkBuffer idBuffer{}; VkDeviceMemory idMemory{}; void* idMap = nullptr;
    _ctx.createVkBuffer(idBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, idBuffer, idMemory);
    VK_CHECK(vkMapMemory(_ctx.device, idMemory, 0, idBytes, 0, &idMap));
    const auto readIds = [&]() {
        auto c = _ctx.beginSingleTimeCommands(); VkImageMemoryBarrier ib{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};
        ib.image = _deferred.gbufMeshHashImagePrev(); ib.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL; ib.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        ib.srcQueueFamilyIndex = ib.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED; ib.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        ib.srcAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT; ib.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, nullptr, 0, nullptr, 1, &ib);
        VkBufferImageCopy icp{}; icp.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1}; icp.imageExtent = {idExtent.width, idExtent.height, 1};
        vkCmdCopyImageToBuffer(c, ib.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, idBuffer, 1, &icp);
        ib.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL; ib.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL; ib.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT; ib.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0, 0, nullptr, 0, nullptr, 1, &ib);
        VkMemoryBarrier host{VK_STRUCTURE_TYPE_MEMORY_BARRIER}; host.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT; host.dstAccessMask = VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(c, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &host, 0, nullptr, 0, nullptr); _ctx.endSingleTimeCommands(c);
        std::vector<uint32_t> ids(idBytes / 4); std::memcpy(ids.data(), idMap, idBytes); return ids; };

    const auto a = render();
    const auto idsA = readIds();
    uint64_t refCmd = 0, refBatch = 0, negCmd = 0, negBatch = 0;
    apply(mHigh, refCmd, refBatch);   const auto b = render();  const auto idsB = readIds();  restore();
    const auto a2 = render();
    apply(mCoarse, negCmd, negBatch); const auto n = render();  restore();
    const auto a3 = render();
    ++_decimProbeSamples;

    const uint32_t budget = ladder::ladder_frame_budget_px(ext.width, ext.height);
    std::vector<uint8_t> deMask(pixels, 0);
    const auto compare = [&](const char* arm, const std::vector<uint8_t>& o, bool mark) {
        uint64_t diff = 0, de1 = 0; double deMax = 0.0; bool deOk = true;
        for (size_t i = 0; i < pixels; ++i) {
            const uint8_t* p = a.data() + i * bpp; const uint8_t* q = o.data() + i * bpp;
            bool any = false; for (size_t k = 0; k < bpp; ++k) any |= p[k] != q[k];
            if (!any) continue;
            ++diff;
            double r0, g0, b0, r1, g1, b1;
            if (!decimprobe::texel(fmt, p, r0, g0, b0) || !decimprobe::texel(fmt, q, r1, g1, b1)) { deOk = false; continue; }
            const double de = decimprobe::ciede2000(decimprobe::toLab(r0, g0, b0), decimprobe::toLab(r1, g1, b1));
            if (de >= 1.0) { ++de1; if (mark) deMask[i] = 1; }
            deMax = std::max(deMax, de);
        }
        std::printf("[DECIM-PIXEL] f=%llu arm=%s w=%u h=%u pixels=%zu differing=%llu dE2000ge1=%llu budgetPx=%u overBudget=%d dEmax=%.3f dEvalid=%d loadgate=%s\n",
                    (unsigned long long)frame, arm, ext.width, ext.height, pixels, (unsigned long long)diff, (unsigned long long)de1, budget,
                    de1 > budget ? 1 : 0, deMax, deOk ? 1 : 0, gateOk ? "OK" : "VOID");
        return std::make_pair(diff, de1); };
    const auto dRef = compare("reference_HIGH", b, true);
    const auto dAA  = compare("aa_repeat", a2, false);
    const auto dNeg = compare("NEGCTL_coarsest", n, false);
    const auto dFin = compare("aa_final_restore", a3, false);

    {   /* [DECIM-LAYER]: on the dE>=1 mask, how many pixels show a different OBJECT (uuid hash) in A and B. Only when
         * the ID image matches the presented size (native rendering); otherwise it says so and reports nothing. */
        const bool sameGrid = idExtent.width == ext.width && idExtent.height == ext.height && idsA.size() == pixels && idsB.size() == pixels;
        uint64_t maskPx = 0, idDiffMask = 0, idDiffFrame = 0, bgToObj = 0, objToBg = 0;
        std::unordered_map<uint64_t, uint32_t> pairs;   /* (idA << 32 | idB) -> pixels, on the mask */
        if (sameGrid) {
            for (size_t i = 0; i < pixels; ++i) {
                const bool d = idsA[i] != idsB[i];
                idDiffFrame += d;
                if (!deMask[i]) continue;
                ++maskPx;
                if (!d) continue;
                ++idDiffMask;
                if (idsA[i] == 0) ++bgToObj; else if (idsB[i] == 0) ++objToBg;
                ++pairs[((uint64_t)idsA[i] << 32) | idsB[i]];
            }
        }
        std::vector<std::pair<uint32_t, uint64_t>> top;
        for (const auto& kv : pairs) top.push_back({kv.second, kv.first});
        std::sort(top.begin(), top.end(), [](const auto& x, const auto& y) { return x.first != y.first ? x.first > y.first : x.second < y.second; });
        std::string topStr;
        for (size_t k = 0; k < top.size() && k < 4; ++k) {
            char buf[64]; std::snprintf(buf, sizeof(buf), " %08x->%08x:%u", (uint32_t)(top[k].second >> 32), (uint32_t)top[k].second, top[k].first);
            topStr += buf;
        }
        std::printf("[DECIM-LAYER] f=%llu sameGrid=%d maskPx=%llu idDiffOnMask=%llu share=%.4f idDiffFrame=%llu bgToObj=%llu objToBg=%llu"
                    " distinctPairs=%zu top(A->B:px)=[%s ]\n",
                    (unsigned long long)frame, sameGrid ? 1 : 0, (unsigned long long)maskPx, (unsigned long long)idDiffMask,
                    maskPx ? double(idDiffMask) / double(maskPx) : 0.0, (unsigned long long)idDiffFrame,
                    (unsigned long long)bgToObj, (unsigned long long)objToBg, pairs.size(), topStr.c_str());
    }
    vkUnmapMemory(_ctx.device, idMemory); vkDestroyBuffer(_ctx.device, idBuffer, nullptr); vkFreeMemory(_ctx.device, idMemory, nullptr);

    // [DECIM-SPLIT] (lane M, 10-02; G1 darkening diagnosis): re-render production and the HIGH reference once per
    // lighting-split mode (scene UBO shadowAtlasSize.w, read only by lighting.frag; 0 = production) and report, ON THE
    // dE>=1 MASK of the production-vs-HIGH comparison above, how much of the difference survives in each input:
    // shadowOff = full lighting without the sun shadow; albedo / normal / litBySun / occlusion = that G-buffer input
    // or lighting factor shown alone. A cause shows as a large onMask share in its mode; a mode that cannot see a
    // difference reads 0. OPENGIRL_DECIM_PROBE_SPLIT=0 skips it.
    static const bool splitOn = decimprobe::envU("OPENGIRL_DECIM_PROBE_SPLIT", 1) != 0;
    if (splitOn && dRef.second > 0) {
        auto* ubo = static_cast<SceneUBOData*>(_resources.sceneUBOMapped());
        const float w0 = ubo->shadowAtlasSize[3];
        static const char* kModeName[6] = {"production", "shadowOff", "albedo", "normal", "litBySun", "occlusion"};
        uint64_t maskPx = 0;
        for (size_t i = 0; i < pixels; ++i) maskPx += deMask[i];
        for (int mode = 1; mode <= 5; ++mode) {
            ubo->shadowAtlasSize[3] = float(mode);
            const auto am = render();
            uint64_t sc = 0, sb = 0; apply(mHigh, sc, sb); const auto bm = render(); restore();
            uint64_t diff = 0, de1 = 0, onMask = 0; double sumAbsMask = 0.0, sumSignMask = 0.0;
            for (size_t i = 0; i < pixels; ++i) {
                const uint8_t* p = am.data() + i * bpp; const uint8_t* q = bm.data() + i * bpp;
                bool any = false; for (size_t k = 0; k < bpp; ++k) any |= p[k] != q[k];
                if (!any) continue;
                ++diff;
                double r0, g0, b0, r1, g1, b1;
                if (!decimprobe::texel(fmt, p, r0, g0, b0) || !decimprobe::texel(fmt, q, r1, g1, b1)) continue;
                if (decimprobe::ciede2000(decimprobe::toLab(r0, g0, b0), decimprobe::toLab(r1, g1, b1)) >= 1.0) ++de1;
                if (deMask[i]) {
                    ++onMask;
                    const double lp = 0.2126 * r0 + 0.7152 * g0 + 0.0722 * b0, lq = 0.2126 * r1 + 0.7152 * g1 + 0.0722 * b1;
                    sumAbsMask += std::fabs(lp - lq); sumSignMask += (lp - lq);   /* + = production BRIGHTER than HIGH */
                }
            }
            std::printf("[DECIM-SPLIT] f=%llu mode=%s differing=%llu dE2000ge1=%llu maskPx=%llu onMask=%llu onMaskShare=%.4f"
                        " meanAbsLumOnMask=%.5f meanSignedLumOnMask=%+.5f laneCmds=%llu laneBatches=%llu\n",
                        (unsigned long long)frame, kModeName[mode], (unsigned long long)diff, (unsigned long long)de1,
                        (unsigned long long)maskPx, (unsigned long long)onMask, maskPx ? double(onMask) / double(maskPx) : 0.0,
                        onMask ? sumAbsMask / double(onMask) : 0.0, onMask ? sumSignMask / double(onMask) : 0.0,
                        (unsigned long long)sc, (unsigned long long)sb);
        }
        ubo->shadowAtlasSize[3] = w0;
        (void)render();   /* leave the swapchain image holding a production render, as the A3 arm did */
    }
    const char* verdict = (dAA.first || dFin.first) ? "VOID_NOT_RERENDERABLE"
                        : (negCmd + negBatch == 0 || dNeg.first == 0) ? "VOID_NEGCTL_BLIND"
                        : (dRef.second <= budget ? "PASS" : "FAIL");
    // Owner's named avatars: in the scene, distance, camera above their feet (engine Y is SL Z).
    const float* cp = _frameCamera.position;
    std::string namedStr;
    int namedPresent = 0, namedCamBelow = 0;
    for (const auto& u : named) {
        const uint32_t lid = scene_find_by_uuid(u.data());
        CSceneObject av{};
        char buf[160];
        if (lid && scene_get_object(lid, &av)) {
            const float ex = -av.posY, ey = av.posZ, ez = -av.posX;   /* slToEngine */
            const float d = std::sqrt((cp[0] - ex) * (cp[0] - ex) + (cp[1] - ey) * (cp[1] - ey) + (cp[2] - ez) * (cp[2] - ez));
            const bool seated = av.parentId != 0;
            const bool above = seated || cp[1] >= ey - 0.9f;          /* av root ~ pelvis; feet ~0.9 m below */
            ++namedPresent; if (!above) ++namedCamBelow;
            std::snprintf(buf, sizeof(buf), " %02x%02x%02x%02x:d=%.1fm%s%s", u[0], u[1], u[2], u[3], d, seated ? ",seated" : "", above ? "" : ",CAM-BELOW-FEET");
        } else {
            std::snprintf(buf, sizeof(buf), " %02x%02x%02x%02x:absent", u[0], u[1], u[2], u[3]);
        }
        namedStr += buf;
    }
    std::printf("[DECIM-PROBE] f=%llu RESULT verdict=%s refDE1=%llu refDiffering=%llu budgetPx=%u aa=%llu aaFinal=%llu negctl=%llu/%llu"
                " laneCmdsRewritten=%llu laneBatchesRewritten=%llu negCmds=%llu negBatches=%llu ladderHandles=%u trimmedExcluded=%u"
                " camY=%.2f named=%d camBelow=%d [%s ] sample=%u/%llu loadgate=%s census_f=%llu waiting=%u avatars=%u shadowRerendered=%d\n",
                (unsigned long long)frame, verdict, (unsigned long long)dRef.second, (unsigned long long)dRef.first, budget,
                (unsigned long long)dAA.first, (unsigned long long)dFin.first, (unsigned long long)dNeg.first, (unsigned long long)dNeg.second,
                (unsigned long long)refCmd, (unsigned long long)refBatch, (unsigned long long)negCmd, (unsigned long long)negBatch,
                ladderHandles, trimmedHandles, cp[1], namedPresent, namedCamBelow, namedStr.c_str(),
                _decimProbeSamples, (unsigned long long)maxSamples, gateOk ? "OK" : "VOID", (unsigned long long)censusF, waiting, total,
                _shadowDirty ? 1 : 0);
    // Evidence: production / reference / dE>=1 mask (raw: w, h, fmt, bpp header; converted to PNG offline).
    const auto save = [&](const char* arm, const uint8_t* data, size_t bytes, uint32_t bppOut) {
        char name[512]; std::snprintf(name, sizeof(name), "%s\\decim_%llu_%lu_%s.raw", dir.c_str(), (unsigned long long)frame, GetCurrentProcessId(), arm);
        if (FILE* f = std::fopen(name, "wb")) { const uint32_t hdr[4] = {ext.width, ext.height, uint32_t(fmt), bppOut}; std::fwrite(hdr, 4, 4, f); std::fwrite(data, 1, bytes, f); std::fclose(f); }
        else std::printf("[DECIM-PROBE] could not write %s\n", name); };
    if (saveAll || dRef.second > 0 || namedPresent > 0) {
        save("production", a.data(), a.size(), uint32_t(bpp));
        save("reference", b.data(), b.size(), uint32_t(bpp));
        save("de1mask", deMask.data(), deMask.size(), 1u);
    }
    std::fflush(stdout);
    cmd = _ctx.beginSingleTimeCommands(); imageBarrier(cmd, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, VK_IMAGE_LAYOUT_PRESENT_SRC_KHR); _ctx.endSingleTimeCommands(cmd);
    vkUnmapMemory(_ctx.device, pxMem); vkDestroyBuffer(_ctx.device, px, nullptr); vkFreeMemory(_ctx.device, pxMem, nullptr);
}
