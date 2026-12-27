#pragma once

// [UITEX] lane-HUNTC 2026-12-21: the pictures the UI draws (World Map tiles, profile and teleport pictures, logos).
// PIN_RENDER: every call is on the render thread.
//
// A picture's id is its TextureHandle, never a descriptor set: the viewer resubmits its last UI list for up to 4 frames,
// so it can still name a picture that is already destroyed. The set is made at the first draw. While ImGui's pool is full
// the picture is skipped, and its next draw asks again.
//
// A destroyed picture is skipped from that moment on. Its texture and set are freed a few per frame, once the GPU has
// finished the last frame that can use them (the frame stamps in renderer_types.h). Destroying a texture at once waits for
// the whole device, and one trim of the World Map frees 200.

#include <cstdint>
#include <cstdio>
#include <unordered_map>
#include <vector>
#include "imgui.h"
#include "imgui_impl_vulkan.h"
#include "renderer_types.h"

class UiPictures {
public:
    void add(TextureHandle h) { _live.try_emplace(h); }

    // The set to draw `h` with; null = draw nothing this frame. `view` is what the handle resolves to now (null: the
    // texture is gone). A set made for another view is given back: the handle's number was used again.
    VkDescriptorSet setFor(TextureHandle h, VkImageView view, VkSampler sampler, uint64_t recordStamp) {
        auto it = _live.find(h);
        if (it == _live.end()) return VK_NULL_HANDLE;
        Live& p = it->second;
        if (p.set != VK_NULL_HANDLE && p.view != view) {
            _retired.push_back({INVALID_TEXTURE, p.set, recordStamp});
            p.set = VK_NULL_HANDLE;
        }
        if (p.set == VK_NULL_HANDLE && view != VK_NULL_HANDLE) {
            p.set = ImGui_ImplVulkan_AddTexture(sampler, view, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
            p.view = view;
            if (p.set == VK_NULL_HANDLE && !_saidFull) {
                _saidFull = true;
                fprintf(stderr, "[UITEX] the UI's descriptor pool is full (%zu pictures): one is not drawn\n", _live.size());
            }
        }
        return p.set;
    }

    // The viewer destroys `h`. False: it is not a UI picture, and the caller destroys the texture itself.
    // recordStamp = the stamp of the next frame to be recorded, the last one whose draw list can hold the picture.
    bool retire(TextureHandle h, uint64_t recordStamp) {
        auto it = _live.find(h);
        if (it == _live.end()) return false;
        _retired.push_back({h, it->second.set, recordStamp});
        _live.erase(it);
        return true;
    }

    // Frees up to `max` retired pictures the GPU has finished with. destroyTexture(h) must not wait for the GPU.
    template <typename DestroyTexture>
    uint32_t freeFinished(uint64_t completedStamp, uint32_t max, DestroyTexture&& destroyTexture) {
        uint32_t n = 0;
        while (n < max && n < _retired.size() && _retired[n].stamp <= completedStamp) {
            if (_retired[n].set != VK_NULL_HANDLE) ImGui_ImplVulkan_RemoveTexture(_retired[n].set);
            if (_retired[n].handle != INVALID_TEXTURE) destroyTexture(_retired[n].handle);
            ++n;
        }
        _retired.erase(_retired.begin(), _retired.begin() + n);
        return n;
    }

    bool waiting() const { return !_retired.empty(); }
    size_t live() const { return _live.size(); }

    // The engine goes down: its cleanup frees every texture, and the overlay's descriptor pool every set.
    void clear() {
        _live.clear();
        _retired.clear();
    }

private:
    struct Live {
        VkDescriptorSet set = VK_NULL_HANDLE;
        VkImageView view = VK_NULL_HANDLE;   // what `set` was made for
    };
    struct Retired {
        TextureHandle handle;
        VkDescriptorSet set;
        uint64_t stamp;   // free once g_gpuCompletedStamp has reached it; never falls from one entry to the next
    };
    std::unordered_map<TextureHandle, Live> _live;
    std::vector<Retired> _retired;
    bool _saidFull = false;
};
