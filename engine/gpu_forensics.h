#pragma once
// ======================================================================
// TDR-HUNT 2026-08-04 — forensics for the nvlddmkm Event-153 fault class.
//
// THE CLASS. Starting 2026-08-02 00:52:25 (and never once before, across a
// System event log that reaches back to 2026-05-29) this box began taking
// nvlddmkm Event-153 GPU faults during bench legs. Nine pairs in three days.
// VK_EXT_device_fault already names the SHAPE of every one of them:
//
//     addressInfos=2 vendorInfos=0
//     addr[0]: IP-FAULT     at 0xe000_____  (precision 0x10)
//     addr[1]: READ-INVALID at 0x10________ (precision 0x1000)
//
// Three distinct IP values inside a ~54KB window, reading from a ~485MB data
// window, reproduced byte-identically across unrelated branches and binaries.
// That is a stable code location dereferencing a stale pointer — but
// VK_EXT_device_fault alone cannot say WHICH shader or WHAT used to live at
// the address it read. Both halves of that question have a dedicated
// extension, and this GPU (RTX 2060, driver 581.80) exposes both:
//
//   1. VK_NV_device_diagnostic_checkpoints — markers retired by the GPU as it
//      walks the command buffer. On device loss the driver hands back the last
//      marker each pipeline stage reached, which brackets the faulting pass
//      between a TOP_OF_PIPE and a BOTTOM_OF_PIPE checkpoint. Answers
//      "where is IP-FAULT 0xe00020ea0?".
//
//   2. VK_EXT_device_address_binding_report — the driver reports every GPU
//      virtual-address range as it is bound to and unbound from an object. We
//      keep the recent history in a ring; on a fault the READ-INVALID address
//      is looked up in it. A hit that says UNBIND is a use-after-free with the
//      object type, handle and age attached. Answers "what was at
//      0x1006755000, and when did we free it?".
//
// Both are zero-cost until something goes wrong: a checkpoint is one command-
// buffer write, and the binding ring is only READ from the device-lost path.
// Default-ON so the next fault captures itself; opt-outs exist for A/B only.
// ======================================================================

#include <vulkan/vulkan.h>
#include <stdint.h>

namespace gpufx {

// Env opt-outs (OPENGIRL_GPU_CHECKPOINTS=0 / OPENGIRL_ADDR_BINDING=0).
// Read once, cached. Default is ON for both.
bool checkpointsWanted();
bool addrBindingWanted();

// --- VK_NV_device_diagnostic_checkpoints -----------------------------------

// Call after device creation. `supported` is the enumeration result; this
// resolves the entrypoints and latches the armed state.
void initCheckpoints(VkDevice device, bool supported);
bool checkpointsArmed();

// Marker strings handed to the driver must outlive the command buffer AND
// survive until the device-lost query, which happens long after the render
// graph has recycled its per-frame pass names. internMarker() copies the name
// into a table that is never freed (bounded by the number of distinct pass
// names — a few dozen), so the pointer the driver stores is always valid.
const void* internMarker(const char* name);

// One command-buffer write. Safe to call with a null/!armed state.
void setCheckpoint(VkCommandBuffer cmd, const char* name);

// Device-lost path: print the last checkpoint each pipeline stage retired.
void dumpCheckpoints(VkQueue queue);

// --- VK_EXT_device_address_binding_report -----------------------------------

void initAddressBinding(bool supported);
bool addrBindingArmed();

// Called from the debug-utils messenger when a message carries
// VK_DEBUG_UTILS_MESSAGE_TYPE_DEVICE_ADDRESS_BINDING_BIT_EXT.
void recordAddressBinding(const VkDebugUtilsMessengerCallbackDataEXT* data);

// Device-lost path: resolve one faulting address against the binding ring, newest
// event first by sequence. Returns the VkDeviceMemory handle behind the address when
// that memory's newest event is an UNBIND (the block was freed), else 0.
uint64_t dumpAddressBindingsFor(uint64_t faultAddr, uint64_t precision);

// Device-lost path: ring health (did we actually record anything?).
void dumpAddressBindingSummary();

// Once per frame. Prints a [GPUFX-HB] line every 1800 frames so a leg can prove
// the instruments are LIVE without having to crash first — a mute instrument
// discovered during post-mortem is a wasted fault.
void heartbeat();

// --- [GQWIT 2026-12-04] graphics-queue step witness that survives a TDR ------------------------------------------------
// On the dvPY6 b4 loss (a TDR), NV checkpoints were ARMED yet returned 0 markers on both queues: the reset kept no
// checkpoint state, so they cannot name the pass for that class. GQWIT writes the frame's record stamp (g_gpuRecordStamp,
// the [UAF-WIT] numbering) into a 4 KB buffer in SYSTEM RAM (host-visible + host-coherent, NOT device-local where the
// device offers such a type) before (TOP_OF_PIPE) and after (BOTTOM_OF_PIPE) each graphics-queue frame step, via
// VK_AMD_buffer_marker. After a loss the host reads the mapped words: per in-flight slot, the first step begun but not
// ended in that frame is the one that never retired. Default ON; OPENGIRL_GQWIT=0 = opt-out. Without the extension:
// vkCmdFillBuffer (+ a full barrier before each END mark: it serializes the frame, so it is the fallback only).
// Every mark point sits OUTSIDE a render pass instance (the fallback requires it). Steps are numbered in queue order.
enum : uint32_t {
    kGqUploadChunks = 0,                    // chunked texture uploads (BC7 inside): own submits AHEAD of the frame primary
    kGqTexCopies = 1, kGqMipDrops = 2, kGqTierCopies = 3, kGqAtlasCopies = 4, kGqS2G = 5, kGqSkinUpload = 6,
    kGqSkinPos16 = 7, kGqSkinCombined = 8, kGqCulling = 9, kGqParticles = 10,
    kGqGraphBase = 11,                      // render-graph pass pi -> kGqGraphBase + pi, clamped to kGqGraphLast
    kGqGraphLast = 61, kGqImgui = 62, kGqSteps = 64, kGqSlots = 4
};
bool gqwitWanted();
// Device-extension enumeration: call with every offered extension name.
void gqwitNoteOffered(const char* extName);
// True when VK_AMD_buffer_marker was offered and GQWIT is wanted: enable that extension at device creation.
bool gqwitEnableMarkerExt();
// After device creation: allocates + maps the buffer once, prints [GQWIT] ARMED / NOT armed (<why>).
// queueFamilies = every queue family that will mark it (graphics + the builder's compute-only family, for OQWIT
// below); more than one distinct family = VK_SHARING_MODE_CONCURRENT, so no queue-family ownership is ever implied.
void initGqwit(VkPhysicalDevice phys, VkDevice device, const uint32_t* queueFamilies = nullptr, uint32_t familyCount = 0);
bool gqwitArmed();
// One mark. slot = frame-in-flight slot; frame = the record stamp this frame submits under. Safe when !armed.
void gqwitMark(VkCommandBuffer cmd, uint32_t slot, uint32_t frame, uint32_t step, bool end, const char* name);
// Device-lost path: one [GQWIT] line per slot (oldest frame first) + its step map. The slot's verdict is
// INFLIGHT=CONTIG k (no other step recorded for that frame sits between k and the highest retired step: k is the
// hang), INFLIGHT=RANGE a..b (recorded steps a..b-1 never began, so a begin word may have failed to land: the hang is
// one of them, never named as one step), or INFLIGHT=NONE. hostRec=none = no host record for F (no collapse).
// Limit (BoxName e1 12-04): a hang spun inside gpuCulling ended the process before any dump on AMD, 2 of 2 runs.
void dumpGqwit(const char* why);
// Before vkDestroyDevice.
void shutdownGqwit();

// --- [OQWIT 2026-12-15, hang-hunt L1] out-of-frame submit witness, same SYSTEM-RAM page as GQWIT --------------------
// GQWIT names the frame step a lost graphics-queue frame never retired. Work submitted OUTSIDE the frame had no GPU-side
// witness: the builder's compute-only queue (host stamps only), the decimator weld, the one-shot helper
// (begin/endSingleTimeCommands) and the texture batch. OQWIT gives each such submitter a LANE. The command buffer's
// first command writes BEGIN=seq (TOP_OF_PIPE), its last writes END=seq (BOTTOM_OF_PIPE). The host keeps, per lane, a
// small ring of recorded seqs with site, END-recorded flag and submit time. dumpGqwit prints one [OQWIT] line per used
// lane: INFLIGHT (BEGIN landed, END did not: that submission was on the GPU at the loss), QUEUED (submitted, its BEGIN
// never landed), ENDLESS (the host never recorded an END for the begun seq: no claim) or IDLE. Default ON with GQWIT
// (OPENGIRL_GQWIT=0 turns both off; OPENGIRL_OQWIT=0 turns only this one off). Marks only on the device GQWIT armed on (the builder's selftest device never marks).
// A lane is meant to have one recording thread at a time; a lane shared by concurrent recorders still names a lane.
enum : uint32_t {
    kOqOneShot = 0,     // VulkanContext::begin/endSingleTimeCommands (createTextureBatch ends its own: it marks END itself)
    kOqWeld = 1,        // mesh_decimate_gpu grid weld (own submit + fence)
    kOqBuilder0 = 2,    // builder slot i -> kOqBuilder0 + i; slots past the table share the last lane
    kOqLanes = 16
};
// BEGIN mark: call right after vkBeginCommandBuffer. Returns the seq (0 = not marked: pass it on unchanged).
uint32_t oqwitBegin(VkDevice dev, VkCommandBuffer cmd, uint32_t lane, const char* site, int line);
// END mark: the last command before vkEndCommandBuffer. No-op for seq 0.
void oqwitEnd(VkCommandBuffer cmd, uint32_t lane, uint32_t seq);
// Host stamp after vkQueueSubmit returned VK_SUCCESS for that command buffer. No-op for seq 0.
void oqwitSubmitted(uint32_t lane, uint32_t seq);
// [OQWIT PLANT] DIAG ONLY: true exactly once, the first call after OPENGIRL_OQWIT_PLANT armed the lanes (never true when the
// env is unset). The caller then submits ONE empty one-shot through the real begin/endSingleTimeCommands, so lane 0 is
// guaranteed a submission inside the plant window even when every product one-shot retired at startup.
bool oqwitPlantProbeDue();

} // namespace gpufx
