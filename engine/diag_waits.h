// diag_waits.h — [GI2 r8 DIAG, lane M 2026-10-10] THROWAWAY: delete after the G2 freeze diagnosis
// (memory/lanes/lane-M_GI2_G2_DIAG_2026-10-10.md, Envy's amendment A2: every FREEZE frame's wall time attributed to named waits).
//
// Blocking-call trace, active only with OPENGIRL_LADDER_GPU_TRACE=1 (default absent: one cached bool test per call). A call
// >= 1 ms prints `[DIAG-WAIT] fn= tid= qpcMs= ms= site=file:line`; shorter calls accumulate per thread into one
// `[DIAG-WAIT] fn=small` line per 50 ms of total. qpcMs = absolute QPC ms = the perf CSV's qpcFrameMs clock.
//
// Same interposition as vram_ledger.h (which includes this header, so its ~30 translation units are covered): function-like
// macros rewrite CALLS only. Include it AFTER <vulkan/vulkan.h>. Implementations live in vram_ledger.cpp and reach the real
// entry points through the parenthesized form `(vkWaitForFences)(...)`.
#pragma once
#ifndef VK_VERSION_1_0
#error "diag_waits.h: include <vulkan/vulkan.h> first"
#endif

VkResult slDiagWaitForFences(VkDevice d, uint32_t n, const VkFence* f, VkBool32 all, uint64_t timeout, const char* file, int line);
VkResult slDiagQueueWaitIdle(VkQueue q, const char* file, int line);
VkResult slDiagDeviceWaitIdle(VkDevice d, const char* file, int line);
VkResult slDiagQueueSubmit(VkQueue q, uint32_t n, const VkSubmitInfo* si, VkFence f, const char* file, int line);
VkResult slDiagAcquireNextImageKHR(VkDevice d, VkSwapchainKHR sc, uint64_t timeout, VkSemaphore s, VkFence f, uint32_t* idx,
                                   const char* file, int line);
VkResult slDiagQueuePresentKHR(VkQueue q, const VkPresentInfoKHR* pi, const char* file, int line);
VkResult slDiagWaitSemaphores(VkDevice d, const VkSemaphoreWaitInfo* wi, uint64_t timeout, const char* file, int line);
void slDiagNoteMs(const char* fn, double qpcMs0, const char* file, int line);   /* any other blocking call the trace times */
double slDiagQpcMs();
bool slDiagWaitOn();
bool slDiagLineOk();   /* global cap: 400,000 trace lines per process (~44 MB), then one CAP line and silence */

#define vkWaitForFences(d_, n_, f_, a_, t_) slDiagWaitForFences((d_), (n_), (f_), (a_), (t_), __FILE__, __LINE__)
#define vkQueueWaitIdle(q_) slDiagQueueWaitIdle((q_), __FILE__, __LINE__)
#define vkDeviceWaitIdle(d_) slDiagDeviceWaitIdle((d_), __FILE__, __LINE__)
#define vkQueueSubmit(q_, n_, s_, f_) slDiagQueueSubmit((q_), (n_), (s_), (f_), __FILE__, __LINE__)
#define vkAcquireNextImageKHR(d_, sc_, t_, s_, f_, i_) slDiagAcquireNextImageKHR((d_), (sc_), (t_), (s_), (f_), (i_), __FILE__, __LINE__)
#define vkQueuePresentKHR(q_, p_) slDiagQueuePresentKHR((q_), (p_), __FILE__, __LINE__)
#define vkWaitSemaphores(d_, w_, t_) slDiagWaitSemaphores((d_), (w_), (t_), __FILE__, __LINE__)
