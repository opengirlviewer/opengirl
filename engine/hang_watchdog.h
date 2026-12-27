// hang_watchdog.h — engine-side hang watchdog (freeze-forensics hotfix C, 2026-08-01).
//
// == Why this exists
//
// `_FREEZE_FORENSICS_2026-08-01.md` convicted a GHC RTS livelock: the sole thread
// executing user code was spinning in `updateRemembSetPushStack+0x130`, a four-
// instruction register-only loop with **no memory operand**, so it could never
// observe the flag change that would release it. 94 of the process's 95 threads were
// parked in kernel waits behind the GC rendezvous it never completed.
//
// The load-bearing observation for THIS module is in §3 and §5 of that report:
//
//   > every other thread is in a kernel wait ... it excludes `sl-engine-dll.dll`
//   > entirely — no thread has a RIP in the engine DLL
//   > the engine C++ worker threads do not participate in GHC's GC at all, so they
//   > keep running
//
// So a monitor thread **owned by the engine** stays alive and schedulable through the
// exact failure mode that wedges every Haskell capability. It is the only place in the
// process from which the hang can be observed at all.
//
// == The heartbeat: `VulkanEngine::_frameCount`
//
// `endFrameBody()` bumps `_frameCount` and calls 'HangWatchdog_FrameTick' with the
// post-increment value (the same place, and for the same reason, that
// `ThreadLedger_FrameTick` is called).
//
// **Why THIS counter stops when Haskell spins.** A completed frame requires a Haskell
// FFI call, every time, with no engine-internal path that can substitute for it:
//
//     Haskell render loop
//       -> renderer_end_frame()         (renderer_c_api.cpp:445, the DLL export)
//         -> Renderer_EndFrame()        (renderer_api.cpp:256)
//           -> VulkanEngine::endFrame() (vk_engine.cpp:5444)
//              |
//              +-- engine-frame-thread OFF: calls endFrameBody() inline  [increment]
//              +-- engine-frame-thread ON (the default, _engineThreadDepth=2):
//                  kicks `_engineThread` and joins it; that thread runs
//                  runFrameJob() -> endFrameBody()                       [increment]
//
// The engine frame thread is **kick-and-join per frame, never free-running** — it parks
// on `_engineThreadCv` until a frame is handed to it. So on either path the increment
// happens if and only if Haskell called across the FFI. A wedged Haskell capability
// means no kick, no frame body, no increment.
//
// Contrast with the counters that KEPT MOVING through the 2026-08-01 freeze — the J2C
// decode pool's `s_ncHist` (`j2c_decode.cpp:155`, `[TEX-NCHIST]` advancing 21501→22001)
// and the mip-blit lane (`[MIP-BLIT]`). Those live on engine-owned pools that are not
// kicked by the frame loop, do not participate in GHC's GC, and would have reported the
// process perfectly healthy for as long as it stayed hung. Any heartbeat taken from a
// decode or staging thread is therefore useless for this failure; it has to come from
// the frame loop.
//
// == What a stalled heartbeat proves, and what it does not
//
// It proves **frames stopped completing**. It does NOT by itself prove the Haskell side
// is at fault — the engine frame thread wedging (a GPU hang, a lost fence) would look
// identical from here. Discriminating is the job of the stall REPORT, not the trigger:
// on fire the watchdog samples every thread's CPU over 1 s and resolves the busiest
// thread's instruction pointer to `module+offset`. `opengirl.exe+0x...` names the RTS
// (as it did on 2026-08-01); `sl-engine-dll.dll+0x...` would name the engine. It also
// prints the Haskell frame phase from the crash-crumb cell ('HangWatchdog_SetPhasePtr'),
// so the last phase Haskell entered is on the record either way.
//
// Catching both failures with one trigger is a feature. Neither one is currently
// observable at all.
//
// == What it does NOT do
//
// **It never kills the process.** A live hung process is the evidence; the owner may
// want to attach to it, and terminating it would have destroyed the very dump that
// produced the diagnosis above. The watchdog logs loudly, writes ONE minidump, and then
// keeps narrating the stall.
//
// == Configuration (default-ON, opt-OUT only, per the project rule)
//
//   OPENGIRL_HANGWD_SEC=N          stall threshold in seconds (default 15; **0 disables**)
//   OPENGIRL_HANGWD_ARM_FRAMES=N   arm only after N completed frames (default 300).
//                                  Boot shader compilation and the first cold-load
//                                  frames are legitimately slow; arming late costs
//                                  nothing because the hazard is a steady-state one.
//   OPENGIRL_HANGWD_DIR=path       directory for the dump. Default
//                                  `C:\crash_dump_archive\auto` when C:\crash_dump_archive
//                                  exists — where this project's in-process auto-dumps
//                                  already go — else `logs` beside the exe; created on demand.
//                                  File is `opengirl_<pid>_hang.dmp`, matching the
//                                  existing `opengirl_<pid>_<tag>.dmp` naming.
//   OPENGIRL_HANGWD_DUMP=1         also write a minidump (default 0: log only, the write can freeze the program).
//   OPENGIRL_AUTODUMP=0            also honoured — the pre-existing opt-out for the
//                                  pageguard auto-dump, same operator intent.

#pragma once

#include <cstdint>

// Called once per completed frame, from `VulkanEngine::endFrameBody()` and from
// `VulkanEngine::submitAndPresent()` — i.e. at BOTH `_frameCount` increment sites,
// mirroring `ThreadLedger_FrameTick` exactly. The split-frame path is currently dormant
// (`OpenGirl.hs` does not call `rendererSubmitAndPresent`), but a heartbeat wired to
// only one of two increment sites is a false-positive generator the day the other path
// is switched on.
//
// Hot-path cost is one relaxed atomic store plus one relaxed atomic load — nothing else,
// ever, on the frame path.
//
// Starts the monitor thread lazily on the first call, so the watchdog cannot outlive a
// process that never rendered and needs no wiring in engine init.
void HangWatchdog_FrameTick(uint64_t frameCount);

// [OODREBUILD] (2026-09-29): a frame DELIBERATELY skipped because the surface is 0x0
// (window minimized) is liveness, not a stall. Resets the stall clock without advancing
// the completed-frame count. One relaxed atomic add; only on the skip path.
void HangWatchdog_IdleTick();

// Hand the watchdog the off-heap Haskell frame-phase cell — the same `crashPhasePtr`
// the VEH crash-crumb handler already receives (`renderer_register_crash_crumbs`,
// renderer_c_api.cpp:278), written by `pokePhase` (app/OpenGirl.hs:5378) at each frame
// phase boundary.
//
// On a stall this is the cheapest possible answer to "where was Haskell?": phase 41 =
// pre-prepareFrame, 42 = pre-beginFrame, 8 = pre-endFrame. A plain read of one
// off-heap machine word — no Haskell re-entry, no RTS involvement, safe from a wedged
// process. Optional: unset, the watchdog just omits the phase line.
//
// Passed in rather than reached for, because this module lives in `sl-engine-lib` and
// the crumb pointer lives in `renderer_c_api.cpp` (the DLL). A direct reference would
// break the `sl-engine-tests` link, which uses the lib without the C API TU.
void HangWatchdog_SetPhasePtr(const long long* phasePtr);

// Stop and join the monitor thread. Called FIRST in `VulkanEngine::cleanup()`.
//
// Shutdown is itself an unbounded stall with zero frame advance (`vkDeviceWaitIdle`,
// pool drains), so a watchdog still running during teardown is a guaranteed false
// positive that would write a multi-GB dump every time the viewer closes. Stopping it
// before teardown begins removes that class outright. Idempotent; safe if never started.
void HangWatchdog_Shutdown();

// [TERMDUMP] (2026-11-23) Read-only view of the phase cell above, for the std::terminate handler in
// renderer_api.cpp: the cell's value, or kHangWatchdogPhaseUnset while no cell is registered.
constexpr long long kHangWatchdogPhaseUnset = INT64_MIN;
long long HangWatchdog_PhaseNow();

// [TERMDUMP] The std::terminate handler's dump: opengirl_<pid>_terminate.dmp in the hang dump dir, SMALL
// always (OPENGIRL_HANGWD_FULL is not read); then the newest 2 terminate dumps there are kept and older
// ones deleted (own pattern only). DEFAULT ON; opt-out OPENGIRL_TERMDUMP=0 or OPENGIRL_AUTODUMP=0.
// Runs on the dying thread; lines: [TERMDUMP] dump WRITTEN / SKIPPED / FAILED, then [TERMDUMP] prune.
void HangWatchdog_WriteTermDump();

// [TERMDUMP-2] logq.cpp's SIGABRT handler's dump: opengirl_<pid>_abort.dmp in the same dir, SMALL always, newest
// 2 abort dumps kept (own pattern only); same opt-outs. ONE terminate-or-abort dump per process: the two writers
// share a once-flag and the loser prints [TERMDUMP] dump SKIPPED (already written). The hang watchdog's dump
// (tag "hang") is NOT under that flag.
void HangWatchdog_WriteAbortDump();

// [DUMP-B] (2026-12-01) Fault stash for the dumps above. Called by the first-hook VEH (renderer_c_api.cpp
// veh_crumb_handler) on EVERY 0xC0000005, handled or not; `exceptionPointers` is that handler's
// EXCEPTION_POINTERS* (void* so this header stays <cstdint>-only). Async-safe: no allocation, no CRT stdio, no
// lock. Every call counts the AV and keeps the LAST one's tid / rip / fault address; only the FIRST call copies
// its record and CONTEXT in full. A terminate or abort dump then carries that first AV as its exception stream
// (`.ecxr` lands on it) plus the 4 KB pages its 17 general registers point at (<= 69,632 B); any dump taken with
// a count above 0 (hang dumps too) carries one comment stream with the counts. Register VALUES are fault-time;
// the PAGES are read when the dump is written, so their bytes are dump-time, not fault-time.
void HangWatchdog_NoteAv(const void* exceptionPointers);
