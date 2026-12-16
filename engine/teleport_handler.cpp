// teleport_handler.cpp — Engine-side teleport state machine.
// See teleport_handler.h for design overview.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "teleport_handler.h"
#include "renderer_api.h"
#include <cstdio>
#include <cstdlib>

// [XING-2] Default ON. OPENGIRL_XING2=0 (read once) restores the old behaviour: a hand-off during a TP is
// stored over the TP in flight and that TP's Complete wipes it (tp-xing-selftest's NEGCTL runs this way).
static bool xing2On() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_XING2");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

// ======================================================================
// Singleton
// ======================================================================

static TeleportHandler g_teleportHandler;

TeleportHandler& getTeleportHandler() {
    return g_teleportHandler;
}

// ======================================================================
// Implementation
// ======================================================================

void TeleportHandler::setRequested() {
    std::lock_guard<std::mutex> lk(_mu);
    auto cur = _phase.load(std::memory_order_acquire);
    if (cur != TeleportPhase::Idle) {
        fprintf(stderr, "[TP-CPP] setRequested ignored — already in phase %u\n",
                static_cast<uint32_t>(cur));
        return;
    }
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(TeleportPhase::Requested, std::memory_order_release);
    fprintf(stderr, "[TP-CPP] Requested\n");
}

void TeleportHandler::setPending(const char* simIp, uint16_t simPort,
                                  uint64_t regionHandle, const char* seedCap,
                                  uint8_t simAccess, uint32_t flags) {
    std::lock_guard<std::mutex> lk(_mu);
    auto cur = _phase.load(std::memory_order_acquire);
    if (xing2On() && teleportHandoffMustQueue(cur)) {
        // [XING-2] A TP is being carried out: never overwrite its params (the main thread reads them)
        // and never let its Complete wipe this one. Hold it; the latest hand-off wins.
        const std::string ip = simIp ? simIp : "";
        if (ip == _simIp && simPort == _simPort && regionHandle == _regionHandle) {
            fprintf(stderr, "[XING-2] hand-off %s:%u during phase %u = the TP in flight, ignored\n",
                    ip.c_str(), simPort, static_cast<uint32_t>(cur));
            return;
        }
        if (_hasQueued) {
            fprintf(stderr, "[XING-2] queued %s:%u replaces queued %s:%u\n",
                    ip.c_str(), simPort, _qSimIp.c_str(), _qSimPort);
        }
        _qSimIp = ip;
        _qSimPort = simPort;
        _qRegionHandle = regionHandle;
        _qSeedCap = seedCap ? seedCap : "";
        _qSimAccess = simAccess;
        _qFlags = flags;
        _hasQueued = true;
        fprintf(stderr, "[XING-2] queued %s:%u (TP to %s:%u in phase %u): it runs when this TP ends\n",
                _qSimIp.c_str(), _qSimPort, _simIp.c_str(), _simPort, static_cast<uint32_t>(cur));
        return;
    }
    // Write params first, then atomically set phase (acquire-release ordering
    // ensures main thread sees params after it reads Pending phase).
    _simIp = simIp ? simIp : "";
    _simPort = simPort;
    _regionHandle = regionHandle;
    _seedCap = seedCap ? seedCap : "";
    _simAccess = simAccess;
    _flags = flags;
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(TeleportPhase::Pending, std::memory_order_release);
    fprintf(stderr, "[TP-CPP] Pending: %s:%u\n", _simIp.c_str(), _simPort);
}

void TeleportHandler::clearEngineState() {
    fprintf(stderr, "[TP-CPP] Clearing engine state\n");
    // Clear C++ scene graph (committed draw lists) so loading screen
    // doesn't render stale objects from the old sim.
    Renderer_SceneClear();
    // NOTE: draw_builder cache flush (g_textureCache, g_materialCache) is
    // called from teleport_clear_engine_state() in renderer_c_api.cpp — the
    // DLL boundary, not here — because draw_builder.h uses __declspec(dllexport)
    // which can't be resolved from the static lib.
    // NOTE: Do NOT call Renderer_PaletteClear() here. Haskell-side
    // sgPaletteIdCacheRef/sgEyePaletteIdRef hold palette IDs that
    // reference C++ PaletteManager entries. Clearing the PaletteManager
    // without also clearing those refs causes use-after-free (distorted
    // avatars). Palette cleanup happens via the existing render-side
    // invalidation path.
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(TeleportPhase::Clearing, std::memory_order_release);
    fprintf(stderr, "[TP-CPP] Engine state cleared (scene graph + draw caches)\n");
}

bool TeleportHandler::promoteQueuedLocked(const char* why) {
    if (!_hasQueued) return false;
    _simIp = _qSimIp;
    _simPort = _qSimPort;
    _regionHandle = _qRegionHandle;
    _seedCap = _qSeedCap;
    _simAccess = _qSimAccess;
    _flags = _qFlags;
    _hasQueued = false;
    _qSimIp.clear();
    _qSeedCap.clear();
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(TeleportPhase::Pending, std::memory_order_release);
    fprintf(stderr, "[XING-2] %s -> queued hand-off now Pending: %s:%u\n", why, _simIp.c_str(), _simPort);
    fprintf(stderr, "[TP-CPP] Pending: %s:%u\n", _simIp.c_str(), _simPort);
    return true;
}

void TeleportHandler::advancePhase(TeleportPhase newPhase) {
    std::lock_guard<std::mutex> lk(_mu);
    auto old = _phase.load(std::memory_order_acquire);
    if (newPhase == TeleportPhase::Complete && old == TeleportPhase::Pending && xing2On()) {
        // [XING-2] The live path completes from Loading. Pending here means a hand-off became Pending
        // on another thread while this TP ran (a reset that promoted a queued one, or a hand-off after a
        // reset to Idle): this TP still counts, and that hand-off must not be wiped.
        _tpCount++;
        fprintf(stderr, "[XING-2] TP #%u complete while a hand-off is Pending (%s:%u): kept Pending\n",
                _tpCount, _simIp.c_str(), _simPort);
        return;
    }
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(newPhase, std::memory_order_release);

    if (newPhase == TeleportPhase::Complete) {
        _tpCount++;
        if (!promoteQueuedLocked("TP complete")) {
            fprintf(stderr, "[TP-CPP] TP #%u complete — resetting to Idle\n", _tpCount);
            _phase.store(TeleportPhase::Idle, std::memory_order_release);
        } else {
            fprintf(stderr, "[TP-CPP] TP #%u complete — next hand-off Pending\n", _tpCount);
        }
    } else {
        fprintf(stderr, "[TP-CPP] Phase %u -> %u\n",
                static_cast<uint32_t>(old), static_cast<uint32_t>(newPhase));
    }
}

float TeleportHandler::getPhaseElapsed() const {
    auto now = std::chrono::steady_clock::now();
    return std::chrono::duration<float>(now - _phaseStart).count();
}

void TeleportHandler::reset() {
    std::lock_guard<std::mutex> lk(_mu);
    auto old = _phase.load(std::memory_order_acquire);
    fprintf(stderr, "[TP-CPP] Reset (was phase %u, elapsed %.1fs)\n",
            static_cast<uint32_t>(old), getPhaseElapsed());
    // [XING-2] A hand-off that arrived during the TP being given up is where the avatar now is.
    if (promoteQueuedLocked("reset")) return;
    _simIp.clear();
    _simPort = 0;
    _regionHandle = 0;
    _seedCap.clear();
    _simAccess = 0;
    _flags = 0;
    _phaseStart = std::chrono::steady_clock::now();
    _phase.store(TeleportPhase::Idle, std::memory_order_release);
}
