#pragma once
// teleport_handler.h — Engine-side teleport state machine + cache clearing.
// Replaces Haskell IORef-based teleport state with a C++ state machine
// that owns TP phase transitions, timeout detection, and engine cache clearing.

#include <cstdint>
#include <string>
#include <atomic>
#include <chrono>
#include <mutex>

enum class TeleportPhase : uint32_t {
    Idle        = 0,  // No TP in progress
    Requested   = 1,  // TP request sent, waiting for TeleportFinish from sim
    Pending     = 2,  // TeleportFinish received, params ready
    Clearing    = 3,  // Engine caches being cleared
    Reconnecting = 4, // Haskell reconnecting UDP to new sim
    Loading     = 5,  // Loading screen, EQG restarting
    Complete    = 6,  // TP done (auto-transitions to Idle)
    Failed      = 7   // TP failed (stays until reset)
};

class TeleportHandler {
public:
    // Mark TP as requested (called by Haskell when sending TP request to sim)
    void setRequested();

    // Set pending TP params (called from EQG/UDP callback thread on TeleportFinish / CrossedRegion).
    // [XING-2] (lane-VIDEO 2026-12-13, owner log 12-13 L97984): a hand-off that arrives while a TP is
    // already being carried out (phase Pending..Loading, or Failed before its reset) is QUEUED, not
    // written over the TP in flight: the old code stored Pending there and advancePhase(Complete) then
    // stored Idle, so a second region crossing during the first one's loading screen was dropped and the
    // viewer stayed on a sim that no longer held the avatar. The queued one (the latest wins; an exact
    // duplicate of the TP in flight is ignored) becomes Pending when this TP completes or is reset.
    void setPending(const char* simIp, uint16_t simPort, uint64_t regionHandle,
                    const char* seedCap, uint8_t simAccess, uint32_t flags);

    // Clear engine-side caches: scene graph + palette manager.
    // Must be called from main/render thread.
    void clearEngineState();

    // Phase transitions (called by Haskell as it completes each step)
    void advancePhase(TeleportPhase newPhase);

    // Query
    TeleportPhase getPhase() const { return _phase.load(std::memory_order_acquire); }
    bool hasPending() const { return getPhase() == TeleportPhase::Pending; }
    bool isActive() const { return getPhase() != TeleportPhase::Idle; }

    // Seconds elapsed in current phase
    float getPhaseElapsed() const;

    // Reset to Idle (on failure or stuck timeout); a queued hand-off [XING-2] becomes Pending instead.
    void reset();

    // TP params (only valid when phase >= Pending)
    const char* getSimIp() const { return _simIp.c_str(); }
    uint16_t getSimPort() const { return _simPort; }
    uint64_t getRegionHandle() const { return _regionHandle; }
    const char* getSeedCap() const { return _seedCap.c_str(); }
    uint8_t getSimAccess() const { return _simAccess; }
    uint32_t getFlags() const { return _flags; }

    // Lifetime stats
    uint32_t getTpCount() const { return _tpCount; }

private:
    std::atomic<TeleportPhase> _phase{TeleportPhase::Idle};
    std::chrono::steady_clock::time_point _phaseStart{std::chrono::steady_clock::now()};

    // TP parameters (written by callback thread, read by main thread after phase gate)
    std::string _simIp;
    uint16_t _simPort = 0;
    uint64_t _regionHandle = 0;
    std::string _seedCap;
    uint8_t _simAccess = 0;
    uint32_t _flags = 0;

    uint32_t _tpCount = 0;

    // [XING-2] One mutex orders setPending's phase check + store against the phase changes that can
    // leave a TP (advancePhase, reset), so a hand-off can never be queued just after the queue was read.
    // The params above are now written only under it: in Idle/Requested (direct) or at a promotion.
    std::mutex _mu;
    bool _hasQueued = false;
    std::string _qSimIp;
    uint16_t _qSimPort = 0;
    uint64_t _qRegionHandle = 0;
    std::string _qSeedCap;
    uint8_t _qSimAccess = 0;
    uint32_t _qFlags = 0;

    // Caller holds _mu. Queued -> current params, phase Pending; false when nothing is queued.
    bool promoteQueuedLocked(const char* why);
};

// [XING-2] True when a hand-off arriving in this phase must wait for the TP in flight.
inline bool teleportHandoffMustQueue(TeleportPhase p) {
    return p != TeleportPhase::Idle && p != TeleportPhase::Requested;
}

// Singleton accessor
TeleportHandler& getTeleportHandler();
