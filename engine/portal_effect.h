#pragma once

#include "vk_context.h"
#include <cstdint>
#include <vector>

// ======================================================================
// PortalEffect — Teleport portal visual effect
//
// Animated disc mesh with UV-scrolling swirl shader and particle rim.
// 5-state machine: IDLE -> OPENING -> ACTIVE -> CLOSING -> DONE
// Exposed to Haskell via C FFI in renderer_c_api.h
// ======================================================================

enum class PortalState : uint32_t {
    IDLE    = 0,
    OPENING = 1,
    ACTIVE  = 2,
    CLOSING = 3,
    DONE    = 4,
};

// Per-portal instance data
struct PortalInstance {
    uint32_t id;
    PortalState state;
    float position[3];       // world-space center
    float radius;            // disc radius (meters)
    float rotation;          // current swirl rotation (radians)
    float stateTime;         // time elapsed in current state (seconds)
    float alpha;             // current opacity (0..1, animated during open/close)
    float color[3];          // portal tint color (RGB)
    float particleTimer;     // timer for particle emission
};

// Push constant data for portal rendering
struct PortalPushConstants {
    float model[16];         // model matrix (positions disc in world)
    float color[4];          // rgba (portal tint + alpha)
    float params[4];         // x=time, y=rotation, z=radius, w=state
};

// Particle vertex for portal rim effect
struct PortalParticle {
    float position[3];       // world position
    float velocity[3];       // velocity
    float life;              // remaining life (0..1)
    float size;              // particle size
    float color[4];          // rgba
};

class PortalEffect {
public:
    void init(VulkanContext* ctx);
    void cleanup();

    // Create a new portal at the given position. Returns portal ID.
    uint32_t createPortal(float x, float y, float z, float radius,
                          float r, float g, float b);

    // Update portal state machine (call once per frame with delta time).
    void updatePortal(uint32_t id, float deltaTime);

    // Destroy a portal (immediately removes it).
    void destroyPortal(uint32_t id);

    // Get current portal state
    PortalState getPortalState(uint32_t id) const;

    // Get all active portals for rendering
    const std::vector<PortalInstance>& getActivePortals() const { return _portals; }

    // Timing constants
    static constexpr float OPENING_DURATION = 0.8f;   // seconds
    static constexpr float CLOSING_DURATION = 0.6f;   // seconds
    static constexpr float SWIRL_SPEED      = 2.0f;   // radians/second
    static constexpr float PARTICLE_RATE    = 30.0f;  // particles/second
    static constexpr uint32_t MAX_PARTICLES = 256;
    static constexpr uint32_t MAX_PORTALS   = 16;
    static constexpr uint32_t DISC_SEGMENTS = 32;     // tessellation of disc mesh

private:
    VulkanContext* _ctx = nullptr;
    std::vector<PortalInstance> _portals;
    std::vector<PortalParticle> _particles;
    uint32_t _nextId = 1;

    // Disc mesh GPU resources
    VkBuffer _discVertexBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _discVertexMemory = VK_NULL_HANDLE;
    VkBuffer _discIndexBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _discIndexMemory = VK_NULL_HANDLE;
    uint32_t _discIndexCount = 0;

    void createDiscMesh();
    void cleanupDiscMesh();
    void updateParticles(PortalInstance& portal, float dt);
    void spawnParticle(const PortalInstance& portal);

    // Easing function for smooth open/close
    static float easeInOutCubic(float t);
};
