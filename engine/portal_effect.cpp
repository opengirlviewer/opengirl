#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
/* portal_effect.cpp — Teleport portal visual effect
 *
 * Animated disc mesh with UV-scrolling swirl, particle rim emission,
 * and 5-state machine (IDLE/OPENING/ACTIVE/CLOSING/DONE).
 */

#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "portal_effect.h"
#include <cmath>
#include <cstring>
#include <cstdio>
#include <algorithm>

// ---- Lifecycle ----

void PortalEffect::init(VulkanContext* ctx) {
    _ctx = ctx;
    _portals.reserve(MAX_PORTALS);
    _particles.reserve(MAX_PARTICLES);
    createDiscMesh();
}

void PortalEffect::cleanup() {
    cleanupDiscMesh();
    _portals.clear();
    _particles.clear();
    _ctx = nullptr;
}

// ---- Disc mesh creation ----

// Vertex format: position (3) + texcoord (2) = 5 floats per vertex
struct DiscVertex {
    float pos[3];
    float uv[2];
};

void PortalEffect::createDiscMesh() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;

    // Generate disc vertices: center + ring
    const uint32_t vertCount = DISC_SEGMENTS + 1; // +1 for center
    std::vector<DiscVertex> vertices(vertCount);

    // Center vertex
    vertices[0] = { {0.0f, 0.0f, 0.0f}, {0.5f, 0.5f} };

    // Ring vertices
    for (uint32_t i = 0; i < DISC_SEGMENTS; i++) {
        float angle = (2.0f * 3.14159265f * i) / DISC_SEGMENTS;
        float cx = cosf(angle);
        float sy = sinf(angle);
        vertices[i + 1] = {
            {cx, 0.0f, sy},
            {0.5f + 0.5f * cx, 0.5f + 0.5f * sy}
        };
    }

    // Generate triangle fan indices
    _discIndexCount = DISC_SEGMENTS * 3;
    std::vector<uint16_t> indices(_discIndexCount);
    for (uint32_t i = 0; i < DISC_SEGMENTS; i++) {
        indices[i * 3 + 0] = 0;
        indices[i * 3 + 1] = static_cast<uint16_t>(i + 1);
        indices[i * 3 + 2] = static_cast<uint16_t>((i + 1) % DISC_SEGMENTS + 1);
    }

    // Create vertex buffer
    VkDeviceSize vbSize = sizeof(DiscVertex) * vertCount;
    _ctx->createVkBuffer(vbSize,
        VK_BUFFER_USAGE_VERTEX_BUFFER_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        _discVertexBuffer, _discVertexMemory);

    void* vbData;
    vkMapMemory(_ctx->device, _discVertexMemory, 0, vbSize, 0, &vbData);
    memcpy(vbData, vertices.data(), vbSize);
    vkUnmapMemory(_ctx->device, _discVertexMemory);

    // Create index buffer
    VkDeviceSize ibSize = sizeof(uint16_t) * _discIndexCount;
    _ctx->createVkBuffer(ibSize,
        VK_BUFFER_USAGE_INDEX_BUFFER_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        _discIndexBuffer, _discIndexMemory);

    void* ibData;
    vkMapMemory(_ctx->device, _discIndexMemory, 0, ibSize, 0, &ibData);
    memcpy(ibData, indices.data(), ibSize);
    vkUnmapMemory(_ctx->device, _discIndexMemory);
}

void PortalEffect::cleanupDiscMesh() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;

    if (_discIndexBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _discIndexBuffer, nullptr);
        vkFreeMemory(_ctx->device, _discIndexMemory, nullptr);
        _discIndexBuffer = VK_NULL_HANDLE;
    }
    if (_discVertexBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _discVertexBuffer, nullptr);
        vkFreeMemory(_ctx->device, _discVertexMemory, nullptr);
        _discVertexBuffer = VK_NULL_HANDLE;
    }
}

// ---- Portal management ----

uint32_t PortalEffect::createPortal(float x, float y, float z, float radius,
                                     float r, float g, float b) {
    if (_portals.size() >= MAX_PORTALS) {
        fprintf(stderr, "[PortalEffect] Max portals reached (%u)\n", MAX_PORTALS);
        return 0;
    }

    PortalInstance portal = {};
    portal.id = _nextId++;
    portal.state = PortalState::OPENING;
    portal.position[0] = x;
    portal.position[1] = y;
    portal.position[2] = z;
    portal.radius = radius;
    portal.rotation = 0.0f;
    portal.stateTime = 0.0f;
    portal.alpha = 0.0f;
    portal.color[0] = r;
    portal.color[1] = g;
    portal.color[2] = b;
    portal.particleTimer = 0.0f;

    _portals.push_back(portal);
    return portal.id;
}

void PortalEffect::updatePortal(uint32_t id, float deltaTime) {
    for (auto& portal : _portals) {
        if (portal.id != id) continue;

        portal.stateTime += deltaTime;
        portal.rotation += SWIRL_SPEED * deltaTime;

        switch (portal.state) {
        case PortalState::IDLE:
            // Waiting to be triggered
            break;

        case PortalState::OPENING: {
            float t = portal.stateTime / OPENING_DURATION;
            if (t >= 1.0f) {
                t = 1.0f;
                portal.state = PortalState::ACTIVE;
                portal.stateTime = 0.0f;
            }
            portal.alpha = easeInOutCubic(t);
            break;
        }

        case PortalState::ACTIVE:
            portal.alpha = 1.0f;
            // Emit rim particles
            updateParticles(portal, deltaTime);
            break;

        case PortalState::CLOSING: {
            float t = portal.stateTime / CLOSING_DURATION;
            if (t >= 1.0f) {
                t = 1.0f;
                portal.state = PortalState::DONE;
                portal.stateTime = 0.0f;
            }
            portal.alpha = 1.0f - easeInOutCubic(t);
            break;
        }

        case PortalState::DONE:
            portal.alpha = 0.0f;
            break;
        }

        return;
    }
}

void PortalEffect::destroyPortal(uint32_t id) {
    auto it = std::remove_if(_portals.begin(), _portals.end(),
        [id](const PortalInstance& p) { return p.id == id; });
    _portals.erase(it, _portals.end());
}

PortalState PortalEffect::getPortalState(uint32_t id) const {
    for (const auto& portal : _portals) {
        if (portal.id == id) return portal.state;
    }
    return PortalState::DONE;
}

// ---- Particle system ----

void PortalEffect::updateParticles(PortalInstance& portal, float dt) {
    // Update existing particles
    for (auto it = _particles.begin(); it != _particles.end(); ) {
        it->life -= dt;
        if (it->life <= 0.0f) {
            it = _particles.erase(it);
            continue;
        }
        // Move particle upward + outward
        it->position[0] += it->velocity[0] * dt;
        it->position[1] += it->velocity[1] * dt;
        it->position[2] += it->velocity[2] * dt;
        // Fade out
        it->color[3] = it->life;
        ++it;
    }

    // Spawn new particles on the rim
    portal.particleTimer += dt;
    float spawnInterval = 1.0f / PARTICLE_RATE;
    while (portal.particleTimer >= spawnInterval &&
           _particles.size() < MAX_PARTICLES) {
        portal.particleTimer -= spawnInterval;
        spawnParticle(portal);
    }
}

void PortalEffect::spawnParticle(const PortalInstance& portal) {
    // Spawn on portal rim at random angle
    float angle = (static_cast<float>(_nextId * 7 + _particles.size() * 13) / 100.0f);
    angle = fmodf(angle * 2.39996323f, 2.0f * 3.14159265f); // golden angle scatter

    float cx = cosf(angle) * portal.radius;
    float sz = sinf(angle) * portal.radius;

    PortalParticle p = {};
    p.position[0] = portal.position[0] + cx;
    p.position[1] = portal.position[1];
    p.position[2] = portal.position[2] + sz;

    // Velocity: slight upward + outward
    float outward = 0.3f;
    p.velocity[0] = cosf(angle) * outward;
    p.velocity[1] = 0.5f + 0.3f * fmodf(angle, 1.0f); // upward
    p.velocity[2] = sinf(angle) * outward;

    p.life = 0.8f + 0.4f * fmodf(angle * 3.7f, 1.0f);
    p.size = 0.03f + 0.02f * fmodf(angle * 2.1f, 1.0f);

    p.color[0] = portal.color[0];
    p.color[1] = portal.color[1];
    p.color[2] = portal.color[2];
    p.color[3] = 1.0f;

    _particles.push_back(p);
}

// ---- Easing ----

float PortalEffect::easeInOutCubic(float t) {
    if (t < 0.5f) {
        return 4.0f * t * t * t;
    } else {
        float f = (2.0f * t - 2.0f);
        return 0.5f * f * f * f + 1.0f;
    }
}
