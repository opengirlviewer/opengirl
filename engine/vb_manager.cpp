#include "vb_manager.h"
#include "renderer_api.h"

#include <cstring>
#include <cmath>
#include <vector>
#include <cstdio>
#include <algorithm>

// ======================================================================
// VB Manager -- Phase 12A-4
//
// Engine-owned vertex buffer management. Ported from shim_vertex_buffer.cpp.
// ======================================================================

// Viewer attribute sizes (bytes per vertex, matching INT-SHIM-001 section 2.2)
static constexpr uint32_t kAttrSize[VB_TYPE_MAX] = {
    16, // TYPE_VERTEX     (LLVector4)
    16, // TYPE_NORMAL     (LLVector4)
     8, // TYPE_TEXCOORD0  (LLVector2)
     8, // TYPE_TEXCOORD1  (LLVector2)
     8, // TYPE_TEXCOORD2  (LLVector2)
     8, // TYPE_TEXCOORD3  (LLVector2)
     4, // TYPE_COLOR      (LLColor4U)
     4, // TYPE_EMISSIVE   (LLColor4U)
    16, // TYPE_TANGENT    (LLVector4)
     4, // TYPE_WEIGHT     (F32)
    16, // TYPE_WEIGHT4    (LLVector4)
    16, // TYPE_CLOTHWEIGHT(LLVector4)
     8, // TYPE_JOINT      (U64 = 4x U16)
     0, // TYPE_TEXTURE_INDEX (packed in position.w, no extra bytes)
};

// --- Helpers ---

static inline void safeNormalize3(float* v, float fx, float fy, float fz) {
    float len = sqrtf(v[0]*v[0] + v[1]*v[1] + v[2]*v[2]);
    if (len > 1e-6f) {
        float inv = 1.0f / len;
        v[0] *= inv; v[1] *= inv; v[2] *= inv;
    } else {
        v[0] = fx; v[1] = fy; v[2] = fz;
    }
}

static inline void safeNormalizeTangent(float* v) {
    float len = sqrtf(v[0]*v[0] + v[1]*v[1] + v[2]*v[2]);
    if (len > 1e-6f) {
        float inv = 1.0f / len;
        v[0] *= inv; v[1] *= inv; v[2] *= inv;
        // v[3] (handedness) preserved as-is
    } else {
        v[0] = 1.0f; v[1] = 0.0f; v[2] = 0.0f; v[3] = 1.0f;
    }
}

// ======================================================================
// Vertex Conversion
// ======================================================================

void VBManager::convertVertices(const uint8_t* mappedData,
                                const uint32_t offsets[VB_TYPE_MAX],
                                uint32_t typeMask,
                                uint32_t numVerts,
                                PBRVertex* outVertices) {
    const bool hasPos     = (typeMask & VBAttrType::VERTEX)    != 0;
    const bool hasNormal  = (typeMask & VBAttrType::NORMAL)    != 0;
    const bool hasUV0     = (typeMask & VBAttrType::TEXCOORD0) != 0;
    const bool hasTangent = (typeMask & VBAttrType::TANGENT)   != 0;
    const bool hasColor   = (typeMask & VBAttrType::COLOR)     != 0;

    for (uint32_t i = 0; i < numVerts; i++) {
        PBRVertex& v = outVertices[i];

        // Position: LLVector4 (16B) -> float[3]
        if (hasPos) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[0] + i * 16);
            v.pos[0] = src[0];
            v.pos[1] = src[1];
            v.pos[2] = src[2];
        } else {
            v.pos[0] = v.pos[1] = v.pos[2] = 0.0f;
        }

        // Normal: LLVector4 (16B) -> float[3], normalized with zero fallback
        if (hasNormal) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[1] + i * 16);
            v.normal[0] = src[0];
            v.normal[1] = src[1];
            v.normal[2] = src[2];
            safeNormalize3(v.normal, 0.0f, 1.0f, 0.0f);
        } else {
            v.normal[0] = 0.0f;
            v.normal[1] = 1.0f;
            v.normal[2] = 0.0f;
        }

        // TexCoord0: LLVector2 (8B) -> float[2]
        if (hasUV0) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[2] + i * 8);
            v.texCoord[0] = src[0];
            v.texCoord[1] = src[1];
        } else {
            v.texCoord[0] = v.texCoord[1] = 0.0f;
        }

        // Tangent: LLVector4 (16B) -> float[4], normalized xyz with zero fallback
        if (hasTangent) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[8] + i * 16);
            v.tangent[0] = src[0];
            v.tangent[1] = src[1];
            v.tangent[2] = src[2];
            v.tangent[3] = src[3];
            safeNormalizeTangent(v.tangent);
        } else {
            v.tangent[0] = 1.0f;
            v.tangent[1] = 0.0f;
            v.tangent[2] = 0.0f;
            v.tangent[3] = 1.0f;
        }

        // Vertex color: LLColor4U (4B RGBA uint8) -> uint8_t[4]
        if (hasColor) {
            const uint8_t* src = mappedData + offsets[6] + i * 4;
            v.color[0] = src[0];
            v.color[1] = src[1];
            v.color[2] = src[2];
            v.color[3] = src[3];
        }
        // else: default {255,255,255,255} from struct initializer
    }
}

void VBManager::convertSkinnedVertices(const uint8_t* mappedData,
                                        const uint32_t offsets[VB_TYPE_MAX],
                                        uint32_t typeMask,
                                        uint32_t numVerts,
                                        SkinnedPBRVertex* outVertices) {
    const bool hasPos      = (typeMask & VBAttrType::VERTEX)    != 0;
    const bool hasNormal   = (typeMask & VBAttrType::NORMAL)    != 0;
    const bool hasUV0      = (typeMask & VBAttrType::TEXCOORD0) != 0;
    const bool hasTangent  = (typeMask & VBAttrType::TANGENT)   != 0;
    const bool hasColor    = (typeMask & VBAttrType::COLOR)     != 0;
    const bool hasWeight4  = (typeMask & VBAttrType::WEIGHT4)   != 0;
    const bool hasJoint    = (typeMask & VBAttrType::JOINT)     != 0;

    for (uint32_t i = 0; i < numVerts; i++) {
        SkinnedPBRVertex& v = outVertices[i];

        // Position
        if (hasPos) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[0] + i * 16);
            v.pos[0] = src[0]; v.pos[1] = src[1]; v.pos[2] = src[2];
        } else {
            v.pos[0] = v.pos[1] = v.pos[2] = 0.0f;
        }

        // Normal (normalized with zero fallback)
        if (hasNormal) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[1] + i * 16);
            v.normal[0] = src[0]; v.normal[1] = src[1]; v.normal[2] = src[2];
            safeNormalize3(v.normal, 0.0f, 1.0f, 0.0f);
        } else {
            v.normal[0] = 0.0f; v.normal[1] = 1.0f; v.normal[2] = 0.0f;
        }

        // TexCoord0
        if (hasUV0) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[2] + i * 8);
            v.texCoord[0] = src[0]; v.texCoord[1] = src[1];
        } else {
            v.texCoord[0] = v.texCoord[1] = 0.0f;
        }

        // Tangent (normalized xyz with zero fallback)
        if (hasTangent) {
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[8] + i * 16);
            v.tangent[0] = src[0]; v.tangent[1] = src[1]; v.tangent[2] = src[2]; v.tangent[3] = src[3];
            safeNormalizeTangent(v.tangent);
        } else {
            v.tangent[0] = 1.0f; v.tangent[1] = 0.0f; v.tangent[2] = 0.0f; v.tangent[3] = 1.0f;
        }

        // Vertex color: LLColor4U (4B RGBA uint8) -> uint8_t[4]
        if (hasColor) {
            const uint8_t* src = mappedData + offsets[6] + i * 4;
            v.color[0] = src[0]; v.color[1] = src[1]; v.color[2] = src[2]; v.color[3] = src[3];
        }
        // else: default {255,255,255,255} from struct initializer

        // Joint weights and indices:
        // When TYPE_JOINT is present: WEIGHT4 = plain weights, JOINT = 4x U16 indices
        // When TYPE_JOINT is absent:  WEIGHT4 = packed format (floor=jointIndex, fract=weight)
        // The packed format is used by the viewer for avatar rigged meshes (INT-AVA-001).
        if (hasWeight4 && !hasJoint) {
            // Packed format: unpack floor(val)=jointIndex, fract(val)=weight
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[10] + i * 16);
            for (int j = 0; j < 4; j++) {
                float w = src[j];
                if (std::isnan(w) || std::isinf(w) || w < 0.0f) {
                    v.jointIndices[j] = 0;
                    v.jointWeights[j] = 0.0f;
                    continue;
                }
                float idx = floorf(w);
                // Clamp joint index to safe range (LL_MAX_JOINTS_PER_MESH_OBJECT = 150)
                if (idx > 149.0f) idx = 0.0f;
                v.jointIndices[j] = static_cast<uint32_t>(idx);
                v.jointWeights[j] = w - floorf(w);
            }
            // If all weights are zero, bind fully to joint 0
            float wsum = v.jointWeights[0] + v.jointWeights[1] + v.jointWeights[2] + v.jointWeights[3];
            if (wsum < 1e-6f) {
                v.jointWeights[0] = 1.0f;
                v.jointIndices[0] = 0;
            }
        } else if (hasWeight4) {
            // Plain weights (TYPE_JOINT carries the indices separately)
            const float* src = reinterpret_cast<const float*>(mappedData + offsets[10] + i * 16);
            v.jointWeights[0] = src[0]; v.jointWeights[1] = src[1];
            v.jointWeights[2] = src[2]; v.jointWeights[3] = src[3];
            /* R93w-APPLIED-v1 SKIN-WEIGHT GUARD. The packed branch above has had both a
             * finite/negative test and a zero-sum test since INT-AVA-001; this branch had NEITHER, and a
             * raw copy of four floats is enough to produce NaN two different ways:
             *   (a) a NaN/Inf weight makes the blended skin matrix non-finite;
             *   (b) an all-zero WEIGHT4 gives skin = 0*M0+0*M1+0*M2+0*M3 = the ZERO MATRIX, so
             *       normalize(mat3(skin) * normal) is normalize(0,0,0) = NaN -- with NO NaN anywhere
             *       upstream, which is why this one matters: it needs no corrupted data, only a vertex
             *       whose weights are all zero.
             * Either way fragNormal is NaN and the normal G-buffer layer is NaN at that pixel, and
             * lighting.frag:287 `if (length(N) < 0.01)` does NOT catch it (`length(NaN) < 0.01` is false).
             * The guards below mirror the packed branch. jointIndices is deliberately NOT written here:
             * the hasJoint block that follows overwrites it from TYPE_JOINT, so an index write at this
             * point would be silently discarded -- a guard that looks present and does nothing. */
            static unsigned long long r93w_plain = 0, r93w_badW = 0, r93w_zeroSum = 0;
            ++r93w_plain;
            /* R93w POSITIVE CONTROL, added after the first draft repeated the very mistake this session
             * keeps finding: [WEIGHTGUARD] only prints INSIDE the zero-sum branch, so "no lines" is
             * ambiguous between "no zero-sum weights" and "this branch never ran at all". Same failure
             * mode as [JOINTNAN] before its control, and as [GENLOD-PROF] printing 0 times in a shipping
             * leg. This line prints on the first vertex through the branch and every 500,000 after, so
             * `zeroSum=0` can always be read next to `plain=N` instead of taken on trust. */
            if (r93w_plain == 1ull || (r93w_plain % 500000ull) == 0ull) {
                std::printf("[WEIGHTGUARD-SUM] plain=%llu badW=%llu zeroSum=%llu\n",
                            r93w_plain, r93w_badW, r93w_zeroSum);
                std::fflush(stdout);
            }
            for (int j = 0; j < 4; ++j) {
                const float w = v.jointWeights[j];
                if (std::isnan(w) || std::isinf(w) || w < 0.0f) { v.jointWeights[j] = 0.0f; ++r93w_badW; }
            }
            const float wsum = v.jointWeights[0] + v.jointWeights[1] + v.jointWeights[2] + v.jointWeights[3];
            /* De Morgan on purpose: `!(wsum >= 1e-6f)` rejects a zero sum AND a NaN sum, where the
             * packed branch's `wsum < 1e-6f` would let NaN through. */
            if (!(wsum >= 1e-6f)) {
                v.jointWeights[0] = 1.0f;
                v.jointWeights[1] = v.jointWeights[2] = v.jointWeights[3] = 0.0f;
                if (++r93w_zeroSum <= 5ull || (r93w_zeroSum % 1000ull) == 0ull) {
                    std::printf("[WEIGHTGUARD] unusable WEIGHT4 sum: bound to slot 0 | n=%llu plain=%llu badW=%llu wsum=%g"
                                " w=(%g,%g,%g,%g)\n",
                                r93w_zeroSum, r93w_plain, r93w_badW, (double)wsum,
                                (double)src[0], (double)src[1], (double)src[2], (double)src[3]);
                    std::fflush(stdout);
                }
            }
        } else {
            v.jointWeights[0] = 1.0f;
            v.jointWeights[1] = v.jointWeights[2] = v.jointWeights[3] = 0.0f;
        }

        // Joint indices from TYPE_JOINT (only when present; packed path above handles the else)
        if (hasJoint) {
            const uint16_t* src = reinterpret_cast<const uint16_t*>(mappedData + offsets[12] + i * 8);
            v.jointIndices[0] = src[0]; v.jointIndices[1] = src[1];
            v.jointIndices[2] = src[2]; v.jointIndices[3] = src[3];
        } else if (!hasWeight4) {
            // No skinning data at all -- default to joint 0, full weight
            v.jointIndices[0] = v.jointIndices[1] = v.jointIndices[2] = v.jointIndices[3] = 0;
        }
        // else: indices already set in hasWeight4 && !hasJoint branch above
    }
}

// ======================================================================
// Content Fingerprint
// ======================================================================

uint64_t VBManager::computeFingerprint(const uint8_t* mappedData,
                                        uint32_t typeMask,
                                        uint32_t numVerts,
                                        uint32_t numIndices,
                                        uint32_t indicesStride) {
    // FNV-1a 64-bit hash: metadata + first vertex position (1 memory read).
    uint64_t h = 0xcbf29ce484222325ULL;
    auto mix = [&](uint64_t val) {
        h ^= val;
        h *= 0x100000001b3ULL;
    };

    mix(typeMask);
    mix(numVerts);
    mix(numIndices);
    mix(indicesStride);

    // Sample first vertex position only (12 bytes, 1 cache line)
    if (mappedData && numVerts > 0) {
        uint64_t lo;
        uint32_t hi;
        memcpy(&lo, mappedData, 8);
        memcpy(&hi, mappedData + 8, 4);
        mix(lo);
        mix(hi);
    }

    return h;
}

// ======================================================================
// Buffer Management
// ======================================================================

bool VBManager::setBuffer(uintptr_t vbPtr,
                           uint32_t typeMask,
                           const uint8_t* mappedData,
                           const uint32_t offsets[VB_TYPE_MAX],
                           uint32_t numVerts,
                           const void* mappedIndices,
                           uint32_t numIndices,
                           uint32_t indicesStride,
                           uint64_t generation,
                           bool isSkinned,
                           VBSetResult* outResult) {
    // P12e: Thread-safe cache access using shared_mutex.
    // Hot path (cache hit, same frame): shared lock only.
    // Cache miss / stale entry: upgrade to exclusive lock.
    // When g_rendererParallelMode is false (serial mode), skip all locking
    // to avoid ~4ms/frame overhead from 11K+ lock/unlock cycles.

    // --- Phase 1: Try shared (read) lock for cache hit ---
    {
        std::shared_lock<std::shared_mutex> readLock(m_cacheMutex, std::defer_lock);
        if (g_rendererParallelMode) readLock.lock();

        auto it = m_vbCache.find(vbPtr);
        if (it != m_vbCache.end()) {
            // P0.2: relaxed load of the atomic frame number (monotonic; off-by-one safe).
            const uint64_t curFrame = m_frameNumber.load(std::memory_order_relaxed);
            // Fast path: if this VB was already used THIS frame (multiple draws
            // from same VB), skip fingerprint.
            if (it->second.lastUsedFrame == curFrame) {
                if (outResult) {
                    outResult->vertexBuffer = it->second.vertexBuffer;
                    outResult->indexBuffer  = it->second.indexBuffer;
                    outResult->vertexCount  = it->second.vertexCount;
                    outResult->indexCount   = it->second.indexCount;
                    outResult->index32      = it->second.index32;
                    memcpy(outResult->localCenter, it->second.localCenter, sizeof(float) * 3);
                    outResult->localRadius  = it->second.localRadius;
                }
                return true;
            }
            // First use this frame -- compute content fingerprint to detect
            // VB pointer reuse from between-frame spatial group rebuilds.
            uint64_t fingerprint = computeFingerprint(mappedData, typeMask, numVerts,
                                                       numIndices, indicesStride);
            if (it->second.dataFingerprint == fingerprint) {
                // Content unchanged — update LRU under read lock (write to lastUsedFrame
                // is safe since it only monotonically increases; curFrame is a relaxed
                // atomic load of m_frameNumber captured above).
                it->second.lastUsedFrame = curFrame;
                if (outResult) {
                    outResult->vertexBuffer = it->second.vertexBuffer;
                    outResult->indexBuffer  = it->second.indexBuffer;
                    outResult->vertexCount  = it->second.vertexCount;
                    outResult->indexCount   = it->second.indexCount;
                    outResult->index32      = it->second.index32;
                    memcpy(outResult->localCenter, it->second.localCenter, sizeof(float) * 3);
                    outResult->localRadius  = it->second.localRadius;
                }
                return true;  // content unchanged
            }
        }
    }
    // Read lock released — cache miss or stale entry, need exclusive write.

    // --- Phase 2: Exclusive (write) lock for insert/update ---
    std::unique_lock<std::shared_mutex> writeLock(m_cacheMutex, std::defer_lock);
    if (g_rendererParallelMode) writeLock.lock();

    // P0.2: relaxed load of the atomic frame number for this lock scope.
    const uint64_t curFrame2 = m_frameNumber.load(std::memory_order_relaxed);
    // Re-check after acquiring write lock (another thread may have inserted)
    auto it = m_vbCache.find(vbPtr);
    if (it != m_vbCache.end()) {
        if (it->second.lastUsedFrame == curFrame2) {
            if (outResult) {
                outResult->vertexBuffer = it->second.vertexBuffer;
                outResult->indexBuffer  = it->second.indexBuffer;
                outResult->vertexCount  = it->second.vertexCount;
                outResult->indexCount   = it->second.indexCount;
                outResult->index32      = it->second.index32;
                memcpy(outResult->localCenter, it->second.localCenter, sizeof(float) * 3);
                outResult->localRadius  = it->second.localRadius;
            }
            return true;
        }
        uint64_t fingerprint = computeFingerprint(mappedData, typeMask, numVerts,
                                                   numIndices, indicesStride);
        if (it->second.dataFingerprint == fingerprint) {
            it->second.lastUsedFrame = curFrame2;
            if (outResult) {
                outResult->vertexBuffer = it->second.vertexBuffer;
                outResult->indexBuffer  = it->second.indexBuffer;
                outResult->vertexCount  = it->second.vertexCount;
                outResult->indexCount   = it->second.indexCount;
                outResult->index32      = it->second.index32;
                memcpy(outResult->localCenter, it->second.localCenter, sizeof(float) * 3);
                outResult->localRadius  = it->second.localRadius;
            }
            return true;
        }
        // Stale entry — defer destruction of old buffers
        if (m_diagCallbacks.onDropVertexData) {
            m_diagCallbacks.onDropVertexData(it->second.vertexBuffer);
        }
        deferBufferDestroy(it->second.vertexBuffer);
        deferBufferDestroy(it->second.indexBuffer);
    }

    VBCacheEntry entry;
    entry.generation = generation;
    entry.dataFingerprint = computeFingerprint(mappedData, typeMask, numVerts,
                                                numIndices, indicesStride);
    entry.lastUsedFrame = curFrame2;  // P0.2: relaxed atomic load captured above
    entry.vertexCount = numVerts;
    entry.indexCount = numIndices;

    // Compute vertex centroid (local space) for distance culling.
    if (mappedData && numVerts > 0 && (typeMask & VBAttrType::VERTEX)) {
        float cx = 0, cy = 0, cz = 0;
        uint32_t samples = (numVerts < 4) ? numVerts : 4;
        for (uint32_t s = 0; s < samples; s++) {
            uint32_t vi = (numVerts > 1) ? s * (numVerts - 1) / (samples - 1) : 0;
            const float* p = reinterpret_cast<const float*>(mappedData + offsets[0] + vi * 16);
            cx += p[0]; cy += p[1]; cz += p[2];
        }
        float inv = 1.0f / static_cast<float>(samples);
        entry.localCenter[0] = cx * inv;
        entry.localCenter[1] = cy * inv;
        entry.localCenter[2] = cz * inv;

        // Compute local bounding radius from centroid to sampled vertices
        float maxDistSq = 0.0f;
        for (uint32_t s = 0; s < samples; s++) {
            uint32_t vi = (numVerts > 1) ? s * (numVerts - 1) / (samples - 1) : 0;
            const float* p = reinterpret_cast<const float*>(mappedData + offsets[0] + vi * 16);
            float dx = p[0] - entry.localCenter[0];
            float dy = p[1] - entry.localCenter[1];
            float dz = p[2] - entry.localCenter[2];
            float d2 = dx*dx + dy*dy + dz*dz;
            if (d2 > maxDistSq) maxDistSq = d2;
        }
        entry.localRadius = sqrtf(maxDistSq);

        // Floor localRadius at 1.0m for Hi-Z testability.
        if (entry.localRadius < 1.0f) {
            entry.localRadius = 1.0f;
        }
    }

    // Convert vertices (CPU work, does not touch GPU)
    if (isSkinned) {
        std::vector<SkinnedPBRVertex> verts(numVerts);
        convertSkinnedVertices(mappedData, offsets, typeMask, numVerts, verts.data());
        entry.vertexBuffer = Renderer_CreateSkinnedBuffer(static_cast<uint32_t>(numVerts), verts.data());
        if (m_diagCallbacks.onStoreVertexData) {
            const uint16_t* diagIndices = (indicesStride == 2) ? static_cast<const uint16_t*>(mappedIndices) : nullptr;
            uint32_t diagNumIdx = (indicesStride == 2) ? numIndices : 0;
            m_diagCallbacks.onStoreVertexData(entry.vertexBuffer, mappedData, offsets, typeMask, numVerts,
                                              verts.data(), true, diagIndices, diagNumIdx);
        }
    } else {
        std::vector<PBRVertex> verts(numVerts);
        convertVertices(mappedData, offsets, typeMask, numVerts, verts.data());
        entry.vertexBuffer = Renderer_CreateBuffer(
            BufferType::Vertex,
            static_cast<uint32_t>(numVerts * sizeof(PBRVertex)),
            verts.data());
        if (m_diagCallbacks.onStoreVertexData) {
            const uint16_t* diagIndices = (indicesStride == 2) ? static_cast<const uint16_t*>(mappedIndices) : nullptr;
            uint32_t diagNumIdx = (indicesStride == 2) ? numIndices : 0;
            m_diagCallbacks.onStoreVertexData(entry.vertexBuffer, mappedData, offsets, typeMask, numVerts,
                                              verts.data(), false, diagIndices, diagNumIdx);
        }
    }

    // Upload indices (uint16 or uint32)
    bool isIndex32 = (indicesStride == 4);
    entry.index32 = isIndex32;
    if (mappedIndices && numIndices > 0) {
        entry.indexBuffer = Renderer_CreateBuffer(
            BufferType::Index,
            static_cast<uint32_t>(numIndices * indicesStride),
            mappedIndices);
    }

    m_vbCache[vbPtr] = entry;

    if (outResult) {
        outResult->vertexBuffer = entry.vertexBuffer;
        outResult->indexBuffer  = entry.indexBuffer;
        outResult->vertexCount  = entry.vertexCount;
        outResult->indexCount   = entry.indexCount;
        outResult->index32      = entry.index32;
        memcpy(outResult->localCenter, entry.localCenter, sizeof(float) * 3);
        outResult->localRadius  = entry.localRadius;
    }
    return true;
}

void VBManager::destroyBuffer(uintptr_t vbPtr) {
    auto it = m_vbCache.find(vbPtr);
    if (it != m_vbCache.end()) {
        if (m_diagCallbacks.onDropVertexData) {
            m_diagCallbacks.onDropVertexData(it->second.vertexBuffer);
        }
        deferBufferDestroy(it->second.vertexBuffer);
        deferBufferDestroy(it->second.indexBuffer);
        m_vbCache.erase(it);
    }
}

const VBCacheEntry* VBManager::lookupEntry(uintptr_t vbPtr) const {
    auto it = m_vbCache.find(vbPtr);
    if (it == m_vbCache.end()) return nullptr;
    return &it->second;
}

// ======================================================================
// Deferred Buffer Destruction
// ======================================================================

void VBManager::deferBufferDestroy(BufferHandle handle) {
    if (handle == INVALID_BUFFER) return;
    // Push into the ring buffer slot that will be drained DEFERRED_DESTROY_DELAY frames from now.
    uint32_t slot = static_cast<uint32_t>(
        (m_frameNumber.load(std::memory_order_relaxed) + DEFERRED_DESTROY_DELAY) % NUM_DESTROY_SLOTS);  // P0.2 atomic load
    m_destroySlots[slot].push_back(handle);
}

uint32_t VBManager::processDeferredDestroys(uint32_t maxPerFrame) {
    // Ring buffer approach: only process the current frame's slot.
    // Entries were placed DEFERRED_DESTROY_DELAY frames ago, so they're all ready.
    // No iteration of non-ready entries — O(min(slotSize, budget)) per frame.

    static constexpr uint32_t DEFAULT_BUDGET        = 512;
    static constexpr uint32_t EMERGENCY_BUDGET       = 4096;
    static constexpr uint32_t EMERGENCY_QUEUE_THRESHOLD = 2000;

    uint32_t budget = maxPerFrame > 0 ? maxPerFrame : DEFAULT_BUDGET;

    // Emergency drain: if total queue is dangerously large, increase budget
    if (getDeferredDestroyQueueSize() > EMERGENCY_QUEUE_THRESHOLD) {
        budget = EMERGENCY_BUDGET;
    }

    uint32_t slot = static_cast<uint32_t>(
        m_frameNumber.load(std::memory_order_relaxed) % NUM_DESTROY_SLOTS);  // P0.2 atomic load
    auto& slotVec = m_destroySlots[slot];
    uint32_t count = 0;
    uint32_t toProcess = static_cast<uint32_t>(slotVec.size());
    if (toProcess > budget) toProcess = budget;

    for (uint32_t i = 0; i < toProcess; i++) {
        Renderer_DestroyBuffer(slotVec[i]);
        count++;
    }

    if (toProcess == slotVec.size()) {
        slotVec.clear();
    } else {
        // Budget exhausted — erase only the processed prefix
        slotVec.erase(slotVec.begin(), slotVec.begin() + toProcess);
    }

    return count;
}

// ======================================================================
// LRU Eviction
// ======================================================================

uint32_t VBManager::processEviction() {
    uint32_t cacheSize = static_cast<uint32_t>(m_vbCache.size());
    uint32_t totalEvicted = 0;
    // P0.2: relaxed load of the atomic frame number; render-thread-only eviction,
    // stable for this scan (workers only stamp per-entry lastUsedFrame, not m_frameNumber).
    const uint64_t curFrame = m_frameNumber.load(std::memory_order_relaxed);

    if (cacheSize > HARD_CAP) {
        // Tier 2: aggressive -- evict everything not drawn last frame
        auto it = m_vbCache.begin();
        while (it != m_vbCache.end()) {
            if (it->second.lastUsedFrame < curFrame) {
                if (m_diagCallbacks.onDropVertexData) {
                    m_diagCallbacks.onDropVertexData(it->second.vertexBuffer);
                }
                deferBufferDestroy(it->second.vertexBuffer);
                deferBufferDestroy(it->second.indexBuffer);
                it = m_vbCache.erase(it);
                totalEvicted++;
            } else {
                ++it;
            }
        }
    } else if (cacheSize > EVICT_THRESHOLD) {
        // Tier 1: gentle -- evict stale entries (300+ frames old)
        uint32_t evicted = 0;
        auto it = m_vbCache.begin();
        while (it != m_vbCache.end() && evicted < EVICT_BATCH_SIZE) {
            if ((curFrame - it->second.lastUsedFrame) > MAX_AGE_FRAMES) {
                if (m_diagCallbacks.onDropVertexData) {
                    m_diagCallbacks.onDropVertexData(it->second.vertexBuffer);
                }
                deferBufferDestroy(it->second.vertexBuffer);
                deferBufferDestroy(it->second.indexBuffer);
                it = m_vbCache.erase(it);
                evicted++;
            } else {
                ++it;
            }
        }
        totalEvicted = evicted;
    }

    return totalEvicted;
}
