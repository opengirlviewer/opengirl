#pragma once

// Engine Scene Graph — persistent draw list management.
// Haskell sends deltas (add/remove/update), engine owns all data.
// Old submitDraws path coexists for A/B testing.

#include "renderer_types.h"
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <cstdint>
#include <cstring>

class PaletteManager;  // forward declaration

// One scene object = one SL prim/mesh. May have multiple faces (draws).
struct SceneObject {
    uint32_t objectId = 0;
    std::vector<DrawCommand> draws;       // one per face
    // After commit: draws[i] is at committedIdx[i].second in the
    // opaque (first==false) or transparent (first==true) committed list.
    std::vector<std::pair<bool, uint32_t>> committedIdx;
    // A3 non-rigged retain (OPENGIRL_EOD_NRRETAIN): object-picking hash forwarded
    // 1:1 to the committed opaque/transparent hash lists so the retained C++
    // non-rigged draws survive object-picking on cache-hit frames (mirrors
    // SkinnedMesh.hoverHash). 0 = not pickable (the legacy Haskell-driven addMulti
    // path leaves this 0 — picking on that path is fed via submitDrawsWithHashes).
    uint32_t hoverHash = 0;
    // [MOVEFIX lane M 10-08] queued in SceneGraph::_selMoved: an in-place write moved worldCenter and the
    // static ladder selector has not taken the committed centre yet (drainSelMoved).
    bool selMoved = false;
    // [MB5 MVFAST lane M 10-09] selQ = this object's index in SceneGraph::_selMoved while selMoved (an erase nulls that entry);
    // slHint = the static ladder selector's slot for this object + 1, a HINT only: the selector checks it against its record's lid.
    uint32_t selQ = 0, slHint = 0;
    // [MB5 CERTV B, lane M 10-08; THROWAWAY DIAG, deleted pre-merge with the census] census env only (OPENGIRL_STATIC_CENSUS=1),
    // observer-only: the render frame (scene_graph_certv_frame) of this object's creation, of the last W1 / W2 / W3 write of
    // draws[] (+ the last writer's id and the |face-0 centre move| of the last W3), of the last write of its committed copy
    // (+ path), and its count + last frame of C1 stale-index skips. Nothing reads these but SceneGraph::certvProbe.
    uint64_t cvBornF = 0, cvW1F = 0, cvW2F = 0, cvW3F = 0, cvLastWF = 0, cvCF = 0, cvC1SkipF = 0;
    uint32_t cvC1Skip = 0;
    float    cvW3d = 0.0f;
    float    cvW3s = 0.0f;   // [MB5 CERTV T] sum of the face-0 moves of every W3 in frame cvW3F (two W3s in one frame overwrite cvW3d)
    uint8_t  cvLastW = 0, cvCPath = 0;
};

// One skinned mesh within an avatar.
struct SkinnedMesh {
    uint32_t meshId = 0;
    uint32_t attributionId = 0;  // owning scene-object local ID (meshId is an internal face-range key)
    bool diagnosticHighlight = false;  // default-off UUID highlight twin; never set on production records
    SkinnedDrawCommand draw;
    uint32_t paletteId = 0;  // references PaletteManager (0 = use avatar-level jointData)
    uint32_t hoverHash = 0;  // object-picking hash (0 = not pickable; forwarded to
                             // the committed-hash list so retained avatars are pickable)
};

// All skinned meshes for one avatar. Engine owns joint data (no Haskell pointers).
struct SkinnedAvatar {
    uint32_t avatarId = 0;
    std::vector<SkinnedMesh> meshes;
    float rootTransform[16] = {};
    std::vector<float> jointData;         // engine-owned copy (jointCount * 16 floats)
    uint32_t jointCount = 0;
};

class SceneGraph {
public:
    SceneGraph() = default;

    // --- Non-skinned objects ---

    // Add draws for an object (one call per face, or use addMulti for batch).
    // Replaces existing draws if objectId already present.
    bool add(uint32_t objectId, const DrawCommand* cmd);
    bool addMulti(uint32_t objectId, const DrawCommand* cmds, uint32_t count);

    // A3 non-rigged retain (OPENGIRL_EOD_NRRETAIN): batch add WITH a picking hash
    // AND a memcmp change-guard. Unlike addMulti (which ALWAYS sets _sortDirty —
    // fine for the Haskell delta-feeder that only re-calls on real change), the
    // C++ retained non-rigged add re-registers every visible object on every
    // cache-MISS frame; a naive re-add would rebuild the committed opaque list
    // EVERY frame and the retained cache would evaporate. This variant flips
    // _sortDirty ONLY when the draws OR the hover-hash actually changed
    // (byte-compare the new draw vector + the hash vs the stored ones), so an
    // unchanged object is a true no-op. Mirrors addSkinnedWithPalette's guard.
    bool addMultiWithHash(uint32_t objectId, const DrawCommand* cmds, uint32_t count,
                          uint32_t hoverHash);

    // Update model matrix for all faces of an object.
    void updateTransform(uint32_t objectId, const float modelMatrix[16]);
    // MISSION-04 read-only probe: all faces of one object carry this transform.
    bool getObjectTransform(uint32_t objectId, float modelMatrixOut[16]) const;

    // Batch form of updateTransform: applies `count` (objectId, modelMatrix[16])
    // updates in one call. `matrices` is count*16 contiguous floats; per-object
    // layout is identical to the single call. Semantically identical to N
    // updateTransform() calls (it loops that exact primitive) — pure transport
    // to collapse the per-mover FFI boundary crossing (Stage 2 mover-transform
    // batch FFI). Objects absent from the graph are skipped, same as single.
    void updateTransformsBatch(const uint32_t* objectIds, const float* matrices,
                               uint32_t count);

    using TransformLookup = const float* (*)(uint32_t objectId);

    // Attachment-follow hot path: fetch the authoritative resolver matrix and
    // compare/update in one pass, without a second matrix staging buffer. Returns
    // the number updated and reports resolver/graph misses together. Semantics
    // match getObjectTransform(first draw) + byte compare + updateTransform.
    uint32_t updateTransformsFromLookupIfChanged(const uint32_t* objectIds,
                                                 uint32_t count,
                                                 TransformLookup lookup,
                                                 uint32_t* missingOut,
                                                 uint32_t* committedDirectOut,
                                                 uint32_t* deferredOut);

    // [MOVEFIX lane M 10-08] Change-driven feed of moved objects to the static ladder selector (default ON,
    // OPENGIRL_STATIC_MOVEFIX=0 opts out). An in-place write that changes an object's worldCenter queues it once;
    // the production retain build drains the queue first, so the selector centre equals the COMMITTED centre
    // (what is drawn, what the census reads). An object whose write is still waiting for commit()
    // (_transformsDirty) gets the committed centre and stays queued. Returns the number applied. PIN_RENDER.
    // [MB5 MVFAST lane M 10-09] apply gets the object's cached selector slot hint (SceneObject::slHint, 0 = none) and
    // returns the hint to keep; the queue reaches the object through its node pointer, not a map lookup.
    uint32_t drainSelMoved(uint32_t (*apply)(uint32_t objectId, uint32_t slHint, const float worldCenter[3], void* user), void* user);
    // [MB5 MVFAST K1, THROWAWAY DIAG, census env] read-only check of the queue's node pointers against _objects: out[0] entries,
    // out[1] bad (a live pointer that is not &_objects.find(id)->second, not flagged, or not at its selQ), out[2] null entries
    // whose lid is present again (a later incarnation; bad if that object claims this slot).
    void certvSelQCheck(uint64_t out[3]) const;
    bool hasObject(uint32_t objectId) const { return _objects.find(objectId) != _objects.end(); }
    // [MB5 CERTV B, THROWAWAY DIAG] read-only: formats one object's record (fields documented at the definition) into buf for
    // a census CERTV line, given the census centre cwc and the selector centre swc. Returns the bytes written. Census env only.
    int certvProbe(uint32_t objectId, const float cwc[3], const float swc[3], char* buf, int cap) const;

    // Update material for a specific face.
    void updateMaterial(uint32_t objectId, uint32_t faceIndex, MaterialHandle material);

    // Remove all draws for an object.
    void remove(uint32_t objectId);

    // --- Skinned avatars ---

    // Add a skinned mesh for an avatar. Engine copies the draw command.
    bool addSkinned(uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd);

    // Add a skinned mesh with a palette manager reference.
    // paletteId references a palette registered with PaletteManager.
    // hoverHash is the object-picking hash (0 = not pickable); it is forwarded
    // to the committed-hash list so retained avatars survive object-picking
    // (the A3 retained C++ skinned-draw lane needs it — the immediate
    // *WithHashes submit carried it, the retained add did not until now).
    bool addSkinnedWithPalette(uint32_t avatarId, uint32_t meshId,
                               const SkinnedDrawCommand* cmd, uint32_t paletteId,
                               uint32_t hoverHash = 0, uint32_t attributionId = 0,
                               bool diagnosticHighlight = false);

    // Mission 28 hidden-head handoff guard.  Query the retained transaction state
    // after an ON sibling has been added but before commit.  The readiness test is
    // deliberately identical to commit()'s structural minimum (palette, buffers,
    // and non-zero indices), with the material exclusions enforced by the caller.
    // Every attributed draw in the range must be ready and the total must equal
    // expectedDrawCount; a partial ON unit cannot authorize OFF suppression.
    // PIN_RENDER: read between retained graph mutations in one render transaction.
    bool hasReadySkinnedRange(uint32_t avatarId, uint32_t meshIdBase,
                              uint32_t meshIdCount, uint32_t expectedDrawCount,
                              uint32_t attributionId,
                              uint64_t excludedMaterial,
                              const PaletteManager* paletteManager) const;

    // Default-off named-avatar diagnostic.  The bias is a world-space translation
    // toward the camera, applied only to additive highlight twins.
    void setSkinnedHighlightBias(const float bias[3]);

    // Update root transform for all skinned draws of an avatar.
    void updateSkinnedTransform(uint32_t avatarId, const float modelMatrix[16]);

    // [PETROOT] (lane-PET-B 11-07): updateSkinnedTransform only where the LIVE record differs (its root or any
    // mesh matrix); returns whether it wrote. A missing record is a no-op (false).
    bool updateSkinnedTransformIfChanged(uint32_t avatarId, const float modelMatrix[16]);

    // Update model matrix for a specific mesh within an avatar (e.g., eyes have
    // different transform than body but share the same avatarId).
    void updateSkinnedMeshTransform(uint32_t avatarId, uint32_t meshId, const float modelMatrix[16]);

    // Update joint matrices (engine copies data — no Haskell pointers stored).
    void updateJoints(uint32_t avatarId, const float* jointMatrices, uint32_t jointCount);

    // Remove all skinned draws for an avatar.
    void removeSkinned(uint32_t avatarId);

    // Remove an avatar's skinned meshes with meshId in [meshIdBase, meshIdBase+count).
    // Purges stale per-face records before an object's re-emit when its emit shape
    // flipped PER-FACE <-> SINGLE (see scene_graph.cpp for the bug story).
    void removeSkinnedMeshRange(uint32_t avatarId, uint32_t meshIdBase, uint32_t count);

    // Stage-4 freed-buffer FIX (2026-06-21): remove EVERY committed SkinnedMesh
    // whose draw still names a just-retired buffer handle (old_vb / old_ib). Called
    // from the LOD-swap + warm-release retire chokepoints (mesh_cache.cpp) the same
    // frame the old GPU buffers are FIF-queued for destroy. Handle-keyed ⇒ covers all
    // avatars/faces sharing the mesh, frustum-INDEPENDENT (the committed records survive
    // even when the avatar is off this frame's tight `visible` cull). erase_if any mesh
    // whose draw.vertexBuffer==old_vb || draw.indexBuffer==old_ib (a non-INVALID handle
    // only — INVALID_BUFFER must never match), collect the touched avatar ids into
    // touchedAvatarsOut (for Haskell re-dispatch), and set _skinnedDirty=_sortDirty=true
    // if any erased so the next commit rebuilds the committed skinned lists clean.
    // Returns the number of SkinnedMesh records erased. (Sibling of removeSkinnedMeshRange.)
    uint32_t removeSkinnedByBuffer(BufferHandle old_vb, BufferHandle old_ib,
                                   std::vector<uint32_t>* touchedAvatarsOut);

    // Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling of removeSkinnedByBuffer.
    // The oracle caught lane=1 (non-rigged transparent) @frame 14656 — a committed
    // non-rigged draw (_committedOpaque/_committedTransparent, built from _objects[].draws)
    // kept referencing a buffer freed at a generic release site. Erase EVERY object whose
    // draw still names old_vb/old_ib (non-INVALID only), collect the touched object LIDs into
    // touchedLidsOut (for Haskell re-dispatch via drainNonRiggedRedispatch), and set
    // _sortDirty so the next commit() FULL-REBUILDs the committed lists clean. Whole-object
    // erase (mirrors remove()) keeps the parallel committedIdx[] + lock-step hover-hash lists
    // consistent. Called ONLY from the warm-release + tier-finalize + TP-force-finalize sites
    // (THREE sites — NOT the LOD-swap, which is rigged-only per runLODReconcile residentLodRef,
    // so a non-rigged hook there always erases 0). Handle-keyed ⇒ frustum-independent.
    // Returns the number of objects erased. (Sibling of removeSkinnedByBuffer.)
    uint32_t removeNonRiggedByBuffer(BufferHandle old_vb, BufferHandle old_ib,
                                     std::vector<uint32_t>* touchedLidsOut);

    // --- Frame control ---

    // Clear everything (call on TP).
    void clear();

    // Rebuild internal committed draw lists if dirty.
    // Clean frames (nothing dirty): returns immediately — committed lists cached.
    // Transform-only: in-place update at tracked indices — O(dirty).
    // Sort dirty / first commit: full rebuild from stored objects.
    void commit(const float cameraPos[3], const PaletteManager* paletteManager);

    // --- Committed draw list accessors (read after commit) ---

    // [MATSWEEP] every material number the kept scene names: static parts, worn parts and the committed copies of both.
    template <class Fn>
    void forEachMaterial(Fn&& fn) const {
        for (const auto& kv : _objects)
            for (const DrawCommand& d : kv.second.draws) fn(d.material);
        for (const auto& kv : _skinnedObjects)
            for (const SkinnedMesh& m : kv.second.meshes) fn(m.draw.material);
        for (const DrawCommand& d : _committedOpaque) fn(d.material);
        for (const DrawCommand& d : _committedTransparent) fn(d.material);
        for (const SkinnedDrawCommand& d : _committedSkinnedOpaque) fn(d.material);
        for (const SkinnedDrawCommand& d : _committedSkinnedTransparent) fn(d.material);
    }

    const std::vector<DrawCommand>& committedOpaque() const { return _committedOpaque; }
    const std::vector<DrawCommand>& committedTransparent() const { return _committedTransparent; }
    // Parallel committed hover-hash lists (1:1 with the committed opaque/transparent
    // draw lists), so the retained NON-RIGGED render path can populate
    // _opaqueDrawHashes / _transparentDrawHashes and keep object-picking alive on
    // cache-hit frames (mirrors the committedSkinned*Hashes accessors). Populated
    // from SceneObject.hoverHash in commit(); 0 for objects added via the legacy
    // addMulti (hashless) path.
    const std::vector<uint32_t>& committedOpaqueHashes() const { return _committedOpaqueHashes; }
    const std::vector<uint32_t>& committedTransparentHashes() const { return _committedTransparentHashes; }
    // [BLINKSET] 2026-08-17. Parallel committed LOCAL-ID lists, 1:1 with the committed
    // opaque/transparent draw lists. Object identity is otherwise DESTROYED at the
    // DrawCommand boundary (renderer_types.h:284 carries no objectId), so the Hi-Z
    // stage cannot name what it culls. These arrays exist so the blink instrument can.
    // Filled in commit()'s FULL-REBUILD arm in exact lock-step with the hash arrays;
    // the TRANSFORM-ONLY arm never changes list membership, so it does not touch them.
    const std::vector<uint32_t>& committedOpaqueLids() const { return _committedOpaqueLids; }
    const std::vector<uint32_t>& committedTransparentLids() const { return _committedTransparentLids; }
    const std::vector<SkinnedDrawCommand>& committedSkinnedOpaque() const { return _committedSkinnedOpaque; }
    const std::vector<SkinnedDrawCommand>& committedSkinnedTransparent() const { return _committedSkinnedTransparent; }
    // Parallel committed hover-hash lists (1:1 with the committed skinned lists),
    // so the retained skinned render path can populate _skinnedOpaqueDrawHashes /
    // _skinnedTransparentDrawHashes and keep object-picking alive on cache-hit frames.
    const std::vector<uint32_t>& committedSkinnedOpaqueHashes() const { return _committedSkinnedOpaqueHashes; }
    const std::vector<uint32_t>& committedSkinnedTransparentHashes() const { return _committedSkinnedTransparentHashes; }
    // Object-attribution diagnostic: the owning mesh/object local ID, 1:1 with
    // each committed skinned draw.  For rigged attachments meshId is the scene
    // object's local ID; using avatarId here would collapse every worn object on
    // an avatar into one value and defeat per-object attribution.
    const std::vector<uint32_t>& committedSkinnedOpaqueLids() const { return _committedSkinnedOpaqueLids; }
    const std::vector<uint32_t>& committedSkinnedTransparentLids() const { return _committedSkinnedTransparentLids; }
    bool isCommitted() const { return _committed; }
    bool isCommitDirty() const { return _commitDirty; }

    // --- State ---

    bool isActive() const { return _active; }
    void setActive(bool active);

    uint32_t objectCount() const { return static_cast<uint32_t>(_objects.size()); }

    // [NRDRIFT] retained-set drift oracle (engine-internal, read-only probes).
    // engine_nrdrift_check (draw_builder.cpp) re-runs the engine's OWN full non-rigged
    // build into a scratch buffer and diffs it vs this live retained _objects set (the
    // g_nrDeltaSet delta feed maintains it). Permanent replacement for the DEFUNCT
    // [DRAWREC-A1DIFF]. Neither call mutates the graph.
    //
    // nrdriftCompare: compare one freshly-rebuilt object's draws vs the retained entry.
    //   0 = MATCH (structurally identical), 1 = ABSENT (not in _objects => rebuiltOnly),
    //   2 = STRUCT_MISMATCH (a retained DrawCommand the delta feed left STALE). The
    //   compare uses the addMultiWithHash change-guard template (count + hoverHash +
    //   per-face fields) but EXCLUDES the transform block (modelMatrix/worldCenter/
    //   worldRadius): that block is owned by the out-of-band mover batch feed
    //   (updateTransform), NOT the delta journal, so a transform delta is not the
    //   Stage-D danger class and must not false-fire the gate.
    //   [NRDRIFT-FIELD] optional outField: when non-null AND the result is 2, it is
    //   filled with the field-divergence breakdown (OR-mask of every diverging bit
    //   across faces + the FIRST diverging field's face index and retained-vs-rebuilt
    //   value pair). Null => the original short-circuit fast path (hot-loop cost). Pure
    //   read; never mutates the graph.
    int nrdriftCompare(uint32_t objectId, const DrawCommand* cmds,
                       uint32_t count, uint32_t hoverHash,
                       NrdriftFieldInfo* outField = nullptr) const;
    // Fill outIds[] with every retained objectId (for the retainedOnly diff) and, if
    // outEngineOwned!=null, a PARALLEL ownership byte per id: 1 = engine-owned
    // (hoverHash!=0, committed via addMultiWithHash by the non-rigged retain build),
    // 0 = LEGACY HS-OWNED (hoverHash==0, committed via the bare addMulti path — e.g. the
    // Haskell-only legacy-foliage billboards pcode 0xFF/0x5F). uuidToMeshHashCpp() never
    // returns 0, so every engine retain-add carries a non-zero hoverHash => this split is
    // EXACT, not probabilistic. The oracle MUST exclude HS-owned entries from the
    // retainedOnly axis: the engine nearby-set build structurally never emits foliage
    // (scene_object_manager.cpp gates pcode==9/47), so every foliage object would else
    // false-fire as drift at any vegetated venue. Returns the TRUE count; caller treats
    // total>cap as an overflow (never silent truncation).
    uint32_t snapshotObjectIds(uint32_t* outIds, uint8_t* outEngineOwned,
                               uint32_t cap) const;
    // MISSION-09 committed-render oracle support. The universe comes from the
    // parallel LID arrays that are copied with the committed draw lists, not from
    // the attachment classifier/cache. snapshotCommittedObjectIds returns distinct
    // submitted non-rigged object IDs. compareCommittedObjectTransform scans those
    // actual entries (without trusting SceneObject::committedIdx), compares every
    // face's full 64-byte matrix, and returns the first committed matrix for the
    // legacy position/angular comparator.
    uint32_t snapshotCommittedObjectIds(uint32_t* outIds, uint32_t cap) const;
    bool compareCommittedObjectTransform(uint32_t objectId,
                                         const float expected[16],
                                         float firstActualOut[16],
                                         uint32_t* facesOut,
                                         uint32_t* mismatchedFacesOut,
                                         float* maxAbsOut) const;
    uint32_t skinnedCount() const { return static_cast<uint32_t>(_skinnedObjects.size()); }
    bool isSortDirty() const { return _sortDirty; }
    // A3 retain verification: true when the NEXT commit will rebuild the committed
    // skinned lists. Read after the per-frame skinned add to confirm retention —
    // if this is true EVERY frame during steady animation, the cache evaporated.
    bool isSkinnedDirty() const { return _skinnedDirty; }
    uint32_t committedSkinnedCount() const {
        return static_cast<uint32_t>(_committedSkinnedOpaque.size()
                                   + _committedSkinnedTransparent.size());
    }
    // Copy distinct avatar IDs that own at least one minimum-ready committed
    // skinned command (palette, buffers, non-zero indices). Absence is a hard
    // no-draw result; presence is not framebuffer proof. Returns the TRUE count;
    // total>cap is explicit truncation. Read-only, opt-in R9 oracle support.
    // Read only after the engine handoff. Counts minimum-ready committed
    // attachment-body commands (faces), excluding system eyes (attributed to
    // the avatar root) and diagnostic twins. This is not framebuffer proof.
    uint32_t committedSkinnedDrawParts(uint32_t avatarId) const;
    // [MUDDY ORACLE v2] print-only (the census's drawnLt split; no decision reads
    // it). Classifies this avatar's REGISTERED skinned faces by the commit loop's
    // minimum-ready clauses, in the loop's order: out[0] ready body face (the ones
    // committedSkinnedDrawParts counts), out[1] ready but attributed to the avatar
    // root, out[2] ready diagnostic twin, out[3] no palette, out[4] no vertex
    // buffer, out[5] no index buffer, out[6] indexCount 0; out[7] = distinct
    // non-root attribution ids among the registered non-twin faces (parts with
    // >= 1 registered face). Reads the CURRENT registry, not the last commit.
    // paletteReady answers a paletteId > 0 (Renderer_PaletteStructurallyReady).
    void skinnedFaceReasons(uint32_t avatarId, bool (*paletteReady)(uint32_t),
                            uint32_t out[8]) const;
    uint32_t snapshotCommittedSkinnedBodyAvatarIds(uint32_t* out, uint32_t cap) const;
    uint32_t snapshotCommittedSkinnedAvatarIds(uint32_t* out,
                                               uint32_t cap) const;
    // Same minimum-ready test, restricted to diagnostic-highlight twins. This is
    // the UUID highlight funnel's final structural (pre-framebuffer) oracle.
    uint32_t snapshotCommittedSkinnedHighlightAvatarIds(uint32_t* out,
                                                        uint32_t cap) const;
    // [SKDRAW-STAGE0 attr] Lane-A2 diagnostic (2026-07-10 draw-merge arc): wall ms of
    // the LAST commit()'s skinned rebuild block (0.0 on clean-skip frames). Read by
    // the vk_engine STAGE0 ruler so the every-moving-frame full-rebuild cost is
    // attributable before Lane B (transform-tier) ships.
    float lastSkinnedCommitMs() const { return _lastSkinnedCommitMs; }
    float _lastSkinnedCommitMs = 0.0f;

    // [SkinFlap] guilt-class counters from the last skinned commit rebuild:
    // records whose pid resolved (ok), whose pid was missing from the palette
    // manager (dead), and pid==0 fallback records. Triage telemetry.
    uint32_t commitPidOk()   const { return _commitPidOk; }
    uint32_t commitPidDead() const { return _commitPidDead; }
    uint32_t commitPidZero() const { return _commitPidZero; }

private:
    std::unordered_map<uint32_t, SceneObject> _objects;
    std::unordered_map<uint32_t, SkinnedAvatar> _skinnedObjects;
    float _skinnedHighlightBias[3] = {};

    bool _sortDirty = false;                       // true on add/remove — triggers full rebuild
    std::unordered_set<uint32_t> _transformsDirty; // objectIds with updated transforms
    // [MOVEFIX] objects with SceneObject::selMoved set (once each). [MVFAST] obj = the node (unordered_map node addresses survive a
    // rehash); remove() / removeNonRiggedByBuffer() null it before the erase, clear() clears the queue.
    struct SelMv { uint32_t id; SceneObject* obj; };
    std::vector<SelMv> _selMoved;
    void dropSelMoved(SceneObject& obj);
    // [MB5 C1FIX lane M 10-09; THROWAWAY DIAG, census env] faces whose committed copy != draws (matrix or centre; stale tracking
    // = all faces); the NEGCTL's before-escalation count; the post-commit check over the dirty set (scene_graph.cpp).
    uint32_t c1Mismatch(const SceneObject& obj) const;
    void c1NegOld(const SceneObject& obj);
    void c1PostCheck(uint32_t negId);
    void noteSelMoved(uint32_t objectId, SceneObject& obj);
    // Attachment-follow matrices already copied into committed lists. commit()
    // carries this into _commitDirty and clears it after the frame handoff.
    bool _directCommitDirty = false;
    bool _skinnedDirty = false;                    // true when skinned transforms/meshes change

    bool _active = false;  // when false, commit() is a no-op (old path used)

    // Committed draw lists — cached between frames, rebuilt only when dirty.
    std::vector<DrawCommand> _committedOpaque;
    std::vector<DrawCommand> _committedTransparent;
    std::vector<uint32_t> _committedOpaqueHashes;       // parallel to _committedOpaque
    std::vector<uint32_t> _committedTransparentHashes;  // parallel to _committedTransparent
    std::vector<uint32_t> _committedOpaqueLids;         // [BLINKSET] parallel to _committedOpaque
    std::vector<uint32_t> _committedTransparentLids;    // [BLINKSET] parallel to _committedTransparent
    std::vector<SkinnedDrawCommand> _committedSkinnedOpaque;
    std::vector<SkinnedDrawCommand> _committedSkinnedTransparent;
    std::vector<uint32_t> _committedSkinnedOpaqueHashes;       // parallel to _committedSkinnedOpaque
    std::vector<uint32_t> _committedSkinnedTransparentHashes;  // parallel to _committedSkinnedTransparent
    std::vector<uint32_t> _committedSkinnedOpaqueLids;          // object-attribution, parallel to skinned opaque
    std::vector<uint32_t> _committedSkinnedTransparentLids;     // object-attribution, parallel to skinned transparent
    std::vector<uint32_t> _committedSkinnedAvatarIds;
    std::unordered_map<uint32_t, uint32_t> _committedSkinnedDrawParts;
    std::vector<uint32_t> _committedSkinnedHighlightAvatarIds;
    bool _committed = false;   // true after first successful commit
    bool _commitDirty = false; // true when committed lists changed this frame

    // [SkinFlap] triage counters (see public getters).
    uint32_t _commitPidOk = 0;
    uint32_t _commitPidDead = 0;
    uint32_t _commitPidZero = 0;
};
