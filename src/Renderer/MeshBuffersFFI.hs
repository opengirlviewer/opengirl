{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Haskell FFI binding for off-heap mesh-buffer storage (Variant B, session-22).
--
-- Provides primitive opaque handles that Haskell holds as @Ptr MeshBuffersC@
-- and @Ptr SkinInfoC@. The GHC nonmoving marker does not trace into C-malloced
-- memory, so @CacheEntry (CEReady !MeshBuffersH)@ becomes a primitive
-- 8-byte-pointer field — eliminating the nonmoving-marker-vs-mutator race
-- identified in session-21 ('project_nonmoving_mark_race_vehicle.md').
--
-- __Stage 3 of session-22 Variant B week-1 plan.__ This module is declared here
-- and added to cabal exposed-modules. Stage 3 gate: @cabal build opengirl@
-- succeeds with this module imported but unused elsewhere. Stage 4 swaps the
-- @CEReady@ payload and wires consumer sites.
--
-- Memory discipline (applied at integration time in Stage 4):
--
-- * Handles are refcounted on the C side. Haskell holds raw 'Ptr' (not
--   'ForeignPtr') because 'ForeignPtr' finalizers fire non-deterministically
--   at GC time, which is incompatible with deterministic TP-drain timing.
--   Explicit 'c_mesh_buffers_retain' on clone, 'c_mesh_buffers_release' on
--   drop/eviction.
-- * Returned pointers from accessors (e.g. 'c_mesh_buffers_get_skin_info') are
--   __borrowed__ — valid only while the owning handle is retained. Do not
--   release or free them directly.
-- * Create-time arrays (ranges, joint names, matrices, LOD struct pointers)
--   are caller-owned; the C side deep-copies what it needs.
--
-- Race elimination argument (see 'session21_variant_b_scoping.md' §3):
-- @newtype MeshBuffersH = MeshBuffersH (Ptr MeshBuffersC)@ stores exactly one
-- primitive 'Ptr'. 'NFData' is primitive-only — @rnf (MeshBuffersH p) = p \`seq\` ()@
-- forces the pointer to WHNF without any deep walk (there is nothing to walk;
-- the payload is C memory). The nonmoving marker sees a primitive field and
-- does not dereference into C-malloced storage.
module Renderer.MeshBuffersFFI
  ( -- * Opaque handle types
    MeshBuffersC
  , SkinInfoC
    -- * Haskell newtype wrapper
  , MeshBuffersH (..)
    -- * POD struct carrying a submesh-range pair (startIndex, indexCount)
  , MeshBuffersRange (..)
    -- * POD LOD struct for create-time input
  , LODBuffersC (..)
  , emptyLODBuffersC
    -- * v1-minimum FFI imports
  , c_mesh_buffers_create
  , c_mesh_buffers_create_from_asset   -- STAGE 7: C++ off-heap decode
  , c_mesh_buffers_create_from_blob    -- M84: worker-prepared CPU blob -> render upload
  , c_mesh_decode_last_fail_reason     -- [MeshFail] 2026-06-10: capacity-vs-parse discriminator
  , c_mesh_asset_is_rigged             -- STAGE 7: header-only rigged classifier
  , c_mesh_decode_set_skeleton         -- STAGE 7 RIGGED: skeleton name->idx table
  , c_mesh_buffers_retain
  , c_mesh_buffers_release
  , c_mesh_buffers_select_lod
  , c_mesh_buffers_swap_active_lod
  , c_mesh_buffers_swap_active_lod_from_asset
  , c_mesh_buffers_is_rigged
  , c_mesh_buffers_get_skin_info
    -- * Stage 4 integration additions
  , c_mesh_buffers_get_index_count
  , c_mesh_buffers_get_submesh_ranges
  , c_skin_info_get_joint_count
  , c_skin_info_get_joint_name
  , c_skin_info_get_inv_bind_matrices_ptr
  , c_skin_info_get_alt_inv_bind_matrices_ptr
    -- * Session-42 TAM Warm-tier S3 — tier transition FFI
  , c_mesh_buffers_demote_to_warm
  , c_mesh_buffers_promote_to_hot
  , c_mesh_buffers_get_tier
  , c_mesh_cache_drain_pending_tier_transitions
  , c_mesh_cache_get_pending_demote_count
  , c_mesh_cache_get_pending_promote_count
  , c_mesh_cache_get_warm_tier_path
  , c_mesh_cache_get_tier_transition_completed_gen
  , c_mesh_inventory_gen
    -- * C2 cache-migration FFI — engine UUID -> MeshBuffersC_S* map
  , c_mesh_register_uuid
  , c_mesh_lookup_by_uuid
    -- * C5 cache-migration FFI — engine-owned mesh LRU (retires Haskell mcEntries)
  , c_mesh_touch_batch
  , c_mesh_warm_members_batch
  , c_mesh_query_oldest_hot
  , c_mesh_query_oldest_hot_v2
  , c_mesh_query_oldest_warm
  , c_mesh_count_by_tier
  , c_mesh_release_all
    -- * C4 cache-migration FFI — engine RESOLVED + worker-CLAIM + terminal-DROP sets
  , c_mesh_try_claim
  , c_mesh_release_claim
  , c_mesh_clear_claims
  , c_mesh_snapshot_inflight
  , c_mesh_snapshot_resolved
    -- * Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator
  , c_mesh_cache_drain_buffer_swapped
  , c_mesh_cache_reset_buffer_swapped
    -- * Stage-4 freed-buffer FIX: skinned-redispatch avatar-LID drain
  , c_mesh_cache_drain_skinned_redispatch
  , c_mesh_cache_drain_nonrigged_redispatch
  , c_mesh_mark_dropped
  , c_mesh_snapshot_dropped
  , c_mesh_clear_dropped
  , c_mesh_staging_snapshot_uuids
  , c_mesh_pump_filter
    -- * C3 cache-migration FFI — mesh worker->render staging queue (AV-KILL core)
  , MeshStagedItemC (..)
  , msiUuidPtr
  , c_mesh_staging_push
  , c_mesh_staging_push_prepared
  , c_mesh_staging_drain
  , c_mesh_staging_requeue
  , c_mesh_staging_requeue_prepared
  , c_mesh_staging_free
  , c_mesh_staging_clear
  , c_mesh_staging_bytes
  , c_mesh_staging_depth
  , MeshStagingOwnershipC (..)
  , c_mesh_staging_ownership_snapshot
  , MeshCreateAsyncStatsC (..)
  , c_mesh_create_decode_to_blob
  , c_mesh_create_blob_free
  , c_mesh_create_async_stats
    -- * Async LOD-swap decode pipeline (2026-06-24, _ASYNC_LOD_DESIGN.md)
  , LodStagedItemC (..)
  , lsiUuidPtr
  , c_lod_decode_to_cpu
  , c_lod_staging_push
  , c_lod_staging_drain
  , c_lod_staging_apply
  , c_lod_staging_clear
  , c_lod_staging_depth
  , c_lod_staging_bytes
  , c_mesh_buffers_promote_epoch
    -- * Tier-state values (mirror C-side enum in renderer_c_api.h)
  , meshTierHotVal
  , meshTierWarmVal
  , meshTierInTransitVal
  , meshTierReleasedVal
    -- * Null-pointer sentinels
  , nullMeshBuffersH
  , isNullMeshBuffersH
    -- * [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's engine membership flags
  , c_mesh_redrive_flags
  ) where

import Control.DeepSeq (NFData (..))
import Data.Int (Int32)
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CString)
-- CFloat(..) — data constructor must be in scope for GHC FFI marshalling
import Foreign.C.Types (CFloat(..))
import Foreign.Ptr (Ptr, nullPtr, castPtr)
import Foreign.Storable (Storable (..))

-- ----------------------------------------------------------------
-- Phantom types — opaque to Haskell, defined in C (mesh_cache.h).
-- @EmptyDataDecls@ makes them zero-constructor types used only in 'Ptr'.
-- ----------------------------------------------------------------

-- | Opaque C struct @MeshBuffersC_S@ holding refcounted off-heap mesh payload.
data MeshBuffersC

-- | Opaque C struct @SkinInfoC_S@ (joint names + inverse-bind matrices).
data SkinInfoC

-- | POD C struct @LODBuffersC_C@ used only as create-time input. Haskell
-- stacks one instance per lower LOD and passes @Ptr LODBuffersC@ into
-- 'c_mesh_buffers_create'. Concrete Storable (Stage 4).
--
-- C layout (renderer_c_api.h line ~160):
--
-- @
-- typedef struct {
--     uint8_t present;             // offset 0
--     uint8_t _pad[3];             // offset 1-3
--     BufferHandle_C vertex_buffer; // offset 8  (uint64_t aligned)
--     BufferHandle_C index_buffer;  // offset 16
--     uint32_t index_count;        // offset 24
--     uint32_t submesh_count;      // offset 28
--     const MeshBuffersRange_C* submesh_ranges; // offset 32 (ptr aligned)
-- } LODBuffersC_C;
-- @
--
-- Total size: 40 bytes, alignment 8.
data LODBuffersC = LODBuffersC
  { lcbPresent       :: !Word8
  , lcbVertexBuffer  :: !Word64
  , lcbIndexBuffer   :: !Word64
  , lcbIndexCount    :: !Word32
  , lcbSubmeshCount  :: !Word32
  , lcbSubmeshRanges :: !(Ptr MeshBuffersRange)
  } deriving (Eq, Show)

-- | Absent LOD sentinel (all zero; present=0).
emptyLODBuffersC :: LODBuffersC
emptyLODBuffersC = LODBuffersC 0 0 0 0 0 nullPtr

instance Storable LODBuffersC where
  sizeOf _    = 40
  alignment _ = 8
  peek p = do
    present <- peekByteOff p 0
    vb      <- peekByteOff p 8
    ib      <- peekByteOff p 16
    ic      <- peekByteOff p 24
    sc      <- peekByteOff p 28
    sr      <- peekByteOff p 32
    pure (LODBuffersC present vb ib ic sc sr)
  poke p (LODBuffersC present vb ib ic sc sr) = do
    pokeByteOff p 0  present
    pokeByteOff p 1  (0 :: Word8)   -- _pad[0]
    pokeByteOff p 2  (0 :: Word8)   -- _pad[1]
    pokeByteOff p 3  (0 :: Word8)   -- _pad[2]
    -- 4..7 compiler padding (uninitialized; never read)
    pokeByteOff p 8  vb
    pokeByteOff p 16 ib
    pokeByteOff p 24 ic
    pokeByteOff p 28 sc
    pokeByteOff p 32 sr

-- ----------------------------------------------------------------
-- MeshBuffersH newtype — Haskell-side handle representation.
-- ----------------------------------------------------------------

-- | Primitive pointer wrapper. Stored in 'Viewer.MeshCache.CacheEntry' once
-- Stage 4 lands. 'rnf' is primitive-only by construction.
newtype MeshBuffersH = MeshBuffersH { unMeshBuffersH :: Ptr MeshBuffersC }
  deriving (Eq, Ord, Show)

-- | NFData — forces the 'Ptr' to WHNF. No deep walk possible: the C-side
-- payload lives outside GHC's heap and is not traced by the nonmoving marker.
instance NFData MeshBuffersH where
  rnf (MeshBuffersH p) = p `seq` ()

-- | Null sentinel (represents absence).
nullMeshBuffersH :: MeshBuffersH
nullMeshBuffersH = MeshBuffersH nullPtr

-- | True when handle is 'nullMeshBuffersH' (or any null pointer).
isNullMeshBuffersH :: MeshBuffersH -> Bool
isNullMeshBuffersH (MeshBuffersH p) = p == nullPtr

-- ----------------------------------------------------------------
-- MeshBuffersRange — POD Storable for (startIndex, indexCount) pairs.
-- Layout: two Int32 fields, total 8 bytes, alignment 4. Matches C struct
-- MeshBuffersRange_C in renderer_c_api.h.
-- ----------------------------------------------------------------

-- | Submesh index range within a vertex/index buffer pair.
data MeshBuffersRange = MeshBuffersRange
  { mbrStartIndex :: !Int32
  , mbrIndexCount :: !Int32
  } deriving (Eq, Show)

instance Storable MeshBuffersRange where
  sizeOf _    = 8
  alignment _ = 4
  peek p = do
    s <- peekByteOff p 0
    c <- peekByteOff p 4
    pure (MeshBuffersRange s c)
  poke p (MeshBuffersRange s c) = do
    pokeByteOff p 0 s
    pokeByteOff p 4 c

-- ----------------------------------------------------------------
-- v1-minimum FFI imports.
--
-- These match the extern "C" signatures in engine/renderer_c_api.h. Do not
-- change signature without updating BOTH sides + cabal's link flags.
-- ----------------------------------------------------------------

-- | Allocate a new off-heap mesh-buffer handle. Refcount = 1 on return.
-- Returns 'nullPtr' on bad input (zero VB/IB handle or zero index count).
-- All passed-in arrays are caller-owned; C side deep-copies.
foreign import ccall unsafe "mesh_buffers_create"
  c_mesh_buffers_create
    :: Word64                          -- ^ vertex_buffer (BufferHandle)
    -> Word64                          -- ^ index_buffer  (BufferHandle)
    -> Word32                          -- ^ index_count (high-LOD)
    -> Ptr MeshBuffersRange            -- ^ submesh_ranges (nullable)
    -> Word32                          -- ^ submesh_count
    -> Word8                           -- ^ is_rigged (0 or 1)
    -> Ptr CFloat                      -- ^ bind_shape_matrix_16f (nullable)
    -> Word32                          -- ^ skin_joint_count (0 if no skin)
    -> Ptr CString                     -- ^ skin_joint_names (nullable)
    -> Ptr CFloat                      -- ^ skin_inv_bind_matrices (nullable)
    -> Ptr CFloat                      -- ^ skin_alt_inv_bind_matrices (nullable)
    -> Ptr LODBuffersC                 -- ^ medium_lod (nullable)
    -> Ptr LODBuffersC                 -- ^ low_lod    (nullable)
    -> Ptr LODBuffersC                 -- ^ lowest_lod (nullable)
    -> IO (Ptr MeshBuffersC)           -- ^ new handle or 'nullPtr'

-- | STAGE 7: decode a complete SL .mesh asset entirely in C++ (binary-LLSD parse +
-- zlib inflate + U16 dequantize) straight into GPU buffers, returning the same
-- handle 'c_mesh_buffers_create' produces — so decoded vertex data never touches
-- the GHC heap. Returns 'nullPtr' on any decode failure, a degenerate/>65536-vertex
-- mesh, OR a RIGGED mesh (non-rigged-first cutover; caller falls back to the Haskell
-- decode for rigged). Must be called on the render thread (Renderer_CreateBuffer).
foreign import ccall unsafe "mesh_buffers_create_from_asset"
  c_mesh_buffers_create_from_asset
    :: Ptr Word8                       -- ^ raw asset bytes
    -> Word32                          -- ^ length
    -> IO (Ptr MeshBuffersC)           -- ^ new handle or 'nullPtr'

-- | M84 Step 3: validate/view a worker-prepared CPU blob and perform only the
-- render-owned GPU upload.  The blob remains staging-owned for the duration of
-- this call and is freed/requeued by the caller afterwards.
foreign import ccall unsafe "mesh_buffers_create_from_blob"
  c_mesh_buffers_create_from_blob
    :: Ptr Word8
    -> Word32
    -> IO (Ptr MeshBuffersC)

-- | [MeshFail] (2026-06-10): reason for the most recent
-- 'c_mesh_buffers_create_from_asset' nullPtr on the render thread.
-- 0 = success, 1 = parse failure (terminal), 2 = atlas-capacity
-- (Renderer_CreateBuffer INVALID_BUFFER — transient, RETRYABLE), 3 = handle.
foreign import ccall unsafe "mesh_decode_last_fail_reason"
  c_mesh_decode_last_fail_reason :: IO Int32

-- | STAGE 7: header-only rigged classifier (no decompress; touches no engine/GPU
-- state, safe off the render thread). 1 = rigged (skin size>0), 0 = non-rigged,
-- -1 = unparseable. Lets the worker route only non-rigged meshes to the C++ decode.
foreign import ccall unsafe "mesh_asset_is_rigged"
  c_mesh_asset_is_rigged
    :: Ptr Word8 -> Word32 -> IO Int32

-- | STAGE 7 RIGGED: install the skeleton joint-name -> index table consumed by
-- the C++ rigged decode path. Call ONCE at startup on the render thread with
-- defaultSkeleton's joint names in index order, BEFORE any rigged mesh is decoded.
-- A rigged asset decoded before this is called returns 'nullPtr' (Haskell-decode
-- fallback). @Ptr CString@ is the @const char* const*@ names array; @Word32@ the count.
foreign import ccall unsafe "mesh_decode_set_skeleton"
  c_mesh_decode_set_skeleton
    :: Ptr CString -> Word32 -> IO ()

-- | Atomic refcount increment. Safe to call from any thread. No-op on null.
foreign import ccall unsafe "mesh_buffers_retain"
  c_mesh_buffers_retain :: Ptr MeshBuffersC -> IO ()

-- | Atomic refcount decrement. At zero: GPU buffers enqueued for
-- FIF-deferred destroy, SkinInfo shared-ref decremented, struct freed.
-- No-op on null.
foreign import ccall unsafe "mesh_buffers_release"
  c_mesh_buffers_release :: Ptr MeshBuffersC -> IO ()

-- | LOD selector — port of 'Viewer.MeshCache.selectLODBuffers' to C.
-- Returns 0 on success (out-params filled); -1 on null handle. Returned
-- ranges pointer is borrowed (valid while handle is retained).
foreign import ccall unsafe "mesh_buffers_select_lod"
  c_mesh_buffers_select_lod
    :: Ptr MeshBuffersC                -- ^ handle
    -> CFloat                          -- ^ distance
    -> CFloat                          -- ^ radius
    -> Ptr Word64                      -- ^ out vertex_buffer
    -> Ptr Word64                      -- ^ out index_buffer
    -> Ptr Word32                      -- ^ out index_count
    -> Ptr (Ptr MeshBuffersRange)      -- ^ out ranges (borrow)
    -> Ptr Word32                      -- ^ out range_count
    -> IO Int32                        -- ^ 0 on success, -1 on null handle

-- | Per-LOD atlas residency (2026-06-03): atomically replace the active (drawn)
-- main-slot vertex/index buffers + ranges with a newly-uploaded LOD. The caller
-- creates the new VB/IB via 'rendererCreateBuffer' from decoded LOD data, then
-- calls this to splice them in; the old main-slot GPU buffers are FIF-deferred
-- for destroy by the engine. Render-thread only. @new_range_count@ MUST equal
-- the HIGH submesh count (per-face TE binding indexes by submesh position).
-- Returns 0 on success, -1 on bad input.
foreign import ccall unsafe "mesh_buffers_swap_active_lod"
  c_mesh_buffers_swap_active_lod
    :: Ptr MeshBuffersC                -- ^ handle
    -> Word64                          -- ^ new vertex_buffer (BufferHandle)
    -> Word64                          -- ^ new index_buffer  (BufferHandle)
    -> Word32                          -- ^ new index_count
    -> Ptr MeshBuffersRange            -- ^ new submesh_ranges
    -> Word32                          -- ^ new submesh_count
    -> IO Int32                        -- ^ 0 on success, -1 on bad input

-- | Fused on-demand LOD swap fully off the GHC heap (2026-06-13, ~10GB cold-load
-- fix): decode the EXACT @target_level@ (0=high..3=lowest) from the off-heap asset
-- bytes in C++, guard submesh count == @expected_high_count@ + no empty range, create
-- the new GPU buffers, FIF-defer the old — NO transient GHC-heap VS.Vector. Render
-- thread only. 0=swapped, 1=retry (truncated asset OR atlas-capacity), 2=incompatible.
foreign import ccall unsafe "mesh_buffers_swap_active_lod_from_asset"
  c_mesh_buffers_swap_active_lod_from_asset
    :: Ptr MeshBuffersC                -- ^ handle
    -> Ptr Word8                       -- ^ raw asset bytes (off-heap)
    -> Word32                          -- ^ length
    -> Int32                           -- ^ target level (0=high,1=medium,2=low,3=lowest)
    -> Word32                          -- ^ expected HIGH submesh count
    -> IO Int32                        -- ^ 0=swapped, 1=retry, 2=incompatible

-- | 0 or 1. Returns 0 on null handle.
foreign import ccall unsafe "mesh_buffers_is_rigged"
  c_mesh_buffers_is_rigged :: Ptr MeshBuffersC -> IO Word8

-- | Returns the borrowed 'Ptr SkinInfoC' (may be 'nullPtr' when absent).
-- v1-minimum: only presence checking is available to Haskell. Joint-count
-- accessor below covers consumer needs; matrix/joint-name accessors land
-- in week 2.
foreign import ccall unsafe "mesh_buffers_get_skin_info"
  c_mesh_buffers_get_skin_info :: Ptr MeshBuffersC -> IO (Ptr SkinInfoC)

-- | High-LOD index count. Returns 0 on null handle. Direct accessor (vs.
-- 'c_mesh_buffers_select_lod' workaround) for sites reading @mbIndexCount@
-- in isolation (OpenGirl.hs:3416/3419/3434/4973, WorldDemo.hs:2465,
-- Oracle.hs:77/146).
foreign import ccall unsafe "mesh_buffers_get_index_count"
  c_mesh_buffers_get_index_count :: Ptr MeshBuffersC -> IO Word32

-- | Borrow the high-LOD submesh-ranges array. Returns (ptr, count) via
-- out-param. Caller must not free. Ptr is valid while handle retained.
foreign import ccall unsafe "mesh_buffers_get_submesh_ranges"
  c_mesh_buffers_get_submesh_ranges
    :: Ptr MeshBuffersC -> Ptr Word32 -> IO (Ptr MeshBuffersRange)

-- | Number of skin joints. Returns 0 on null. Covers @length (siJointNames si)@
-- reads at OpenGirl.hs:3410/3435/4975 + Oracle.hs:79.
foreign import ccall unsafe "skin_info_get_joint_count"
  c_skin_info_get_joint_count :: Ptr SkinInfoC -> IO Word32

-- | Borrow the joint name at index. Returns 'nullPtr' on out-of-bounds /
-- null skin info. Caller should 'peekCString' to get a 'String' without
-- freeing the source.
foreign import ccall unsafe "skin_info_get_joint_name"
  c_skin_info_get_joint_name :: Ptr SkinInfoC -> Word32 -> IO CString

-- | Borrow the flat inverse-bind-matrices array (16*joint_count col-major
-- floats). Returns 'nullPtr' if absent. Valid while handle retained.
foreign import ccall unsafe "skin_info_get_inv_bind_matrices_ptr"
  c_skin_info_get_inv_bind_matrices_ptr :: Ptr SkinInfoC -> IO (Ptr CFloat)

-- | Borrow the flat alt-inverse-bind-matrices array (16*joint_count col-major
-- floats). Returns 'nullPtr' if the asset didn't author @alt_inverse_bind_matrix@.
-- Translation component (indices 12,13,14 of each 16-float block) is the
-- per-joint LOCAL position override per FS LLVOAvatar::addAttachmentOverridesForObject.
foreign import ccall unsafe "skin_info_get_alt_inv_bind_matrices_ptr"
  c_skin_info_get_alt_inv_bind_matrices_ptr :: Ptr SkinInfoC -> IO (Ptr CFloat)

-- ----------------------------------------------------------------
-- Session-42 TAM Warm-tier S3 — tier transition FFI.
--
-- These match the @extern "C"@ exports added in S2 (commit 03570e3) at
-- @engine/renderer_c_api.h@ + @engine/mesh_cache.h@. The Haskell side
-- consumes them from @Viewer.MeshCache.evictOldest@ (demote-on-LRU-pick) +
-- @Viewer.MeshCache.lookupMesh@ (promote-on-CEWarm-touch).
--
-- UMA path: demote/promote are atomic CAS state updates (no DMA); on
-- discrete the engine enqueues for next-frame-boundary drain. See
-- @memory/project_tam_warm_tier_design.md§§5–6@ for the lazy-on-render-touch
-- promotion pattern + per-frame budget rationale.
-- ----------------------------------------------------------------

-- | Demote a Hot mesh to Warm. Returns 0 on enqueued/applied, -1 on rejected
-- (NULL handle, already demoted, in-transit, or released). UMA path = immediate
-- atomic state update; discrete path = enqueued for next frame-boundary drain.
foreign import ccall unsafe "mesh_buffers_demote_to_warm"
  c_mesh_buffers_demote_to_warm :: Ptr MeshBuffersC -> IO Int32

-- | Promote a Warm mesh back to Hot. Symmetric to demote.
foreign import ccall unsafe "mesh_buffers_promote_to_hot"
  c_mesh_buffers_promote_to_hot :: Ptr MeshBuffersC -> IO Int32

-- | Returns current tier as one of 'meshTierHotVal' / 'meshTierWarmVal' /
-- 'meshTierInTransitVal' / 'meshTierReleasedVal'. 0 (HOT) on null handle.
-- Lock-free atomic load; safe from any thread.
foreign import ccall unsafe "mesh_buffers_get_tier"
  c_mesh_buffers_get_tier :: Ptr MeshBuffersC -> IO Word32

-- | Render-thread frame hook: drain pending demote + promote queues with
-- per-frame budgets. Pass 0 for either to use engine defaults (8 demotes /
-- 4 promotes per frame). UMA path: queues empty, fast return. Discrete:
-- drain up to budget. Mirrors @c_mesh_cache_drain_pending_destroys_impl@
-- pattern; caller (OpenGirl draw loop) sequences after the existing destroy
-- drain at frame boundary.
foreign import ccall unsafe "mesh_cache_drain_pending_tier_transitions"
  c_mesh_cache_drain_pending_tier_transitions :: Word32 -> Word32 -> IO ()

-- | Diagnostics — pending queue size (cohort harness telemetry, S4).
foreign import ccall unsafe "mesh_cache_get_pending_demote_count"
  c_mesh_cache_get_pending_demote_count :: IO Word32

-- | Diagnostics — pending queue size (cohort harness telemetry, S4).
foreign import ccall unsafe "mesh_cache_get_pending_promote_count"
  c_mesh_cache_get_pending_promote_count :: IO Word32

-- | Engine memory-architecture path detected at init. Returns one of
-- 0 (UNINIT, before init) / 1 (UMA_UNIFIED, integrated GPU with shared
-- system RAM ≥ 2 GB DEVICE_LOCAL+HOST_VISIBLE heap) / 2 (DISCRETE_SEPARATE,
-- discrete GPU using HOST_VISIBLE+HOST_COHERENT pinned-system-RAM region).
-- Stable for engine lifetime once set by @ResourceManager::init@. S2 boot-log
-- smoke validated DISCRETE_SEPARATE on yeuph's RTX 3070.
foreign import ccall unsafe "mesh_cache_get_warm_tier_path"
  c_mesh_cache_get_warm_tier_path :: IO Word32

-- | BUG-A4-001 Option 2: tier-transition completion generation counter.
-- Monotonically incrementing 64-bit. Read once per frame on the render
-- thread and xor into the visFP seed; when this generation changes the
-- draw-cache invalidates for ALL objects. O(1) per-frame replacement for
-- Phase 2A's Option 1 per-object FFI fold (which would have been O(N)).
foreign import ccall unsafe "mesh_cache_get_tier_transition_completed_gen"
  c_mesh_cache_get_tier_transition_completed_gen :: IO Word64

-- | CI-2 GENMEMO (2026-07-30): the engine MESH-INVENTORY change generation
-- (@g_meshInvGen@) — the exact counter @engine_refeed_meshes_own@'s own
-- early-out gates on (@draw_builder.cpp@ REFEED-GEN). Monotonic, 64-bit,
-- acquire load, no locks; safe to call every frame on the render thread.
--
-- COVERAGE (what a bump means): some mutation occurred that the refeed walk's
-- projection can observe — a @g_mesh_by_uuid@ insert or erase, a @tier_state@
-- transition into or out of HOT, or an in-place vb\/ib re-mint. Equivalently:
-- if this is UNCHANGED between two reads, the set
-- @{uuid in g_mesh_by_uuid : tier == HOT} -> handle ptr@ is identical.
--
-- NOT COVERED (and this is the load-bearing half): anything avatar-side.
-- Appearance, attachments and the face-data fallback table are invisible to
-- this counter; a consumer whose inputs include those MUST key on their own
-- signal (see @meshFaceDataGen@ in "Viewer.AvatarAttachmentCache") instead of,
-- or in addition to, this one.
--
-- Distinct from 'c_mesh_cache_get_tier_transition_completed_gen', which counts
-- DRAIN COMPLETIONS (a coarser, once-per-drain signal used to invalidate the
-- draw cache); this one bumps per observable inventory mutation.
foreign import ccall unsafe "mesh_inventory_gen"
  c_mesh_inventory_gen :: IO Word64

-- C2 cache-migration FFI (additive): engine UUID -> MeshBuffersC_S* map.
-- c_mesh_register_uuid ships default-ON (the map is the C2 deliverable, kept in
-- sync at the create/release chokepoints). c_mesh_lookup_by_uuid /
-- c_mesh_map_size are oracle-only readers in C2 (NOTHING in the production render
-- path consumes the map yet — that is C3). lookup returns a BORROWED handle (not
-- retained) or nullPtr. This module is an FFI leaf: it deliberately does NOT
-- import LLCommon.UUID / Data.ByteString, so the UUID-marshalling helper lives in
-- MeshCache.hs (which already has those in scope). uuid args are Ptr Word8 (raw 16B).
foreign import ccall unsafe "mesh_register_uuid"
  c_mesh_register_uuid :: Ptr Word8 -> Ptr MeshBuffersC -> IO ()

foreign import ccall unsafe "mesh_lookup_by_uuid"
  c_mesh_lookup_by_uuid :: Ptr Word8 -> IO (Ptr MeshBuffersC)

-- C5 cache-migration FFI: engine-owned mesh LRU (retires Haskell mcEntries). The
-- render thread re-keys its eviction orchestration off the engine last_used_frame
-- field via these. FFI leaf: raw Ptr Word8 (uuid in/out buffers); the BS-using
-- wrappers live in MeshCache.hs. touch_batch: n inline 16B uuids + frame. The two
-- oldest-* queries write up to n raw 16B uuids (+ HOT also n u64 last_used frames)
-- and return the count written. count_by_tier writes (hot,warm) to two u32 out-ptrs.
-- release_all bulk-releases every registered live handle (TP sweep).
foreign import ccall unsafe "mesh_touch_batch"
  c_mesh_touch_batch :: Ptr Word8 -> Word32 -> Word64 -> IO ()

-- rung 3b (2026-07-11): batched WARM-membership query. Collapses the kept-touch
-- warm-promote recovery pass's per-candidate (c_mesh_lookup_by_uuid + c_mesh_buffers_get_tier
-- — 2 crossings + 1 g_live_mesh_mutex acquisition EACH) scan over the full resident set
-- into ONE crossing over a flat 16N input UUID buffer; the engine takes the live-mesh mutex
-- ONCE and writes one WARM flag byte (1/0) per input into out_warm. Returns an FNV-1a-64 of
-- the input UUID words it read when wantChecksum!=0 (transport oracle), else 0. Pure
-- derivation over engine tier state; membership byte-identical to the per-item warmMembers.
foreign import ccall unsafe "mesh_warm_members_batch"
  c_mesh_warm_members_batch :: Ptr Word8 -> Word32 -> Ptr Word8 -> Word8 -> IO Word64

foreign import ccall unsafe "mesh_query_oldest_hot"
  c_mesh_query_oldest_hot :: Word32 -> Word64 -> Word64
                          -> Ptr Word8 -> Word32
                          -> Ptr Word8 -> Ptr Word64 -> IO Word32

-- | PROTECT-UNION rung 4 (2026-09-08). Identical to 'c_mesh_query_oldest_hot' except
-- WHERE THE PROTECT SET COMES FROM: the caller hands over only the Haskell REMAINDER of
-- the protect algebra and the engine 3-way merges in the components it owns —
-- @fp@ (rung 1) and @dp@ (rung 2) — before reaching the UNCHANGED ranking code.
-- @flags@ bit0 = union fp, bit1 = union dp.
--
-- ⛔ A cleared bit MUST be paired with the matching Haskell set inside @extra@: unioning
-- an engine store that is not being maintained gives an UNDER-INCLUSIVE protect set,
-- which is the evict-a-visible-mesh class, not a perf regression.
-- ⛔ The exclusions and the "last_used_frame ASC, UUID ASC" tiebreak are untouched by
-- this variant and must stay so — that tiebreak is a standing PIN_SEQ obligation.
-- Implemented in @engine/draw_builder.cpp@ (the PROTECT-UNION block), which calls
-- @mesh_query_oldest_hot_impl@ unmodified.
foreign import ccall unsafe "mesh_query_oldest_hot_v2"
  c_mesh_query_oldest_hot_v2 :: Word32 -> Word64 -> Word64
                             -> Ptr Word8 -> Word32 -> Word32
                             -> Ptr Word8 -> Ptr Word64 -> IO Word32

foreign import ccall unsafe "mesh_query_oldest_warm"
  c_mesh_query_oldest_warm :: Word32 -> Word64 -> Word64 -> Ptr Word8 -> IO Word32

foreign import ccall unsafe "mesh_count_by_tier"
  c_mesh_count_by_tier :: Ptr Word32 -> Ptr Word32 -> IO ()

foreign import ccall unsafe "mesh_release_all"
  c_mesh_release_all :: IO ()

-- C4 cache-migration FFI: engine-authoritative RESOLVED + worker-CLAIM + terminal-
-- DROP sets (mirror the C1 texture claim/perm-drop). The render thread builds the
-- requestMeshesPump `needed` filter from these (resolved ∪ in-flight ∪ dropped) so
-- it no longer reads the shared mcEntries TVar for the CLAIM/DROP classes. FFI leaf:
-- raw Ptr Word8 (uuid args + UUID out-buffers); the BS-using Haskell wrappers live in
-- MeshCache.hs (which has LLCommon.UUID / Data.ByteString in scope). try_claim
-- returns 1 iff NOT already claimed. The bulk snapshots write up to max_out raw 16B
-- UUIDs and return the TOTAL count (caller grows + retries on truncation).
foreign import ccall unsafe "mesh_try_claim"
  c_mesh_try_claim :: Ptr Word8 -> IO Word8

foreign import ccall unsafe "mesh_release_claim"
  c_mesh_release_claim :: Ptr Word8 -> IO ()

foreign import ccall unsafe "mesh_clear_claims"
  c_mesh_clear_claims :: IO ()

foreign import ccall unsafe "mesh_snapshot_inflight"
  c_mesh_snapshot_inflight :: Ptr Word8 -> Word32 -> IO Word32

foreign import ccall unsafe "mesh_snapshot_resolved"
  c_mesh_snapshot_resolved :: Ptr Word8 -> Word32 -> IO Word32

-- Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator. drain
-- copies up to max_out raw 16-byte UUIDs into the out buffer, clears the accumulator,
-- and returns the TOTAL pending (caller detects total > max_out = cap-hit). reset drops
-- the accumulator without reading (TP).
foreign import ccall unsafe "mesh_cache_drain_buffer_swapped"
  c_mesh_cache_drain_buffer_swapped :: Ptr Word8 -> Word32 -> IO Word32

foreign import ccall unsafe "mesh_cache_reset_buffer_swapped"
  c_mesh_cache_reset_buffer_swapped :: IO ()

-- Stage-4 freed-buffer FIX (2026-06-21): drain the avatar LIDs whose committed SkinnedMesh
-- records were erased at a retire chokepoint (engine_scene_remove_skinned_by_buffer). drain
-- copies up to max_out LIDs into out, clears the accumulator, returns the TOTAL pending
-- (caller detects total > max_out = cap-hit). Mirrors c_mesh_cache_drain_buffer_swapped.
foreign import ccall unsafe "mesh_cache_drain_skinned_redispatch"
  c_mesh_cache_drain_skinned_redispatch :: Ptr Word32 -> Word32 -> IO Word32

-- Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling drain. The object LIDs whose
-- committed non-rigged draws were erased at a generic-release chokepoint
-- (engine_scene_remove_nonrigged_by_buffer). Same drain contract as the skinned drain.
foreign import ccall unsafe "mesh_cache_drain_nonrigged_redispatch"
  c_mesh_cache_drain_nonrigged_redispatch :: Ptr Word32 -> Word32 -> IO Word32

foreign import ccall unsafe "mesh_mark_dropped"
  c_mesh_mark_dropped :: Ptr Word8 -> IO ()

foreign import ccall unsafe "mesh_snapshot_dropped"
  c_mesh_snapshot_dropped :: Ptr Word8 -> Word32 -> IO Word32

foreign import ccall unsafe "mesh_clear_dropped"
  c_mesh_clear_dropped :: IO ()

foreign import ccall unsafe "mesh_staging_snapshot_uuids"
  c_mesh_staging_snapshot_uuids :: Ptr Word8 -> Word32 -> IO Word32
-- MESHPUMP-RELOCATE rung 6 (2026-09-09): engine-side requestMeshesPump `needed` filter.
foreign import ccall unsafe "mesh_pump_filter"
  c_mesh_pump_filter :: Ptr Word8 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32
                     -> Word32 -> Word32 -> Ptr Word8 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32
                     -> IO Word32

-- ----------------------------------------------------------------
-- C3 cache-migration FFI: mesh worker->render STAGING QUEUE (the [MIP-BLIT]
-- cold-load AV-KILL core). The forkIO fetch worker pushes a COPY of the raw
-- fetched bytes into an engine-owned queue instead of writing the heavy lazy
-- CEAsset/CEDecoded into the shared Haskell mcEntries TVar; the render thread
-- drains them, decodes, and writes CEReady — so no heavy lazy value crosses HECs
-- (the -xn optimistic-blackholing AV precondition is gone). Ships DEFAULT-ON.
-- FFI leaf: uuid/bytes are raw Ptr Word8 (no LLCommon.UUID / Data.ByteString here).
-- ----------------------------------------------------------------

-- | POD mirror of C @MeshStagedItem@ (renderer_c_api.h). 64-bit layout, default
-- alignment 8: uuid[16] @0, bytes(ptr) @16, len(u32) @24, gen(u32) @28,
-- payload_kind(u8) @32, source_len(u32) @36; total 40 bytes.  Step 3 consumes
-- source_len rather than charging packed-blob bytes to the source-byte probe.
-- The render drain peeks @bytes@ (render-owned heap buffer it must free/requeue),
-- @len@, @gen@ (TP stale-gen discard) and @is_unparseable@; the @uuid@ field is
-- peeked from the inline 16-byte offset by the caller via @msiUuidPtr@.
data MeshStagedItemC = MeshStagedItemC
  { msiBytes       :: !(Ptr Word8)
  , msiLen         :: !Word32
  , msiGen         :: !Word32
  , msiPayloadKind :: !Word8
  , msiSourceLen   :: !Word32
  } deriving (Eq, Show)

instance Storable MeshStagedItemC where
  sizeOf _    = 40
  alignment _ = 8
  peek p = do
    b   <- peekByteOff p 16
    len <- peekByteOff p 24
    gen <- peekByteOff p 28
    kind <- peekByteOff p 32
    sourceLen <- peekByteOff p 36
    pure (MeshStagedItemC b len gen kind sourceLen)
  poke p (MeshStagedItemC b len gen kind sourceLen) = do
    -- Render never constructs+pokes these for the engine (the engine fills them at
    -- drain); poke provided only for Storable totality / allocaArray peek round-trips.
    pokeByteOff p 16 b
    pokeByteOff p 24 len
    pokeByteOff p 28 gen
    pokeByteOff p 32 kind
    pokeByteOff p 36 sourceLen

-- | Pointer to the inline @uuid[16]@ field of a @MeshStagedItemC@ in a drain-out
-- array slot (offset 0). The 16 raw bytes are read straight from engine memory; no
-- copy is needed before reconstructing the LLUUID Haskell-side.
msiUuidPtr :: Ptr MeshStagedItemC -> Ptr Word8
msiUuidPtr = castPtr

-- | Worker push: COPY @bytes@ (len) into the engine queue. Returns 1=accepted,
-- 0=rejected (byte-cap OR depth-cap full → the worker must pause + retry; it must
-- NOT re-fetch while full). @gen@ is the TP generation stamp (mcGeneration).
foreign import ccall unsafe "mesh_staging_push"
  c_mesh_staging_push :: Ptr Word8 -> Ptr Word8 -> Word32 -> Word32 -> Word8 -> IO Word8

-- | Worker commit for a prepared CPU blob.  The engine copies @blob_len@ bytes
-- on success; @source_len@ preserves original-asset telemetry.  Rejection
-- transfers no ownership.
foreign import ccall unsafe "mesh_staging_push_prepared"
  c_mesh_staging_push_prepared
    :: Ptr Word8 -> Ptr Word8 -> Word32 -> Word32 -> Word32 -> IO Word8

-- | Render drain: pop up to @out_cap@ items from the FRONT into the caller-provided
-- array (allocaArray). Moves byte-ownership to each @msiBytes@ (render must free via
-- 'c_mesh_staging_free' or requeue via 'c_mesh_staging_requeue'). Returns the count.
foreign import ccall unsafe "mesh_staging_drain"
  c_mesh_staging_drain :: Word32 -> Ptr MeshStagedItemC -> IO Word32

-- | Render requeue (atlas-full capacity park): re-enqueue a render-owned buffer.
-- Net byte-counter change is zero (frees the passed buffer, pushes a fresh copy).
foreign import ccall unsafe "mesh_staging_requeue"
  c_mesh_staging_requeue :: Ptr Word8 -> Ptr Word8 -> Word32 -> Word32 -> Word8 -> IO ()

-- | Checked same-allocation transfer from outstanding owner back to the queue.
-- A zero result leaves the outstanding owner intact.
foreign import ccall unsafe "mesh_staging_requeue_prepared"
  c_mesh_staging_requeue_prepared :: Ptr Word8 -> IO Word8

-- | Free a drained/render-owned buffer AND decrement the engine byte counter by its
-- tracked len (the SOLE counter-decrement site). No-op on null.
foreign import ccall unsafe "mesh_staging_free"
  c_mesh_staging_free :: Ptr Word8 -> IO ()

-- | TP: drop all QUEUED (not-yet-drained) nodes + subtract their bytes. Drained-
-- but-outstanding render-owned buffers are freed by the render (drain gen-guard).
foreign import ccall unsafe "mesh_staging_clear"
  c_mesh_staging_clear :: IO ()

-- | Live staged + drained-not-yet-freed byte total (the pump's soft-brake input).
foreign import ccall unsafe "mesh_staging_bytes"
  c_mesh_staging_bytes :: IO Word64

-- | Current QUEUED node count (telemetry / drain early-out).
foreign import ccall unsafe "mesh_staging_depth"
  c_mesh_staging_depth :: IO Word32

-- | Mutex-consistent ownership proof for the initial-mesh staging chain.
data MeshStagingOwnershipC = MeshStagingOwnershipC
  { msoQueuedOwners      :: !Word64
  , msoOutstandingOwners :: !Word64
  , msoRetainedBytes     :: !Word64
  } deriving (Eq, Show)

instance Storable MeshStagingOwnershipC where
  sizeOf _ = 24
  alignment _ = 8
  peek p = MeshStagingOwnershipC
    <$> peekByteOff p 0 <*> peekByteOff p 8 <*> peekByteOff p 16
  poke p (MeshStagingOwnershipC q o b) = do
    pokeByteOff p 0 q
    pokeByteOff p 8 o
    pokeByteOff p 16 b

foreign import ccall unsafe "mesh_staging_ownership_snapshot"
  c_mesh_staging_ownership_snapshot :: Ptr MeshStagingOwnershipC -> IO Word8

-- | Worker-only pure decode.  The returned temporary is caller-owned until it
-- is copied into the staging queue and must be released with the paired free.
foreign import ccall safe "mesh_create_decode_to_blob"
  c_mesh_create_decode_to_blob
    :: Ptr Word8 -> Word32 -> Ptr Word32 -> Ptr Int32 -> IO (Ptr Word8)

foreign import ccall unsafe "mesh_create_blob_free"
  c_mesh_create_blob_free :: Ptr Word8 -> IO ()

-- | Fixed-width cumulative Step-3 audit POD (20 x uint64_t).
data MeshCreateAsyncStatsC = MeshCreateAsyncStatsC
  { mcasPreparedOk       :: !Word64
  , mcasPreparedFail     :: !Word64
  , mcasQueuedOk         :: !Word64
  , mcasQueuedFail       :: !Word64
  , mcasFallbackRaw      :: !Word64
  , mcasRawHaskell       :: !Word64
  , mcasRawEngineApply   :: !Word64
  , mcasBlobBytes        :: !Word64
  , mcasApplyAttempts    :: !Word64
  , mcasValidatedOk      :: !Word64
  , mcasValidatedFail    :: !Word64
  , mcasHashMismatch     :: !Word64
  , mcasUploadAttempts   :: !Word64
  , mcasUploadOk         :: !Word64
  , mcasCapacityRetry    :: !Word64
  , mcasGeometryCount    :: !Word64
  , mcasGeometryXorLo    :: !Word64
  , mcasGeometryXorHi    :: !Word64
  , mcasGeometrySumLo    :: !Word64
  , mcasGeometrySumHi    :: !Word64
  } deriving (Eq, Show)

instance Storable MeshCreateAsyncStatsC where
  sizeOf _ = 160
  alignment _ = 8
  peek p = MeshCreateAsyncStatsC
    <$> peekByteOff p 0   <*> peekByteOff p 8   <*> peekByteOff p 16
    <*> peekByteOff p 24  <*> peekByteOff p 32  <*> peekByteOff p 40
    <*> peekByteOff p 48  <*> peekByteOff p 56  <*> peekByteOff p 64
    <*> peekByteOff p 72  <*> peekByteOff p 80  <*> peekByteOff p 88
    <*> peekByteOff p 96  <*> peekByteOff p 104 <*> peekByteOff p 112
    <*> peekByteOff p 120 <*> peekByteOff p 128 <*> peekByteOff p 136
    <*> peekByteOff p 144 <*> peekByteOff p 152
  poke p s = do
    pokeByteOff p 0   (mcasPreparedOk s)
    pokeByteOff p 8   (mcasPreparedFail s)
    pokeByteOff p 16  (mcasQueuedOk s)
    pokeByteOff p 24  (mcasQueuedFail s)
    pokeByteOff p 32  (mcasFallbackRaw s)
    pokeByteOff p 40  (mcasRawHaskell s)
    pokeByteOff p 48  (mcasRawEngineApply s)
    pokeByteOff p 56  (mcasBlobBytes s)
    pokeByteOff p 64  (mcasApplyAttempts s)
    pokeByteOff p 72  (mcasValidatedOk s)
    pokeByteOff p 80  (mcasValidatedFail s)
    pokeByteOff p 88  (mcasHashMismatch s)
    pokeByteOff p 96  (mcasUploadAttempts s)
    pokeByteOff p 104 (mcasUploadOk s)
    pokeByteOff p 112 (mcasCapacityRetry s)
    pokeByteOff p 120 (mcasGeometryCount s)
    pokeByteOff p 128 (mcasGeometryXorLo s)
    pokeByteOff p 136 (mcasGeometryXorHi s)
    pokeByteOff p 144 (mcasGeometrySumLo s)
    pokeByteOff p 152 (mcasGeometrySumHi s)

foreign import ccall unsafe "mesh_create_async_stats"
  c_mesh_create_async_stats :: Ptr MeshCreateAsyncStatsC -> IO ()

-- ----------------------------------------------------------------
-- Async LOD-swap decode pipeline (2026-06-24, _ASYNC_LOD_DESIGN.md).
--
-- Moves the disk-read + single-LOD mesh-decode OFF the render thread onto a
-- forkIO worker pool; ONLY the GPU buffer-create + main-slot splice stays on
-- the render thread. Mirrors the C3 mesh-staging queue. Ships DEFAULT-ON.
--
-- Ownership/crash-safety contract (engine-enforced):
--  * The CpuMesh* (carried as @Ptr ()@ — opaque; the Haskell side NEVER
--    dereferences OR frees it) is created by 'c_lod_decode_to_cpu' OFF the
--    render thread and handed straight to 'c_lod_staging_push'.
--  * 'c_lod_staging_push' takes ownership of the CpuMesh IFF it returns 1; a
--    0 (cap reject) leaves the worker owning the SAME ptr to re-push.
--  * 'c_lod_staging_apply' (render thread) frees the CpuMesh on EVERY path
--    (swap / retry / incompatible / dropped) — Haskell never frees a CpuMesh.
--  * 'c_lod_staging_clear' (TP) deletes every still-queued CpuMesh.
-- ----------------------------------------------------------------

-- | POD mirror of C @LodStagedItem@ (renderer_c_api.h). x86-64 natural
-- alignment, sizeof == 48, alignment 8:
--   uuid[16] \@0, mesh(ptr) \@16, gen(u32) \@24, level(i32) \@28,
--   highCount(u32) \@32, epoch(u32) \@36, status(i32) \@40, 4B tail pad → 48.
-- The render drain peeks @mesh@ (engine-owned CpuMesh*, opaque — passed back to
-- 'c_lod_staging_apply' which frees it), @gen@ (TP stale-gen discard), @level@,
-- @highCount@ (GAP6 cross-check), @epoch@ (BLOCKER H1 gate) and @status@; the
-- @uuid@ field is read from the inline 16-byte offset via 'lsiUuidPtr'.
data LodStagedItemC = LodStagedItemC
  { lsiMesh      :: !(Ptr ())   -- ^ engine-owned CpuMesh* (opaque; nullable; never freed by Haskell)
  , lsiGen       :: !Word32
  , lsiLevel     :: !Int32
  , lsiHighCount :: !Word32
  , lsiEpoch     :: !Word32
  , lsiStatus    :: !Int32
  } deriving (Eq, Show)

instance Storable LodStagedItemC where
  sizeOf _    = 48
  alignment _ = 8
  peek p = do
    m   <- peekByteOff p 16
    gen <- peekByteOff p 24
    lvl <- peekByteOff p 28
    hc  <- peekByteOff p 32
    ep  <- peekByteOff p 36
    st  <- peekByteOff p 40
    pure (LodStagedItemC m gen lvl hc ep st)
  poke p (LodStagedItemC m gen lvl hc ep st) = do
    -- Render never constructs+pokes these for the engine (the engine fills them
    -- at drain); poke provided only for Storable totality + the apply round-trip
    -- (the drained array is passed BACK to c_lod_staging_apply element-wise).
    pokeByteOff p 16 m
    pokeByteOff p 24 gen
    pokeByteOff p 28 lvl
    pokeByteOff p 32 hc
    pokeByteOff p 36 ep
    pokeByteOff p 40 st

-- | Pointer to the inline @uuid[16]@ field of a @LodStagedItemC@ slot (offset 0).
-- The 16 raw bytes are read straight from engine memory.
lsiUuidPtr :: Ptr LodStagedItemC -> Ptr Word8
lsiUuidPtr = castPtr

-- | OFF-THREAD (worker) decode of EXACTLY @target_level@ (0=high..3=lowest; NO
-- fallback) from @asset@ (len bytes; caller-owned, may be freed after return)
-- into a freshly-allocated engine-owned CpuMesh; returns an OPAQUE @Ptr ()@ to it
-- (the Haskell side only carries it into 'c_lod_staging_push'). @out_status@ is
-- set to 0=ok / 1=retry (truncated/inflate-fail) / 2=incompatible (LOD absent/
-- empty/bad). Returns 'nullPtr' on any failure (with @out_status@ set). Touches
-- NO handle/GPU/render state — safe from a forkIO worker.
foreign import ccall unsafe "lod_decode_to_cpu"
  c_lod_decode_to_cpu
    :: Ptr Word8                       -- ^ raw asset bytes (off-heap)
    -> Word32                          -- ^ length
    -> Int32                           -- ^ target level (0=high,1=medium,2=low,3=lowest)
    -> Ptr Int32                       -- ^ out status (0=ok/1=retry/2=incompatible)
    -> IO (Ptr ())                     -- ^ engine-owned CpuMesh* (opaque) or nullPtr

-- | Worker push of ONE decoded item. Takes ownership of @mesh@ IFF this returns 1.
-- Returns 0 on cap reject (depth 512 / byte cap ~512MB, GAP4) — the worker keeps
-- the SAME ptr + re-pushes after a threadDelay. A decode-fail item (mesh==nullPtr,
-- status 1/2) MUST still be pushed EXACTLY ONCE so lodInFlightRef clears (GAP1).
foreign import ccall unsafe "lod_staging_push"
  c_lod_staging_push
    :: Ptr Word8                       -- ^ uuid (raw 16B)
    -> Ptr ()                          -- ^ CpuMesh* (opaque; nullable)
    -> Word32                          -- ^ gen (mcGeneration at dispatch)
    -> Int32                           -- ^ level
    -> Word32                          -- ^ high_count (GAP6 cross-check)
    -> Word32                          -- ^ epoch (handle promote_epoch at dispatch)
    -> Int32                           -- ^ status (worker decode status)
    -> IO Word8                        -- ^ 1=accepted (engine owns mesh) / 0=cap reject

-- | Render drain: MOVE up to @out_cap@ items from the FRONT into the caller-
-- provided array (allocaArray). Each drained @mesh@ becomes render-owned — the
-- caller MUST pass every drained item to 'c_lod_staging_apply'. Returns the count.
foreign import ccall unsafe "lod_staging_drain"
  c_lod_staging_drain :: Word32 -> Ptr LodStagedItemC -> IO Word32

-- | RENDER-THREAD apply of ONE drained item: re-resolve handle by UUID, epoch
-- gate (H1) + tier gate, lod_upload_and_swap (validates ranges vs the LIVE handle
-- = GAP6), and FREE the CpuMesh on EVERY path (H3). @out_handle@ (nullable) is set
-- to the re-resolved opaque handle (or nullPtr) so the caller can stamp cooldown on
-- every outcome (GAP3). Returns 0=swapped / 1=retry / 2=incompatible / 3=dropped.
foreign import ccall unsafe "lod_staging_apply"
  c_lod_staging_apply :: Ptr LodStagedItemC -> Ptr (Ptr MeshBuffersC) -> IO Int32

-- | TP: drop ALL queued items, @delete@ing every queued CpuMesh (GAP4). Drained-
-- but-unapplied (render-owned) meshes are untouched. Render-thread only.
foreign import ccall unsafe "lod_staging_clear"
  c_lod_staging_clear :: IO ()

-- | Queued depth (not yet drained). Telemetry / drain early-out.
foreign import ccall unsafe "lod_staging_depth"
  c_lod_staging_depth :: IO Word32

-- | Estimated heap footprint (bytes) of the queued CpuMesh objects (GATE 4
-- telemetry; <= the byte cap by construction).
foreign import ccall unsafe "lod_staging_bytes"
  c_lod_staging_bytes :: IO Word64

-- | Per-handle lifecycle epoch read (BLOCKER H1 dispatcher hook). The LOD
-- dispatcher reads this at DISPATCH for the candidate handle and carries it in
-- the job's @epoch@ field; 'c_lod_staging_apply' re-reads it on the render thread
-- and DROPS the staged swap on a mismatch (free-then-recreate-same-UUID /
-- mid-flight-promote UAF guard). Returns 0 on a nullPtr handle.
foreign import ccall unsafe "mesh_buffers_promote_epoch"
  c_mesh_buffers_promote_epoch :: Ptr MeshBuffersC -> IO Word64

-- | Tier-state values mirroring the C enum in @renderer_c_api.h@:
-- @MESH_TIER_HOT_VAL = 0@.
meshTierHotVal :: Word32
meshTierHotVal = 0

-- | @MESH_TIER_WARM_VAL = 1@.
meshTierWarmVal :: Word32
meshTierWarmVal = 1

-- | @MESH_TIER_IN_TRANSIT_VAL = 2@.
meshTierInTransitVal :: Word32
meshTierInTransitVal = 2

-- | @MESH_TIER_RELEASED_VAL = 3@.
meshTierReleasedVal :: Word32
meshTierReleasedVal = 3

-- [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's per-uuid membership flags (mesh_cache.h
-- mesh_redrive_flags_impl): uuids (16 B each), n, nFp, outFlags (n bytes), outFpN -> n, or 0xFFFFFFFF = refused.
foreign import ccall unsafe "mesh_redrive_flags"
  c_mesh_redrive_flags :: Ptr Word8 -> Word32 -> Word32 -> Ptr Word8 -> Ptr Word32 -> IO Word32
