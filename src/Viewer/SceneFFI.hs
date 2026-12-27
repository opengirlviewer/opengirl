{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | FFI bindings to the C++ SceneObjectManager (scene_object_manager.h).
-- Storable instances for CSceneObject/CTextureEntry/CVolumeParams.
-- All structs are #pragma pack(1) — offsets computed from packed layout.
module Viewer.SceneFFI
  ( -- * Types
    CSceneObject(..)
  , CSceneOrphan(..)
  , CTextureEntry(..)
  , CVolumeParams(..)
  , OutXform(..)
  , ResolveInput(..)
  , ResolvedCull(..)
  , SlimObj(..)
  , CAvatarRoot(..)
  , AvatarClosureSnapshot(..)
    -- * Size constants
  , cSceneObjectSize
  , cSceneOrphanSize
  , cTextureEntrySize
  , cVolumeParamsSize
  , slimObjSize
  , cAvatarRootSize
  , outXformSize
  , resolveInputSize
  , resolvedCullSize
  , sceneMaxTexIds
    -- * Conversion
  , sceneObjectToC
  , pokeSceneObject
  , pokeSceneObjectSpec
  , cToSceneObject
  , sceneObjectToResolveInput
    -- RESOLVE RELOCATION INC-5: the record-free input marshal (same bytes, same
    -- offsets, no intermediate 'ResolveInput').
  , pokeResolveInputFrom
  , volumeToC
  , textureEntryToC
  , cToTextureEntry
    -- * FFI operations (write)
  , sceneInsert
  , sceneRestoreCachedAttachment
  , sceneCachedAttachmentEpoch
  , sceneExpireCachedAttachment
  , sceneRemove
  , sceneRemoveBatch
  , sceneGetRemovedSinceInto
  , sceneUpdateTerse
  , sceneUpdateSound
  , sceneUpdateSoundGain
  , sceneUpdateGLTFOverride
  , sceneUpdateGLTFOverrideFactors
  , sceneClear
    -- Raw child operations: caller holds SceneRegionGuard and checks its lease.
  , childSceneInsertRaw
  , childSceneRemoveBatchRaw
  , childSceneUpdateTerseRaw
  , childSceneUpdateTEByLidRaw
  , childSceneUpdateGLTFOverrideRaw
    -- * FFI operations (read)
  , sceneGetGeneration
  , sceneGetTransformGeneration
  , sceneGetStructGeneration
  , sceneGetCount
  , sceneCameraProbe, sceneCameraProbeSetDrawDistance
  , sceneGetStoreOrphans
  , sceneGetNearbyObjects
  , sceneGetNearbyPerf
  , sceneAvatarParents
    -- * L2-R3: the palPre + spinner lanes over a persistent engine mirror
  , WorkerLanes(..)
  , sceneWorkerLanes
  , sceneWorkerLanesPerf
  , sceneWorkerLanesCensus
  , sceneSizeofAvatarRoot
  , sceneReferencedAssetUuids
  , sceneVisibleMaterialUuids
  , sceneObjectMaterialFps
  , sceneObjectTexSigs
  , withSceneObjectContentStamps
  , sceneGetObject
  , sceneGetObjectsBatch
  , sceneGetAvatars
  , sceneGetChildren
  , sceneGetAvatarClosure
  , scenePartShelterRefresh
  , scenePartShelterArm
  , scenePartShelterTick
  , scenePartShelterIsSynthetic
  , sceneGetChangesSince
  , sceneGetChangesSinceCapped
    -- * R2 (scSnap): the persistent incremental snapshot
  , CSceneSnapMeta(..)
  , cSceneSnapMetaSize
  , sceneSnapshotAdvance
  , sceneSnapshotCounters
  , sceneSizeofSnapMeta
  , scsnapCounterNames
  , sceneJournalDrainProbe
  , sceneXformDrainProbe
  , sceneFindByUUID, sceneNumberNow
  , sceneUpdateTextureIds
  , sceneUpdateFaceData
  , sceneUpdateTEByLid
    -- * Lightweight peek (for incremental scene updates)
  , peekLocalID
  , peekPCode
  , peekParentView
  , sceneWithObject
  , peekTransformUpdate
  , peekSceneObjectSlim
  , peekFaceCounts
  , peekFaceTERaw
  , peekFaceTexIdRaw
  , peekAvatarTexIds
  , sceneAvatarBakedTexIds
  , sceneAvatarBakedTexIdsBatch
    -- * READY-DEDUP rung: in-order first-occurrence DISTINCT ids at the raw peek
  , peekAvatarTexIdsDistinct
  , peekAvatarTexIdsDistinctN
  , sceneAvatarBakedTexIdsDistinct
  , sceneAvatarBakedTexIdsDistinctN
  , sceneAvatarBakedTexIdsBatchWith
    -- * C++ transform resolve (cpp-scene-graph SLICE 1+2)
  , c_scene_resolve_transforms
  , sceneResolveSizeofOutXform
  , sceneResolveSizeofResolveInput
  , sceneResolveSizeofResolvedCull
  , c_scene_resolve_get_cull
  , c_scene_resolve_set_attachment_joints
  , sceneResolveNumAttachJoints
    -- * RESOLVE RELOCATION INC-1: the engine-owned joint snapshot (palette safety)
  , c_scene_joint_snapshot_publish
  , c_scene_joint_snapshot_acquire
  , c_scene_joint_snapshot_release
  , c_scene_joint_snapshot_should_publish
  , c_scene_joint_snapshot_intent
  , sceneJointSnapshotAbi
  , jointSnapshotAbiExpected
  , jointSnapTokNone
    -- * RESOLVE RELOCATION INC-2: the caller-state resolve surface (the SHADOW)
  , c_scene_resolve_transforms_ex
  , c_scene_resolve_get_ordered_visible_ex
  , c_scene_resolve_gen_ex
  , c_scene_resolve_hud_candidates_ex   -- lane-HPFEED SDBW
  , sceneResolveExAbi
  , resolveExAbiExpected
  , resolveExBailSentinel
    -- * RESOLVE RELOCATION INC-4: the DRAW BIND (the ping-pong read-through)
  , c_scene_resolve_bind_draw_state
  , c_scene_resolve_draw_bound_state
  , c_scene_resolve_bind_stats
  , c_scene_resolve_lookup_xform_ex
  , sceneResolveBindAbi
  , resolveBindAbiExpected
    -- * Size verification
  , sceneSizeofObject
  , sceneSizeofTextureEntry
  , sceneSizeofVolumeParams
  , verifySceneSizes
  ) where

import Foreign
import Viewer.SceneRegionGuard
import Viewer.LidCollide (lidCollideNoteInsert)
import Foreign.C.Types
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Word
import Data.Int (Int8, Int32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID(..), nullUUID)
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.Animesh (soAnimeshDrawsOwn)
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..), ParentView(..))

-- ================================================================
-- Constants: packed struct sizes (must match C++)
-- ================================================================

sceneMaxFaces :: Int
sceneMaxFaces = 16

sceneMaxTexIds :: Int
sceneMaxTexIds = 45  -- covers all SL baked-texture TE indices (up to 44)

cTextureEntrySize :: Int
cTextureEntrySize = 74
-- teID(16) + colorRGBA(16) + scaleST(8) + offsetST(8) + rotation(4)
-- + bump(1) + mediaFlags(1) + glow(4) + materialID(16) = 74

cVolumeParamsSize :: Int
cVolumeParamsSize = 23
-- pathCurve(1) + profileCurve(1) + pathBegin(2) + pathEnd(2) + pathScaleXY(2)
-- + pathShearXY(2) + pathTwist(1) + pathTwistBegin(1) + pathRadiusOffset(1)
-- + pathTaperXY(2) + pathRevolutions(1) + pathSkew(1)
-- + profileBegin(2) + profileEnd(2) + profileHollow(2) = 23

cSceneObjectSize :: Int
cSceneObjectSize = 2633
-- See offset table in Storable instance below

-- | @CSceneOrphan@ is packed: child(4) + parent(4) + full UUID(16) +
-- pcode/state/hasMesh(3) + mesh UUID(16) = 43 bytes.
cSceneOrphanSize :: Int
cSceneOrphanSize = 43

-- | SlimObj (scene_object_manager.h:156-184, inside #pragma pack(1)): the ~140 B
-- resident two-tier spine (transform/identity/parent/mesh/sculpt/volume) that EXCLUDES
-- the fat 92.9% (faceData/textureIDs/renderMaterial/gltf/sound). Byte-exact layout
-- (139 B), field names identical to CSceneObject:
--   localId(4)@0 fullId(16)@4 pcode@20 state@21 parentId(4)@22
--   pos(12)@26 rot(16)@38 scale(12)@54 angVel(12)@66 volume(23)@78
--   faceCount@101 texIdCount@102 hasMeshID@103 meshID(16)@104
--   isSculpt@120 hasSculptID@121 sculptID(16)@122 sculptType@138  => total 139
slimObjSize :: Int
slimObjSize = 139

-- | OutXform (scene_resolve.h): localId(4) + mm[16](64) + wc[3](12) + wr(4) = 84
-- bytes, #pragma pack(1). The Haskell verifySceneSizes asserts the C++
-- scene_resolve_sizeof_outxform() returns this.
outXformSize :: Int
outXformSize = 84

-- | ResolveInput (scene_resolve.h): the COMPACT per-object marshal input.
-- localId(4) + parentId(4) + pcode(1) + state(1) + fullId(16) + posXYZ(12)
-- + rotXYZW(16) + scaleXYZ(12) + angVelXYZ(12) + petDraw(1) = 79 bytes,
-- #pragma pack(1). Marshaling ResolveInput (79 B) instead of CSceneObject
-- (2633 B) is ~33× less copy per object; same source data → bit-perfect
-- resolve oracle stays GREEN. (78 -> 79 B: PETS PLACEMENT petDraw, 11-05.)
resolveInputSize :: Int
resolveInputSize = 79

-- | ResolvedCull (scene_resolve.h): the per-object CULL input snapshot stashed
-- inside the resolve emit loop (engine-owned-draw brick #2 SLICE 1).
-- localId(4) + parentId(4) + pcode(1) + _pad(3) + wc[3](12) + wr(4) = 28 bytes,
-- #pragma pack(1). verifySceneSizes asserts scene_resolve_sizeof_resolvedcull()
-- returns this. Nothing consumes the snapshot yet (zero behavior change).
resolvedCullSize :: Int
resolvedCullSize = 28

-- ================================================================
-- CTextureEntry
-- ================================================================

data CTextureEntry = CTextureEntry
  { cteID        :: !BS.ByteString  -- 16 bytes
  , cteColorR    :: !Float
  , cteColorG    :: !Float
  , cteColorB    :: !Float
  , cteColorA    :: !Float
  , cteScaleS    :: !Float
  , cteScaleT    :: !Float
  , cteOffsetS   :: !Float
  , cteOffsetT   :: !Float
  , cteRotation  :: !Float
  , cteBump      :: !Word8
  , cteMediaFlags :: !Word8
  , cteGlow      :: !Float
  , cteMaterialID :: !BS.ByteString  -- 16 bytes
  } deriving (Show)

instance Storable CTextureEntry where
  sizeOf    _ = cTextureEntrySize
  alignment _ = 1
  peek ptr = do
    tid <- BS.packCStringLen (castPtr ptr, 16)
    cr  <- peekByteOff ptr 16 :: IO Float
    cg  <- peekByteOff ptr 20 :: IO Float
    cb  <- peekByteOff ptr 24 :: IO Float
    ca  <- peekByteOff ptr 28 :: IO Float
    ss  <- peekByteOff ptr 32 :: IO Float
    st  <- peekByteOff ptr 36 :: IO Float
    os  <- peekByteOff ptr 40 :: IO Float
    ot  <- peekByteOff ptr 44 :: IO Float
    rot <- peekByteOff ptr 48 :: IO Float
    bmp <- peekByteOff ptr 52 :: IO Word8
    mf  <- peekByteOff ptr 53 :: IO Word8
    glw <- peekByteOff ptr 54 :: IO Float
    mid <- BS.packCStringLen (castPtr (plusPtr ptr 58), 16)
    return $! CTextureEntry tid cr cg cb ca ss st os ot rot bmp mf glw mid

  poke ptr (CTextureEntry tid cr cg cb ca ss st os ot rot bmp mf glw mid) = do
    pokeUUID ptr 0 tid
    pokeByteOff ptr 16 cr
    pokeByteOff ptr 20 cg
    pokeByteOff ptr 24 cb
    pokeByteOff ptr 28 ca
    pokeByteOff ptr 32 ss
    pokeByteOff ptr 36 st
    pokeByteOff ptr 40 os
    pokeByteOff ptr 44 ot
    pokeByteOff ptr 48 rot
    pokeByteOff ptr 52 bmp
    pokeByteOff ptr 53 mf
    pokeByteOff ptr 54 glw
    pokeUUID ptr 58 mid

-- ================================================================
-- CVolumeParams
-- ================================================================

data CVolumeParams = CVolumeParams
  { cvpPathCurve       :: !Word8
  , cvpProfileCurve    :: !Word8
  , cvpPathBegin       :: !Word16
  , cvpPathEnd         :: !Word16
  , cvpPathScaleX      :: !Word8
  , cvpPathScaleY      :: !Word8
  , cvpPathShearX      :: !Int8
  , cvpPathShearY      :: !Int8
  , cvpPathTwist       :: !Int8
  , cvpPathTwistBegin  :: !Int8
  , cvpPathRadiusOffset :: !Int8
  , cvpPathTaperX      :: !Int8
  , cvpPathTaperY      :: !Int8
  , cvpPathRevolutions :: !Word8
  , cvpPathSkew        :: !Int8
  , cvpProfileBegin    :: !Word16
  , cvpProfileEnd      :: !Word16
  , cvpProfileHollow   :: !Word16
  } deriving (Show)

instance Storable CVolumeParams where
  sizeOf    _ = cVolumeParamsSize
  alignment _ = 1
  peek ptr = CVolumeParams
    <$> peekByteOff ptr 0  -- pathCurve
    <*> peekByteOff ptr 1  -- profileCurve
    <*> peekByteOff ptr 2  -- pathBegin
    <*> peekByteOff ptr 4  -- pathEnd
    <*> peekByteOff ptr 6  -- pathScaleX
    <*> peekByteOff ptr 7  -- pathScaleY
    <*> peekByteOff ptr 8  -- pathShearX
    <*> peekByteOff ptr 9  -- pathShearY
    <*> peekByteOff ptr 10 -- pathTwist
    <*> peekByteOff ptr 11 -- pathTwistBegin
    <*> peekByteOff ptr 12 -- pathRadiusOffset
    <*> peekByteOff ptr 13 -- pathTaperX
    <*> peekByteOff ptr 14 -- pathTaperY
    <*> peekByteOff ptr 15 -- pathRevolutions
    <*> peekByteOff ptr 16 -- pathSkew
    <*> peekByteOff ptr 17 -- profileBegin
    <*> peekByteOff ptr 19 -- profileEnd
    <*> peekByteOff ptr 21 -- profileHollow

  poke ptr (CVolumeParams pc prc pb pe psx psy pshx pshy pt ptb pro ptx pty prev psk prb pre prh) = do
    pokeByteOff ptr 0  pc
    pokeByteOff ptr 1  prc
    pokeByteOff ptr 2  pb
    pokeByteOff ptr 4  pe
    pokeByteOff ptr 6  psx
    pokeByteOff ptr 7  psy
    pokeByteOff ptr 8  pshx
    pokeByteOff ptr 9  pshy
    pokeByteOff ptr 10 pt
    pokeByteOff ptr 11 ptb
    pokeByteOff ptr 12 pro
    pokeByteOff ptr 13 ptx
    pokeByteOff ptr 14 pty
    pokeByteOff ptr 15 prev
    pokeByteOff ptr 16 psk
    pokeByteOff ptr 17 prb
    pokeByteOff ptr 19 pre
    pokeByteOff ptr 21 prh

-- ================================================================
-- OutXform — packed 84-byte resolved transform (scene_resolve.h)
-- ================================================================
--
-- One row written by scene_resolve_transforms. mm is COLUMN-MAJOR (the C++
-- buildModelMatrix layout); the caller un-transposes to a row-major M44 via
-- Camera.columnMajorToM44. wc = engine-space world center, wr = world radius.
--
-- Offsets (pack(1)):
--   0:   localId  (4)
--   4:   mm[16]   (64)  column-major float[16]
--   68:  wc[3]    (12)
--   80:  wr       (4)
--   Total: 84

data OutXform = OutXform
  { oxLocalId :: !Word32
  , oxMM      :: ![Float]   -- 16 floats, column-major
  , oxWcX     :: !Float
  , oxWcY     :: !Float
  , oxWcZ     :: !Float
  , oxWr      :: !Float
  } deriving (Show)

instance Storable OutXform where
  sizeOf    _ = outXformSize
  alignment _ = 1
  peek ptr = do
    lid <- peekByteOff ptr 0 :: IO Word32
    -- mm[16] column-major at offset 4
    mm  <- mapM (\i -> peekByteOff ptr (4 + i * 4) :: IO Float) [0..15]
    wcx <- peekByteOff ptr 68 :: IO Float
    wcy <- peekByteOff ptr 72 :: IO Float
    wcz <- peekByteOff ptr 76 :: IO Float
    wr  <- peekByteOff ptr 80 :: IO Float
    return $! OutXform lid mm wcx wcy wcz wr
  poke ptr (OutXform lid mm wcx wcy wcz wr) = do
    pokeByteOff ptr 0 lid
    mapM_ (\(i, f) -> pokeByteOff ptr (4 + i * 4) f) (zip [0..] (take 16 mm))
    pokeByteOff ptr 68 wcx
    pokeByteOff ptr 72 wcy
    pokeByteOff ptr 76 wcz
    pokeByteOff ptr 80 wr

-- ================================================================
-- ResolveInput — packed 79-byte compact resolve marshal (scene_resolve.h)
-- ================================================================
--
-- ONLY the fields scene_resolve_transforms reads, in the C++ ResolveInput order.
-- Offsets (pack(1)):
--   0:  localId   (4)
--   4:  parentId  (4)
--   8:  pcode     (1)
--   9:  state     (1)
--   10: fullId    (16)
--   26: posX/Y/Z  (12)
--   38: rotX/Y/Z/W(16)
--   54: scaleX/Y/Z(12)
--   66: angVelX/Y/Z (12)
--   78: petDraw   (1)   PETS PLACEMENT: 'resolveInputPetDraw'
--   Total: 79

data ResolveInput = ResolveInput
  { riLocalId  :: !Word32
  , riParentId :: !Word32
  , riPCode    :: !Word8
  , riState    :: !Word8
  , riFullId   :: !BS.ByteString  -- 16 bytes
  , riPosX, riPosY, riPosZ :: !Float
  , riRotX, riRotY, riRotZ, riRotW :: !Float
  , riScaleX, riScaleY, riScaleZ :: !Float
  , riAngVelX, riAngVelY, riAngVelZ :: !Float
  , riPetDraw  :: !Word8
  } deriving (Show)

instance Storable ResolveInput where
  sizeOf    _ = resolveInputSize
  alignment _ = 1
  peek ptr = do
    lid <- peekByteOff ptr 0  :: IO Word32
    pid <- peekByteOff ptr 4  :: IO Word32
    pc  <- peekByteOff ptr 8  :: IO Word8
    st  <- peekByteOff ptr 9  :: IO Word8
    fid <- BS.packCStringLen (castPtr (plusPtr ptr 10), 16)
    px  <- peekByteOff ptr 26 :: IO Float
    py  <- peekByteOff ptr 30 :: IO Float
    pz  <- peekByteOff ptr 34 :: IO Float
    rx  <- peekByteOff ptr 38 :: IO Float
    ry  <- peekByteOff ptr 42 :: IO Float
    rz  <- peekByteOff ptr 46 :: IO Float
    rw  <- peekByteOff ptr 50 :: IO Float
    sx  <- peekByteOff ptr 54 :: IO Float
    sy  <- peekByteOff ptr 58 :: IO Float
    sz  <- peekByteOff ptr 62 :: IO Float
    avx <- peekByteOff ptr 66 :: IO Float
    avy <- peekByteOff ptr 70 :: IO Float
    avz <- peekByteOff ptr 74 :: IO Float
    pd  <- peekByteOff ptr 78 :: IO Word8
    return $! ResolveInput lid pid pc st fid px py pz rx ry rz rw sx sy sz avx avy avz pd
  poke ptr (ResolveInput lid pid pc st fid px py pz rx ry rz rw sx sy sz avx avy avz pd) = do
    pokeByteOff ptr 0  lid
    pokeByteOff ptr 4  pid
    pokeByteOff ptr 8  pc
    pokeByteOff ptr 9  st
    pokeUUID ptr 10 fid
    pokeByteOff ptr 26 px
    pokeByteOff ptr 30 py
    pokeByteOff ptr 34 pz
    pokeByteOff ptr 38 rx
    pokeByteOff ptr 42 ry
    pokeByteOff ptr 46 rz
    pokeByteOff ptr 50 rw
    pokeByteOff ptr 54 sx
    pokeByteOff ptr 58 sy
    pokeByteOff ptr 62 sz
    pokeByteOff ptr 66 avx
    pokeByteOff ptr 70 avy
    pokeByteOff ptr 74 avz
    pokeByteOff ptr 78 pd

-- ================================================================
-- ResolvedCull — packed 28-byte per-object cull-input snapshot (scene_resolve.h)
-- ================================================================
--
-- One row stashed by scene_resolve_transforms for EACH emitted OutXform (engine-
-- owned-draw brick #2 SLICE 1). Read back via scene_resolve_get_cull for the
-- EPS=0 field oracle; nothing in the draw path consumes it yet.
--
-- Offsets (pack(1)):
--   0:   localId  (4)
--   4:   parentId (4)
--   8:   pcode    (1)
--   9:   _pad     (3)
--   12:  wc[3]    (12)
--   24:  wr       (4)
--   Total: 28

data ResolvedCull = ResolvedCull
  { rcLocalId  :: !Word32
  , rcParentId :: !Word32
  , rcPCode    :: !Word8
  , rcWcX      :: !Float
  , rcWcY      :: !Float
  , rcWcZ      :: !Float
  , rcWr       :: !Float
  } deriving (Show)

instance Storable ResolvedCull where
  sizeOf    _ = resolvedCullSize
  alignment _ = 1
  peek ptr = do
    lid <- peekByteOff ptr 0  :: IO Word32
    pid <- peekByteOff ptr 4  :: IO Word32
    pc  <- peekByteOff ptr 8  :: IO Word8
    wcx <- peekByteOff ptr 12 :: IO Float
    wcy <- peekByteOff ptr 16 :: IO Float
    wcz <- peekByteOff ptr 20 :: IO Float
    wr  <- peekByteOff ptr 24 :: IO Float
    return $! ResolvedCull lid pid pc wcx wcy wcz wr
  poke ptr (ResolvedCull lid pid pc wcx wcy wcz wr) = do
    pokeByteOff ptr 0  lid
    pokeByteOff ptr 4  pid
    pokeByteOff ptr 8  pc
    pokeByteOff ptr 9  (0 :: Word8)
    pokeByteOff ptr 10 (0 :: Word8)
    pokeByteOff ptr 11 (0 :: Word8)
    pokeByteOff ptr 12 wcx
    pokeByteOff ptr 16 wcy
    pokeByteOff ptr 20 wcz
    pokeByteOff ptr 24 wr

-- ================================================================
-- CSceneObject — packed layout, total 2633 bytes
-- ================================================================
--
-- Offset table (all pack(1), no padding):
--   0:    localId       (4)
--   4:    fullId        (16)
--   20:   pcode         (1)
--   21:   material      (1)
--   22:   clickAction   (1)
--   23:   state         (1)
--   24:   parentId      (4)
--   28:   updateFlags   (4)
--   32:   posX..posZ    (12)
--   44:   rotX..rotW    (16)
--   60:   scaleX..Z     (12)
--   72:   velX..Z       (12)
--   84:   angVelX..Z    (12)
--   96:   volume        (23)
--   119:  faceCount     (1)
--   120:  texIdCount    (1)
--   121:  textureIDs    (720)  = 45 * 16
--   841:  faceData      (1184) = 16 * 74
--   2025: hasMeshID     (1)
--   2026: meshID        (16)
--   2042: isSculpt      (1)
--   2043: hasSculptID   (1)
--   2044: sculptID      (16)
--   2060: sculptType    (1)
--   2061: rmCount       (1)
--   2062: rmFaces       (16)
--   2078: rmUUIDs       (256) = 16 * 16
--   2334: gltfCount     (1)
--   2335: gltfFaces     (16)
--   2351: gltfUUIDs     (256) = 16 * 16
--   2607: hasSoundUUID  (1)
--   2608: soundUUID     (16)
--   2624: soundGain     (4)
--   2628: soundFlags    (1)
--   2629: soundRadius   (4)
--   Total: 2633

data CSceneObject = CSceneObject
  { csoLocalId     :: !Word32
  , csoFullId      :: !BS.ByteString  -- 16 bytes
  , csoPCode       :: !Word8
  , csoMaterial    :: !Word8
  , csoClickAction :: !Word8
  , csoState       :: !Word8
  , csoParentId    :: !Word32
  , csoUpdateFlags :: !Word32
  , csoPosX, csoPosY, csoPosZ :: !Float
  , csoRotX, csoRotY, csoRotZ, csoRotW :: !Float
  , csoScaleX, csoScaleY, csoScaleZ :: !Float
  , csoVelX, csoVelY, csoVelZ :: !Float
  , csoAngVelX, csoAngVelY, csoAngVelZ :: !Float
  , csoVolume      :: !CVolumeParams
  , csoFaceCount   :: !Word8
  , csoTexIdCount  :: !Word8
  , csoTextureIDs  :: ![BS.ByteString]   -- up to 45 UUIDs (covers baked TE indices)
  , csoFaceData    :: ![CTextureEntry]   -- up to 16
  , csoHasMeshID   :: !Word8
  , csoMeshID      :: !BS.ByteString
  , csoIsSculpt    :: !Word8
  , csoHasSculptID :: !Word8
  , csoSculptID    :: !BS.ByteString
  , csoSculptType  :: !Word8
  , csoRenderMaterialCount :: !Word8
  , csoRenderMaterialFaces :: ![Word8]
  , csoRenderMaterialUUIDs :: ![BS.ByteString]
  , csoGltfOverrideCount :: !Word8
  , csoGltfOverrideFaces :: ![Word8]
  , csoGltfOverrideUUIDs :: ![BS.ByteString]
  , csoHasSoundUUID :: !Word8
  , csoSoundUUID   :: !BS.ByteString
  , csoSoundGain   :: !Float
  , csoSoundFlags  :: !Word8
  , csoSoundRadius :: !Float
  } deriving (Show)

-- | Identity-rich sample from the authoritative C++ store orphan census.
-- The missing parent LID can be joined directly to a named CHILDPROBE avatar;
-- child/full/mesh identity keeps intermediate-ancestor cases attributable.
data CSceneOrphan = CSceneOrphan
  { csoOrphanChildId        :: !Word32
  , csoOrphanMissingParentId :: !Word32
  , csoOrphanFullId         :: !BS.ByteString
  , csoOrphanPCode          :: !Word8
  , csoOrphanState          :: !Word8
  , csoOrphanHasMeshID      :: !Word8
  , csoOrphanMeshID         :: !BS.ByteString
  } deriving (Show)

instance Storable CSceneOrphan where
  sizeOf    _ = cSceneOrphanSize
  alignment _ = 1
  peek ptr = CSceneOrphan
    <$> peekByteOff ptr 0
    <*> peekByteOff ptr 4
    <*> BS.packCStringLen (castPtr (plusPtr ptr 8), 16)
    <*> peekByteOff ptr 24
    <*> peekByteOff ptr 25
    <*> peekByteOff ptr 26
    <*> BS.packCStringLen (castPtr (plusPtr ptr 27), 16)
  poke ptr (CSceneOrphan child parent fid pc st hasMesh mid) = do
    pokeByteOff ptr 0 child
    pokeByteOff ptr 4 parent
    BSU.unsafeUseAsCStringLen fid $ \(src, n) ->
      copyBytes (plusPtr ptr 8) (castPtr src) (min 16 n)
    pokeByteOff ptr 24 pc
    pokeByteOff ptr 25 st
    pokeByteOff ptr 26 hasMesh
    BSU.unsafeUseAsCStringLen mid $ \(src, n) ->
      copyBytes (plusPtr ptr 27) (castPtr src) (min 16 n)

instance Storable CSceneObject where
  sizeOf    _ = cSceneObjectSize
  alignment _ = 1

  peek ptr = do
    lid  <- peekByteOff ptr 0   :: IO Word32
    fid  <- BS.packCStringLen (castPtr (plusPtr ptr 4), 16)
    pc   <- peekByteOff ptr 20  :: IO Word8
    mat  <- peekByteOff ptr 21  :: IO Word8
    ca   <- peekByteOff ptr 22  :: IO Word8
    st   <- peekByteOff ptr 23  :: IO Word8
    pid  <- peekByteOff ptr 24  :: IO Word32
    uf   <- peekByteOff ptr 28  :: IO Word32
    px   <- peekByteOff ptr 32  :: IO Float
    py   <- peekByteOff ptr 36  :: IO Float
    pz   <- peekByteOff ptr 40  :: IO Float
    rx   <- peekByteOff ptr 44  :: IO Float
    ry   <- peekByteOff ptr 48  :: IO Float
    rz   <- peekByteOff ptr 52  :: IO Float
    rw   <- peekByteOff ptr 56  :: IO Float
    sx   <- peekByteOff ptr 60  :: IO Float
    sy   <- peekByteOff ptr 64  :: IO Float
    sz   <- peekByteOff ptr 68  :: IO Float
    vx   <- peekByteOff ptr 72  :: IO Float
    vy   <- peekByteOff ptr 76  :: IO Float
    vz   <- peekByteOff ptr 80  :: IO Float
    avx  <- peekByteOff ptr 84  :: IO Float
    avy  <- peekByteOff ptr 88  :: IO Float
    avz  <- peekByteOff ptr 92  :: IO Float
    vol  <- peek (castPtr (plusPtr ptr 96) :: Ptr CVolumeParams)
    fc   <- peekByteOff ptr 119 :: IO Word8
    tic  <- peekByteOff ptr 120 :: IO Word8
    let nTexIds = min (fromIntegral tic) sceneMaxTexIds
    let nFaces  = min (fromIntegral fc) sceneMaxFaces
    tids <- mapM (\i -> BS.packCStringLen (castPtr (plusPtr ptr (121 + i * 16)), 16)) [0..nTexIds-1]
    fds  <- mapM (\i -> peek (castPtr (plusPtr ptr (841 + i * cTextureEntrySize)) :: Ptr CTextureEntry)) [0..nFaces-1]
    hmid <- peekByteOff ptr 2025 :: IO Word8
    mid  <- BS.packCStringLen (castPtr (plusPtr ptr 2026), 16)
    isc  <- peekByteOff ptr 2042 :: IO Word8
    hsid <- peekByteOff ptr 2043 :: IO Word8
    sid  <- BS.packCStringLen (castPtr (plusPtr ptr 2044), 16)
    scty <- peekByteOff ptr 2060 :: IO Word8
    rmc  <- peekByteOff ptr 2061 :: IO Word8
    let nRM = min (fromIntegral rmc) sceneMaxFaces
    rmf  <- mapM (\i -> peekByteOff ptr (2062 + i) :: IO Word8) [0..nRM-1]
    rmu  <- mapM (\i -> BS.packCStringLen (castPtr (plusPtr ptr (2078 + i * 16)), 16)) [0..nRM-1]
    gc   <- peekByteOff ptr 2334 :: IO Word8
    let nGL = min (fromIntegral gc) sceneMaxFaces
    glf  <- mapM (\i -> peekByteOff ptr (2335 + i) :: IO Word8) [0..nGL-1]
    glu  <- mapM (\i -> BS.packCStringLen (castPtr (plusPtr ptr (2351 + i * 16)), 16)) [0..nGL-1]
    hsu  <- peekByteOff ptr 2607 :: IO Word8
    su   <- BS.packCStringLen (castPtr (plusPtr ptr 2608), 16)
    sg   <- peekByteOff ptr 2624 :: IO Float
    sf   <- peekByteOff ptr 2628 :: IO Word8
    sr   <- peekByteOff ptr 2629 :: IO Float
    return $! CSceneObject lid fid pc mat ca st pid uf
      px py pz rx ry rz rw sx sy sz vx vy vz avx avy avz
      vol fc tic tids fds hmid mid isc hsid sid scty
      rmc rmf rmu gc glf glu hsu su sg sf sr

  poke ptr (CSceneObject lid fid pc mat ca st pid uf
            px py pz rx ry rz rw sx sy sz vx vy vz avx avy avz
            vol fc tic tids fds hmid mid isc hsid sid scty
            rmc rmf rmu gc glf glu hsu su sg sf sr) = do
    -- Zero the buffer first (safe default for unused array slots)
    fillBytes (castPtr ptr) 0 cSceneObjectSize
    pokeByteOff ptr 0  lid
    pokeUUID ptr 4 fid
    pokeByteOff ptr 20 pc
    pokeByteOff ptr 21 mat
    pokeByteOff ptr 22 ca
    pokeByteOff ptr 23 st
    pokeByteOff ptr 24 pid
    pokeByteOff ptr 28 uf
    pokeByteOff ptr 32 px
    pokeByteOff ptr 36 py
    pokeByteOff ptr 40 pz
    pokeByteOff ptr 44 rx
    pokeByteOff ptr 48 ry
    pokeByteOff ptr 52 rz
    pokeByteOff ptr 56 rw
    pokeByteOff ptr 60 sx
    pokeByteOff ptr 64 sy
    pokeByteOff ptr 68 sz
    pokeByteOff ptr 72 vx
    pokeByteOff ptr 76 vy
    pokeByteOff ptr 80 vz
    pokeByteOff ptr 84 avx
    pokeByteOff ptr 88 avy
    pokeByteOff ptr 92 avz
    poke (castPtr (plusPtr ptr 96) :: Ptr CVolumeParams) vol
    pokeByteOff ptr 119 fc
    pokeByteOff ptr 120 tic
    let nTexIds = min (length tids) sceneMaxTexIds
    mapM_ (\(i, tid) -> pokeUUID ptr (121 + i * 16) tid) (zip [0..] (take nTexIds tids))
    let nFaces = min (length fds) sceneMaxFaces
    mapM_ (\(i, fd) -> poke (castPtr (plusPtr ptr (841 + i * cTextureEntrySize)) :: Ptr CTextureEntry) fd) (zip [0..] (take nFaces fds))
    pokeByteOff ptr 2025 hmid
    pokeUUID ptr 2026 mid
    pokeByteOff ptr 2042 isc
    pokeByteOff ptr 2043 hsid
    pokeUUID ptr 2044 sid
    pokeByteOff ptr 2060 scty
    pokeByteOff ptr 2061 rmc
    let nRM = min (length rmf) sceneMaxFaces
    mapM_ (\(i, f) -> pokeByteOff ptr (2062 + i) f) (zip [0..] (take nRM rmf))
    mapM_ (\(i, u) -> pokeUUID ptr (2078 + i * 16) u) (zip [0..] (take nRM rmu))
    pokeByteOff ptr 2334 gc
    let nGL = min (length glf) sceneMaxFaces
    mapM_ (\(i, f) -> pokeByteOff ptr (2335 + i) f) (zip [0..] (take nGL glf))
    mapM_ (\(i, u) -> pokeUUID ptr (2351 + i * 16) u) (zip [0..] (take nGL glu))
    pokeByteOff ptr 2607 hsu
    pokeUUID ptr 2608 su
    pokeByteOff ptr 2624 sg
    pokeByteOff ptr 2628 sf
    pokeByteOff ptr 2629 sr

-- ================================================================
-- SlimObj — the ~140 B two-tier resident spine (scene_object_manager.h:156-184).
-- Step-1 / A1 S0: the Haskell mirror of the engine's already-production SlimObj tier
-- (draw_builder OPENGIRL_SNAPSLIM default-ON). Field names/order identical to
-- CSceneObject's spine so consumers template over both; excludes the fat 92.9%.
-- ================================================================

data SlimObj = SlimObj
  { slLocalId   :: !Word32
  , slFullId    :: !BS.ByteString  -- 16 bytes
  , slPCode     :: !Word8
  , slState     :: !Word8
  , slParentId  :: !Word32
  , slPosX, slPosY, slPosZ :: !Float
  , slRotX, slRotY, slRotZ, slRotW :: !Float
  , slScaleX, slScaleY, slScaleZ :: !Float
  , slAngVelX, slAngVelY, slAngVelZ :: !Float
  , slVolume    :: !CVolumeParams
  , slFaceCount :: !Word8
  , slTexIdCount :: !Word8
  , slHasMeshID :: !Word8
  , slMeshID    :: !BS.ByteString  -- 16 bytes
  , slIsSculpt  :: !Word8
  , slHasSculptID :: !Word8
  , slSculptID  :: !BS.ByteString  -- 16 bytes
  , slSculptType :: !Word8
  } deriving (Show)

instance Storable SlimObj where
  sizeOf    _ = slimObjSize
  alignment _ = 1
  peek ptr = do
    lid  <- peekByteOff ptr 0   :: IO Word32
    fid  <- BS.packCStringLen (castPtr (plusPtr ptr 4), 16)
    pc   <- peekByteOff ptr 20  :: IO Word8
    st   <- peekByteOff ptr 21  :: IO Word8
    pid  <- peekByteOff ptr 22  :: IO Word32
    px   <- peekByteOff ptr 26  :: IO Float
    py   <- peekByteOff ptr 30  :: IO Float
    pz   <- peekByteOff ptr 34  :: IO Float
    rx   <- peekByteOff ptr 38  :: IO Float
    ry   <- peekByteOff ptr 42  :: IO Float
    rz   <- peekByteOff ptr 46  :: IO Float
    rw   <- peekByteOff ptr 50  :: IO Float
    sx   <- peekByteOff ptr 54  :: IO Float
    sy   <- peekByteOff ptr 58  :: IO Float
    sz   <- peekByteOff ptr 62  :: IO Float
    avx  <- peekByteOff ptr 66  :: IO Float
    avy  <- peekByteOff ptr 70  :: IO Float
    avz  <- peekByteOff ptr 74  :: IO Float
    vol  <- peek (castPtr (plusPtr ptr 78) :: Ptr CVolumeParams)
    fc   <- peekByteOff ptr 101 :: IO Word8
    tic  <- peekByteOff ptr 102 :: IO Word8
    hmid <- peekByteOff ptr 103 :: IO Word8
    mid  <- BS.packCStringLen (castPtr (plusPtr ptr 104), 16)
    isc  <- peekByteOff ptr 120 :: IO Word8
    hsid <- peekByteOff ptr 121 :: IO Word8
    sid  <- BS.packCStringLen (castPtr (plusPtr ptr 122), 16)
    scty <- peekByteOff ptr 138 :: IO Word8
    return $! SlimObj lid fid pc st pid
      px py pz rx ry rz rw sx sy sz avx avy avz
      vol fc tic hmid mid isc hsid sid scty

  poke ptr (SlimObj lid fid pc st pid
            px py pz rx ry rz rw sx sy sz avx avy avz
            vol fc tic hmid mid isc hsid sid scty) = do
    fillBytes (castPtr ptr) 0 slimObjSize
    pokeByteOff ptr 0 lid
    pokeUUID ptr 4 fid
    pokeByteOff ptr 20 pc
    pokeByteOff ptr 21 st
    pokeByteOff ptr 22 pid
    pokeByteOff ptr 26 px
    pokeByteOff ptr 30 py
    pokeByteOff ptr 34 pz
    pokeByteOff ptr 38 rx
    pokeByteOff ptr 42 ry
    pokeByteOff ptr 46 rz
    pokeByteOff ptr 50 rw
    pokeByteOff ptr 54 sx
    pokeByteOff ptr 58 sy
    pokeByteOff ptr 62 sz
    pokeByteOff ptr 66 avx
    pokeByteOff ptr 70 avy
    pokeByteOff ptr 74 avz
    poke (castPtr (plusPtr ptr 78) :: Ptr CVolumeParams) vol
    pokeByteOff ptr 101 fc
    pokeByteOff ptr 102 tic
    pokeByteOff ptr 103 hmid
    pokeUUID ptr 104 mid
    pokeByteOff ptr 120 isc
    pokeByteOff ptr 121 hsid
    pokeUUID ptr 122 sid
    pokeByteOff ptr 138 scty

-- ================================================================
-- UUID helpers
-- ================================================================

-- | Poke 16 bytes of a LLUUID ByteString into ptr at offset.
-- If the ByteString is shorter than 16 bytes, pads with zeros.
{-# INLINE pokeUUID #-}
pokeUUID :: Ptr a -> Int -> BS.ByteString -> IO ()
pokeUUID ptr off bs = do
  let dest = plusPtr ptr off
      len = BS.length bs
  if len >= 16
    then BSU.unsafeUseAsCStringLen bs $ \(src, _) ->
           copyBytes (castPtr dest) src 16
    else do
      fillBytes (castPtr dest) 0 16
      when (len > 0) $
        BSU.unsafeUseAsCStringLen bs $ \(src, _) ->
          copyBytes (castPtr dest) src len

-- | Peek 16 bytes from ptr at offset as a strict ByteString.
{-# INLINE peekUUID #-}
peekUUID :: Ptr a -> Int -> IO BS.ByteString
peekUUID ptr off = BS.packCStringLen (castPtr (plusPtr ptr off), 16)

-- ================================================================
-- CAvatarRoot — S2 (off-heap arc): batch avatar-root parent walk result
-- (scene_object_manager.h, pack(1), 49 B). status: 0 = lid not in the C store,
-- 1 = no avatar ancestor (findAvatarParent Nothing), 2 = found (root fields
-- valid). pos/rot are the root's RAW server fields — renderZ and the
-- self-avatar predicted-pose override stay Haskell-side.
-- ================================================================

cAvatarRootSize :: Int
cAvatarRootSize = 49
-- status(1)@0 rootLid(4)@1 rootFullId(16)@5 pos(12)@21 rot(16)@33 = 49

data CAvatarRoot = CAvatarRoot
  { carStatus     :: !Word8
  , carRootLid    :: !Word32
  , carRootFullId :: !BS.ByteString  -- 16 bytes
  , carPosX, carPosY, carPosZ :: !Float
  , carRotX, carRotY, carRotZ, carRotW :: !Float
  } deriving (Show)

instance Storable CAvatarRoot where
  sizeOf    _ = cAvatarRootSize
  alignment _ = 1
  peek ptr = do
    st  <- peekByteOff ptr 0  :: IO Word8
    rl  <- peekByteOff ptr 1  :: IO Word32
    rf  <- peekUUID ptr 5
    px  <- peekByteOff ptr 21 :: IO Float
    py  <- peekByteOff ptr 25 :: IO Float
    pz  <- peekByteOff ptr 29 :: IO Float
    rx  <- peekByteOff ptr 33 :: IO Float
    ry  <- peekByteOff ptr 37 :: IO Float
    rz  <- peekByteOff ptr 41 :: IO Float
    rw  <- peekByteOff ptr 45 :: IO Float
    return $! CAvatarRoot st rl rf px py pz rx ry rz rw
  poke ptr (CAvatarRoot st rl rf px py pz rx ry rz rw) = do
    fillBytes (castPtr ptr) 0 cAvatarRootSize
    pokeByteOff ptr 0 st
    pokeByteOff ptr 1 rl
    pokeUUID ptr 5 rf
    pokeByteOff ptr 21 px
    pokeByteOff ptr 25 py
    pokeByteOff ptr 29 pz
    pokeByteOff ptr 33 rx
    pokeByteOff ptr 37 ry
    pokeByteOff ptr 41 rz
    pokeByteOff ptr 45 rw

foreign import ccall unsafe "scene_avatar_parents"
  c_scene_avatar_parents :: Ptr Word32 -> Word32 -> Ptr CAvatarRoot
                         -> Ptr Word64 -> IO Word64

foreign import ccall unsafe "scene_sizeof_avatar_root"
  c_scene_sizeof_avatar_root :: IO Word32

-- | Engine-side sizeof(CAvatarRoot) — startup layout insurance (RISK-6 class).
{-# INLINE sceneSizeofAvatarRoot #-}
sceneSizeofAvatarRoot :: IO Int
sceneSizeofAvatarRoot = fromIntegral <$> c_scene_sizeof_avatar_root

-- | Batch avatar-root walk over the given lids (ONE engine shared_lock for the
-- whole batch). Returns (generation, transformGen, roots) — roots 1:1 with the
-- input lids. Gate structure compares on generation equality with the
-- objectsRaw build tag; gate pos/rot compares additionally on transformGen
-- (terse moves bump only transformGen).
{-# INLINE sceneAvatarParents #-}
sceneAvatarParents :: [Word32] -> IO (Word64, Word64, [CAvatarRoot])
sceneAvatarParents [] = pure (0, 0, [])
sceneAvatarParents lids = do
  let n = length lids
  withArray lids $ \lidPtr ->
    allocaArray n $ \outPtr ->
      alloca $ \tgPtr -> do
        g  <- c_scene_avatar_parents lidPtr (fromIntegral n) outPtr tgPtr
        tg <- peek tgPtr
        rs <- peekArray n outPtr
        pure (g, tg, rs)

-- ================================================================
-- L2-R3 (2026-08-06): the SDB worker's palPre + spinner lanes over a
-- PERSISTENT engine-side mirror. See scene_object_manager.h for the mirror
-- key, the descendant-closure argument that licenses the down-BFS, and the
-- rail (no scene lock across job_parallel_for).
--
-- WHAT R2 SENT AND R3 DOES NOT: nbLids[16440] + nbAngNz[16440] + selfFullId,
-- every bundle, to relocate 0.21 ms of compute. R2 measured transport at ~17x
-- the compute it enabled. R3 sends the angVel-NONZERO lids only (~800), which
-- the caller already has materialised as `angPatch`'s keyset.
-- ================================================================

foreign import ccall unsafe "scene_worker_lanes"
  c_scene_worker_lanes :: Ptr Word32 -> Word32          -- rootLids, nRoots
                       -> Ptr Word32 -> Word32          -- visLids, nVis
                       -> Ptr Word32 -> Word32 -> Ptr Word32   -- spin out/max/total
                       -> Ptr Word32                    -- avParent out (nVis)
                       -> Ptr Word32 -> Word32 -> Ptr Word32   -- attach out/max/total
                       -> Ptr Word64                    -- structGen out
                       -> IO Word64

foreign import ccall unsafe "scene_worker_lanes_perf"
  c_scene_worker_lanes_perf :: Ptr Double -> Word32 -> Ptr Word64 -> Word32 -> IO ()

foreign import ccall unsafe "scene_worker_lanes_census"
  c_scene_worker_lanes_census :: Ptr Word64 -> Word32 -> Word32 -> IO Word32

-- | The engine lane products for one bundle.
--
-- @wlAvParent@ is 1:1 with the visible lids written by the caller's poker, in
-- the SAME order, so the caller walks it alongside @visible@ with no lookup.
-- 0 == Haskell @Nothing@. @wlAttach@ is SORTED UNIQUE, so the caller rebuilds
-- the @accP@ set with 'Set.fromDistinctAscList' (O(n), zero comparisons).
--
-- @wlSpinLids@ excludes @pcode == 47@ but does NOT exclude self: fullId is the
-- one field a quiet same-lid replace can change without bumping @_structGen@,
-- and the shipped Haskell predicate reads it from the BUNDLE'S spine, not the
-- live store. Mirroring it engine-side would repeat R2 leg 1's provenance
-- error in a new field. The caller drops self from this ~800-element list using
-- its own records, which is both exact and ~800 compares.
--
-- @wlSpinCeil@ / @wlAttachCeil@ are the CEILING-HIT flags: the engine always
-- reports the true total, so a truncated write is visible rather than silent.
-- A ceiling hit is a recovery condition -- the caller must fall back to the
-- Haskell fold for that bundle and COUNT the activation.
data WorkerLanes = WorkerLanes
  { wlSpinLids   :: ![Word32]   -- ^ spinner LIDs, ascending, pcode/=47, SELF NOT dropped
  , wlAvParent   :: ![Word32]   -- ^ 1:1 with visLids; 0 == no avatar ancestor
  , wlAttach     :: ![Word32]   -- ^ sorted unique nonzero parentIds over visLids
  , wlGen        :: !Word64     -- ^ _generation read under the gate lock
  , wlStructGen  :: !Word64     -- ^ _structGen read under the SAME lock
  , wlSpinCeil   :: !Bool       -- ^ spinner output truncated (total > written)
  , wlAttachCeil :: !Bool       -- ^ attach output truncated
  }

-- | Run both lanes engine-side.
--
-- @rootLids@ MUST be the caller's own angVel-NONZERO verdicts, read from the
-- same records the reference fold reads. This is a CORRECTNESS input, not a
-- hint: angVel is engine-resident but gated by no generation the call can test,
-- so a lane that formed its own verdict off the live store would describe a
-- different scene than the bundle (L2-R2 leg 1 measured that as a persistent
-- 171-object deficit that no gate could have caught). R3 goes further than R2's
-- fix -- the engine no longer reads store angVel AT ALL; the roots ARE the
-- verdicts.
--
-- @nVis@ + @pokeVis@ replace R2's @[Word32]@ visible-lid list: the caller pokes
-- straight into the FFI buffer during the ONE traversal of @visible@ it makes
-- anyway, so no 8.8k cons list is built, walked for its length, and walked
-- again to be poked.
--
-- Returns 'Nothing' when the engine refused (empty call / null buffer) -- the
-- caller then takes the verbatim Haskell fold and counts the activation.
{-# INLINE sceneWorkerLanes #-}
sceneWorkerLanes :: [Word32]                -- ^ rootLids: angVel-nonzero lids
                 -> Int                     -- ^ nVis
                 -> (Ptr Word32 -> IO ())   -- ^ writes nVis lids in `visible` order
                 -> IO (Maybe WorkerLanes)
sceneWorkerLanes rootLids nVis pokeVis = do
  let nRoots    = length rootLids
      maxSpin   = max 4096 nVis
      maxAttach = max 1024 nVis
  if nRoots == 0 && nVis == 0 then pure Nothing else
    withArray rootLids $ \rootPtr ->
      allocaArray (max 1 nVis) $ \visPtr ->
        allocaArray maxSpin $ \spinPtr ->
          allocaArray (max 1 nVis) $ \apPtr ->
            allocaArray maxAttach $ \atPtr ->
              alloca $ \spinTotPtr -> alloca $ \atTotPtr -> alloca $ \sgPtr -> do
                pokeVis visPtr
                g <- c_scene_worker_lanes
                       rootPtr (fromIntegral nRoots)
                       visPtr (fromIntegral nVis)
                       spinPtr (fromIntegral maxSpin) spinTotPtr
                       apPtr
                       atPtr (fromIntegral maxAttach) atTotPtr
                       sgPtr
                if g == 0 then pure Nothing else do
                  spinTot <- peek spinTotPtr
                  atTot   <- peek atTotPtr
                  sg      <- peek sgPtr
                  let nSpinW = min (fromIntegral spinTot) maxSpin
                      nAtW   = min (fromIntegral atTot)   maxAttach
                  spins <- peekArray nSpinW spinPtr
                  aps   <- peekArray nVis   apPtr
                  ats   <- peekArray nAtW   atPtr
                  pure $ Just WorkerLanes
                    { wlSpinLids   = spins
                    , wlAvParent   = aps
                    , wlAttach     = ats
                    , wlGen        = g
                    , wlStructGen  = sg
                    , wlSpinCeil   = fromIntegral spinTot > maxSpin
                    , wlAttachCeil = fromIntegral atTot   > maxAttach
                    }

-- | (snapMs, mirMs, parMs, cmpMs, calls) accumulated since the last reset.
-- The MIRROR REBUILD is its own term on purpose: amortising a 1.80 ms snapshot
-- to ~1/400 of calls is this rung's headline claim, and a claim like that has
-- to be reported as its own line rather than folded into the gate it hides in.
{-# INLINE sceneWorkerLanesPerf #-}
sceneWorkerLanesPerf :: Bool -> IO (Double, Double, Double, Double, Word64)
sceneWorkerLanesPerf reset =
  allocaArray 4 $ \ms -> alloca $ \cp -> do
    c_scene_worker_lanes_perf ms 4 cp (if reset then 1 else 0)
    [a,b,c,d] <- peekArray 4 ms
    n         <- peek cp
    pure (a, b, c, d, n)

-- | The mirror census + staleness-oracle readout. Slot layout is documented on
-- @scene_worker_lanes_census@ in scene_object_manager.h; the caller prints it
-- verbatim so no slot can quietly stop being looked at.
{-# INLINE sceneWorkerLanesCensus #-}
sceneWorkerLanesCensus :: Bool -> IO [Word64]
sceneWorkerLanesCensus reset =
  allocaArray 16 $ \p -> do
    n <- c_scene_worker_lanes_census p 16 (if reset then 1 else 0)
    peekArray (fromIntegral n) p


-- ================================================================
-- S3 (off-heap arc): material-fingerprint + readiness-texsig batch accessors.
-- The C side folds the SAME packed bytes the Haskell folds marshal, to the
-- SAME Word64 (bit-exact mirrors of DrawLoopParity.objectMaterialFingerprint
-- and the readiness texSig XOR lane). found=0 marks lids absent from the C
-- store (fp/sig value meaningless there). Both return the scene _generation
-- read under the accessor's own shared_lock, for gen-gated compares.
-- ================================================================

foreign import ccall unsafe "scene_object_material_fps"
  c_scene_object_material_fps :: Ptr Word32 -> Ptr Word64 -> Word32
                              -> Ptr Word64 -> Ptr Word8 -> IO Word64

foreign import ccall unsafe "scene_object_texsigs"
  c_scene_object_texsigs :: Ptr Word32 -> Word32
                         -> Ptr Word64 -> Ptr Word8 -> IO Word64

-- | Batch material fingerprints for (lid, lodTier) pairs.
-- Returns (generation, [(fp, found)]) 1:1 with the input.
{-# INLINE sceneObjectMaterialFps #-}
sceneObjectMaterialFps :: [(Word32, Word64)] -> IO (Word64, [(Word64, Word8)])
sceneObjectMaterialFps [] = pure (0, [])
sceneObjectMaterialFps pairs = do
  let n = length pairs
      (lids, tiers) = unzip pairs
  withArray lids $ \lidPtr ->
    withArray tiers $ \tierPtr ->
      allocaArray n $ \fpPtr ->
        allocaArray n $ \fdPtr -> do
          g   <- c_scene_object_material_fps lidPtr tierPtr (fromIntegral n) fpPtr fdPtr
          fps <- peekArray n fpPtr
          fds <- peekArray n fdPtr
          pure (g, zip fps fds)

-- | Batch readiness texsigs. Returns (generation, [(sig, found)]) 1:1.
{-# INLINE sceneObjectTexSigs #-}
sceneObjectTexSigs :: [Word32] -> IO (Word64, [(Word64, Word8)])
sceneObjectTexSigs [] = pure (0, [])
sceneObjectTexSigs lids = do
  let n = length lids
  withArray lids $ \lidPtr ->
    allocaArray n $ \sigPtr ->
      allocaArray n $ \fdPtr -> do
        g    <- c_scene_object_texsigs lidPtr (fromIntegral n) sigPtr fdPtr
        sigs <- peekArray n sigPtr
        fds  <- peekArray n fdPtr
        pure (g, zip sigs fds)

-- | M1 ARRIVAL LANE (2026-07-31): per-lid CONTENT STAMP for the in-frustum
-- texture-set incrementals. This is 'sceneObjectMaterialFps' at lodTier 0 -- the
-- C fold hashes exactly (gltfOverrides, renderMaterials, textureIDs), which are
-- EXACTLY the three object-side inputs to the collect/frTex @texOf@ folds. So a
-- lid whose stamp is unchanged since its contribution was captured cannot have
-- gained or lost a countable texture from the object side, and a lid whose stamp
-- moved MUST be re-scanned. lodTier is pinned to 0 (the tier term only exists for
-- the draw-cache fingerprint consumer; it is not part of the asset set).
--
-- Continuation form on purpose: the caller walks 16k-element arrays and builds
-- exactly ONE map + ONE changed-list from them. 'peekArray' would allocate two
-- throwaway 16k lists per swap for nothing.
--
-- found[i]==0 = lid absent from the C store. The caller MUST NOT store a stamp
-- for those: 'sceneReferencedAssetUuids' also reports absent (0xFFFF) for them
-- and silently yields an EMPTY contribution, so "no stored stamp" is precisely
-- the state that must force a re-scan once the object lands in the store. That
-- self-heals the observed login class (13.4k objects visible with empty
-- contributions because they were not yet in the C store when they entered).
{-# INLINE withSceneObjectContentStamps #-}
withSceneObjectContentStamps
  :: [Word32]                                    -- ^ lids (any order; caller keeps the order)
  -> (Word64 -> Ptr Word64 -> Ptr Word8 -> IO a) -- ^ gen, stamps[n], found[n]
  -> IO a
withSceneObjectContentStamps lids k = do
  let n = length lids
  withArray lids $ \lidPtr ->
    allocaBytes (n * 8) $ \tierPtr -> do
      fillBytes (castPtr tierPtr :: Ptr Word8) 0 (n * 8)
      allocaArray n $ \fpPtr ->
        allocaArray n $ \fdPtr -> do
          g <- c_scene_object_material_fps lidPtr tierPtr (fromIntegral n) fpPtr fdPtr
          k g fpPtr fdPtr

-- ================================================================
-- S4 (off-heap arc): per-lid referenced-asset UUIDs. Replaces the texOf folds
-- that force soTextureIDs/soGLTFOverrides/soRenderMaterials. Returns
-- (generation, [(texUuids, matUuids)]) 1:1 with the input lids. texUuids =
-- textureIDs ∪ gltfOverride UUIDs (consumer null-filters + Set-dedups);
-- matUuids = renderMaterial UUIDs (consumer resolves→baseColor). Count 0xFFFF
-- (65535) marks a lid absent from the store → (empty, empty) here (the caller
-- distinguishes via the gen gate). Sized generously; overflow (total > cap)
-- returns truncated lists — the caller must size caps for the window.
-- ================================================================

foreign import ccall unsafe "scene_referenced_asset_uuids"
  c_scene_referenced_asset_uuids
    :: Ptr Word32 -> Word32
    -> Ptr Word8 -> Word32 -> Ptr Word16
    -> Ptr Word8 -> Word32 -> Ptr Word16
    -> Ptr Word32 -> Ptr Word32 -> IO Word64

{-# INLINE sceneReferencedAssetUuids #-}
sceneReferencedAssetUuids :: [Word32] -> Int -> Int
                          -> IO (Word64, [([LLUUID], [LLUUID])])
sceneReferencedAssetUuids [] _ _ = pure (0, [])
sceneReferencedAssetUuids lids maxTexPer maxMatPer = do
  let n = length lids
      maxTex = n * maxTexPer
      maxMat = n * maxMatPer
  withArray lids $ \lidPtr ->
    allocaBytes (maxTex * 16) $ \texPtr ->
      allocaBytes (maxMat * 16) $ \matPtr ->
        allocaArray n $ \tcPtr ->
          allocaArray n $ \mcPtr ->
            alloca $ \ttPtr ->
              alloca $ \mtPtr -> do
                g  <- c_scene_referenced_asset_uuids lidPtr (fromIntegral n)
                        texPtr (fromIntegral maxTex) tcPtr
                        matPtr (fromIntegral maxMat) mcPtr ttPtr mtPtr
                tcs <- peekArray n tcPtr :: IO [Word16]
                mcs <- peekArray n mcPtr :: IO [Word16]
                -- Walk the flat arrays by prefix-summing the counts (0xFFFF =
                -- absent lid = 0 emitted). Cap the walk at maxTex/maxMat so an
                -- overflow (truncated write) never reads past the buffer.
                let readAt basePtr off = peekUUID basePtr (off * 16)
                    absent c = c == (0xFFFF :: Word16)
                    go !_ [] = pure []
                    go (!tOff, !mOff) ((tc, mc):rest) = do
                      let tN = if absent tc then 0 else min (fromIntegral tc) (maxTex - tOff)
                          mN = if absent mc then 0 else min (fromIntegral mc) (maxMat - mOff)
                      tus <- mapM (\k -> LLUUID <$> readAt texPtr (tOff + k)) [0 .. tN - 1]
                      mus <- mapM (\k -> LLUUID <$> readAt matPtr (mOff + k)) [0 .. mN - 1]
                      rows <- go (tOff + tN, mOff + mN) rest
                      pure ((tus, mus) : rows)
                rows <- go (0 :: Int, 0 :: Int) (zip tcs mcs)
                pure (g, rows)

foreign import ccall unsafe "scene_visible_material_uuids"
  c_scene_visible_material_uuids
    :: Ptr Word32 -> Word32 -> Ptr Word8 -> Word32
    -> Ptr Word32 -> Ptr Word32 -> Ptr Word64 -> IO Word64

sceneVisibleMaterialUuids :: [Word32]
                          -> IO (Word64, [LLUUID], Word32, Word32, Word64)
sceneVisibleMaterialUuids [] = pure (0, [], 0, 0, 0)
sceneVisibleMaterialUuids lids = do
  let n = length lids
      cap = n * 32
  withArray lids $ \lidPtr ->
    allocaBytes (cap * 16) $ \matPtr ->
      alloca $ \totalPtr -> alloca $ \missingPtr -> alloca $ \digestPtr -> do
        gen <- c_scene_visible_material_uuids lidPtr (fromIntegral n) matPtr
                 (fromIntegral cap) totalPtr missingPtr digestPtr
        total <- peek totalPtr
        missing <- peek missingPtr
        digest <- peek digestPtr
        let written = min cap (fromIntegral total)
        mats <- mapM (\k -> LLUUID <$> peekUUID matPtr (k * 16)) [0 .. written - 1]
        length mats `seq` pure (gen, mats, total, missing, digest)

-- ================================================================
-- Conversion: SceneObject <-> CSceneObject
-- ================================================================

-- | Convert a Haskell SceneObject to a CSceneObject for FFI poke.
{-# INLINE sceneObjectToC #-}
sceneObjectToC :: SceneObject -> CSceneObject
sceneObjectToC so = CSceneObject
  { csoLocalId     = soLocalID so
  , csoFullId      = uuidBytes (soFullID so)
  , csoPCode       = soPCode so
  , csoMaterial    = soMaterial so
  , csoClickAction = soClickAction so
  , csoState       = soState so
  , csoParentId    = soParentID so
  , csoUpdateFlags = soUpdateFlags so
  , csoPosX = soPosX so, csoPosY = soPosY so, csoPosZ = soPosZ so
  , csoRotX = soRotX so, csoRotY = soRotY so, csoRotZ = soRotZ so, csoRotW = soRotW so
  , csoScaleX = soScaleX so, csoScaleY = soScaleY so, csoScaleZ = soScaleZ so
  , csoVelX = soVelX so, csoVelY = soVelY so, csoVelZ = soVelZ so
  , csoAngVelX = soAngVelX so, csoAngVelY = soAngVelY so, csoAngVelZ = soAngVelZ so
  , csoVolume = volumeToC (soVolume so)
  , csoFaceCount = fromIntegral (min (length (soFaceData so)) sceneMaxFaces)
  , csoTexIdCount = fromIntegral (min (length (soTextureIDs so)) sceneMaxTexIds)
  , csoTextureIDs = map uuidBytes (take sceneMaxTexIds (soTextureIDs so))
  , csoFaceData = map textureEntryToC (take sceneMaxFaces (soFaceData so))
  , csoHasMeshID = case soMeshID so of { Just _ -> 1; Nothing -> 0 }
  , csoMeshID = maybe (uuidBytes nullUUID) uuidBytes (soMeshID so)
  , csoIsSculpt = if soIsSculpt so then 1 else 0
  , csoHasSculptID = case soSculptID so of { Just _ -> 1; Nothing -> 0 }
  , csoSculptID = maybe (uuidBytes nullUUID) uuidBytes (soSculptID so)
  , csoSculptType = soSculptType so
  , csoRenderMaterialCount = fromIntegral (min (Map.size (soRenderMaterials so)) sceneMaxFaces)
  , csoRenderMaterialFaces = map fst rmList
  , csoRenderMaterialUUIDs = map (uuidBytes . snd) rmList
  , csoGltfOverrideCount = fromIntegral (min (Map.size (soGLTFOverrides so)) sceneMaxFaces)
  , csoGltfOverrideFaces = map fst glList
  , csoGltfOverrideUUIDs = map (uuidBytes . snd) glList
  , csoHasSoundUUID = case soSoundUUID so of { Just _ -> 1; Nothing -> 0 }
  , csoSoundUUID = maybe (uuidBytes nullUUID) uuidBytes (soSoundUUID so)
  , csoSoundGain = soSoundGain so
  , csoSoundFlags = soSoundFlags so
  , csoSoundRadius = soSoundRadius so
  }
  where
    rmList = take sceneMaxFaces (Map.toList (soRenderMaterials so))
    glList = take sceneMaxFaces (Map.toList (soGLTFOverrides so))

-- | Marshal a SceneObject directly into the packed CSceneObject buffer.
{-# INLINE pokeSceneObject #-}
pokeSceneObject :: Ptr CSceneObject -> SceneObject -> IO ()
pokeSceneObject ptr so = do
  fillBytes (castPtr ptr) 0 cSceneObjectSize
  pokeByteOff ptr 0 (soLocalID so)
  pokeUUID ptr 4 (uuidBytes (soFullID so))
  pokeByteOff ptr 20 (soPCode so)
  pokeByteOff ptr 21 (soMaterial so)
  pokeByteOff ptr 22 (soClickAction so)
  pokeByteOff ptr 23 (soState so)
  pokeByteOff ptr 24 (soParentID so)
  pokeByteOff ptr 28 (soUpdateFlags so)
  pokeByteOff ptr 32 (soPosX so)
  pokeByteOff ptr 36 (soPosY so)
  pokeByteOff ptr 40 (soPosZ so)
  pokeByteOff ptr 44 (soRotX so)
  pokeByteOff ptr 48 (soRotY so)
  pokeByteOff ptr 52 (soRotZ so)
  pokeByteOff ptr 56 (soRotW so)
  pokeByteOff ptr 60 (soScaleX so)
  pokeByteOff ptr 64 (soScaleY so)
  pokeByteOff ptr 68 (soScaleZ so)
  pokeByteOff ptr 72 (soVelX so)
  pokeByteOff ptr 76 (soVelY so)
  pokeByteOff ptr 80 (soVelZ so)
  pokeByteOff ptr 84 (soAngVelX so)
  pokeByteOff ptr 88 (soAngVelY so)
  pokeByteOff ptr 92 (soAngVelZ so)
  pokeVolumeParamsDirect ptr 96 (soVolume so)
  texCount <- pokeTextureIDsDirect ptr 0 (soTextureIDs so)
  faceCount <- pokeFaceDataDirect ptr 0 (soFaceData so)
  pokeByteOff ptr 119 (fromIntegral faceCount :: Word8)
  pokeByteOff ptr 120 (fromIntegral texCount :: Word8)
  case soMeshID so of
    Nothing -> pure ()
    Just uuid -> do
      pokeByteOff ptr 2025 (1 :: Word8)
      pokeUUID ptr 2026 (uuidBytes uuid)
  pokeByteOff ptr 2042 (if soIsSculpt so then 1 else 0 :: Word8)
  case soSculptID so of
    Nothing -> pure ()
    Just uuid -> do
      pokeByteOff ptr 2043 (1 :: Word8)
      pokeUUID ptr 2044 (uuidBytes uuid)
  pokeByteOff ptr 2060 (soSculptType so)
  rmCount <- pokeUUIDMapDirect ptr 2062 2078 (soRenderMaterials so)
  pokeByteOff ptr 2061 (fromIntegral rmCount :: Word8)
  gltfCount <- pokeUUIDMapDirect ptr 2335 2351 (soGLTFOverrides so)
  pokeByteOff ptr 2334 (fromIntegral gltfCount :: Word8)
  case soSoundUUID so of
    Nothing -> pure ()
    Just uuid -> do
      pokeByteOff ptr 2607 (1 :: Word8)
      pokeUUID ptr 2608 (uuidBytes uuid)
  pokeByteOff ptr 2624 (soSoundGain so)
  pokeByteOff ptr 2628 (soSoundFlags so)
  pokeByteOff ptr 2629 (soSoundRadius so)

-- | Original conversion plus Storable poke retained as the byte oracle.
{-# INLINE pokeSceneObjectSpec #-}
pokeSceneObjectSpec :: Ptr CSceneObject -> SceneObject -> IO ()
pokeSceneObjectSpec ptr so = poke ptr (sceneObjectToC so)

pokeVolumeParamsDirect :: Ptr CSceneObject -> Int -> VolumeParams -> IO ()
pokeVolumeParamsDirect ptr off volume = do
  pokeByteOff ptr off (vpPathCurve volume)
  pokeByteOff ptr (off + 1) (vpProfileCurve volume)
  pokeByteOff ptr (off + 2) (vpPathBegin volume)
  pokeByteOff ptr (off + 4) (vpPathEnd volume)
  pokeByteOff ptr (off + 6) (vpPathScaleX volume)
  pokeByteOff ptr (off + 7) (vpPathScaleY volume)
  pokeByteOff ptr (off + 8) (fromIntegral (vpPathShearX volume) :: Int8)
  pokeByteOff ptr (off + 9) (fromIntegral (vpPathShearY volume) :: Int8)
  pokeByteOff ptr (off + 10) (fromIntegral (vpPathTwist volume) :: Int8)
  pokeByteOff ptr (off + 11) (fromIntegral (vpPathTwistBegin volume) :: Int8)
  pokeByteOff ptr (off + 12) (fromIntegral (vpPathRadiusOffset volume) :: Int8)
  pokeByteOff ptr (off + 13) (fromIntegral (vpPathTaperX volume) :: Int8)
  pokeByteOff ptr (off + 14) (fromIntegral (vpPathTaperY volume) :: Int8)
  pokeByteOff ptr (off + 15) (vpPathRevolutions volume)
  pokeByteOff ptr (off + 16) (fromIntegral (vpPathSkew volume) :: Int8)
  pokeByteOff ptr (off + 17) (vpProfileBegin volume)
  pokeByteOff ptr (off + 19) (vpProfileEnd volume)
  pokeByteOff ptr (off + 21) (vpProfileHollow volume)

pokeTextureIDsDirect :: Ptr CSceneObject -> Int -> [LLUUID] -> IO Int
pokeTextureIDsDirect _ !count _ | count >= sceneMaxTexIds = pure count
pokeTextureIDsDirect _ !count [] = pure count
pokeTextureIDsDirect ptr !count (uuid : rest) = do
  pokeUUID ptr (121 + count * 16) (uuidBytes uuid)
  pokeTextureIDsDirect ptr (count + 1) rest

pokeFaceDataDirect :: Ptr CSceneObject -> Int -> [LLTextureEntry] -> IO Int
pokeFaceDataDirect _ !count _ | count >= sceneMaxFaces = pure count
pokeFaceDataDirect _ !count [] = pure count
pokeFaceDataDirect ptr !count (face : rest) = do
  pokeTextureEntryDirect ptr (841 + count * cTextureEntrySize) face
  pokeFaceDataDirect ptr (count + 1) rest

pokeTextureEntryDirect :: Ptr CSceneObject -> Int -> LLTextureEntry -> IO ()
pokeTextureEntryDirect ptr off entry = do
  pokeUUID ptr off (uuidBytes (teID entry))
  pokeByteOff ptr (off + 16) (teColorR entry)
  pokeByteOff ptr (off + 20) (teColorG entry)
  pokeByteOff ptr (off + 24) (teColorB entry)
  pokeByteOff ptr (off + 28) (teColorA entry)
  pokeByteOff ptr (off + 32) (teScaleS entry)
  pokeByteOff ptr (off + 36) (teScaleT entry)
  pokeByteOff ptr (off + 40) (teOffsetS entry)
  pokeByteOff ptr (off + 44) (teOffsetT entry)
  pokeByteOff ptr (off + 48) (teRotation entry)
  pokeByteOff ptr (off + 52) (teBump entry)
  pokeByteOff ptr (off + 53) (teMediaFlags entry)
  pokeByteOff ptr (off + 54) (teGlow entry)
  pokeUUID ptr (off + 58) (uuidBytes (teMaterialID entry))

pokeUUIDMapDirect :: Ptr CSceneObject -> Int -> Int -> Map.Map Word8 LLUUID -> IO Int
pokeUUIDMapDirect ptr faceOff uuidOff entries =
  Map.foldrWithKey writeEntry pure entries 0
  where
    writeEntry _ _ _ !count | count >= sceneMaxFaces = pure count
    writeEntry face uuid next !count = do
      pokeByteOff ptr (faceOff + count) face
      pokeUUID ptr (uuidOff + count * 16) (uuidBytes uuid)
      next (count + 1)

-- | Convert a SceneObject to the COMPACT ResolveInput (only resolve-relevant
-- fields) for the scene_resolve_transforms marshal. ~34× less copy per object
-- than sceneObjectToC; same source data → bit-perfect resolve.
{-# INLINE sceneObjectToResolveInput #-}
sceneObjectToResolveInput :: SceneObject -> ResolveInput
sceneObjectToResolveInput so = ResolveInput
  { riLocalId  = soLocalID so
  , riParentId = soParentID so
  , riPCode    = soPCode so
  , riState    = soState so
  , riFullId   = uuidBytes (soFullID so)
  , riPosX = soPosX so, riPosY = soPosY so, riPosZ = soPosZ so
  , riRotX = soRotX so, riRotY = soRotY so, riRotZ = soRotZ so, riRotW = soRotW so
  , riScaleX = soScaleX so, riScaleY = soScaleY so, riScaleZ = soScaleZ so
  , riAngVelX = soAngVelX so, riAngVelY = soAngVelY so, riAngVelZ = soAngVelZ so
  , riPetDraw = resolveInputPetDraw so
  }

-- | PETS PLACEMENT (lane-PET-B 11-05): the ResolveInput @78 byte. 1 = a
-- DRAW-class worn pet root (the parser's draw bit), else 0. The C++ resolve
-- applies OPENGIRL_ANIMESH_DRAW itself (scene_animesh_draw_enabled) and then
-- composes such a root in the attach point's frame (twin of the PrimGeom
-- attachment branch's @pointFrame@; since 11-06, ATTACH BASE ORDER, every
-- root on a base point does, and this byte only matters under the opt-out
-- OPENGIRL_ATTACH_BASE_ORDER=0). Reads only the record's STRICT
-- soIsSculpt / soSculptType (SceneTypes.hs), never a CAF: this runs inside
-- the SDB worker's marshal, so it forces nothing (PIN_SOLE_FORCER).
{-# INLINE resolveInputPetDraw #-}
resolveInputPetDraw :: SceneObject -> Word8
resolveInputPetDraw so = if soAnimeshDrawsOwn so then 1 else 0

-- | RESOLVE RELOCATION INC-5 (2026-08-01): write ONE 'ResolveInput' row straight
-- from a 'SceneObject', at the SAME @pack(1)@ byte offsets @'Storable'
-- 'ResolveInput'@'s 'poke' writes, WITHOUT materialising the intermediate
-- 'ResolveInput' record.
--
-- @poke p (sceneObjectToResolveInput so)@ builds a 17-field boxed record (one of
-- whose fields is a 'BS.ByteString') and immediately destructures it. Whether
-- GHC's case-of-known-constructor collapses that pair depends on it choosing to
-- inline an 18-write class-method body that carries no @INLINE@ pragma — a
-- judgement call the optimiser is free to decline. At ~21 k rows per frame,
-- every frame, forever, the arm should not rest on that guess: this spelling has
-- no record to allocate in the first place, so the question does not arise.
--
-- BYTE-IDENTICAL to the 'Storable' poke by construction: same 19 fields, same
-- offsets (0/4/8/9/10/26…74/78), same order, and the same 'pokeUUID' — which
-- zero-fills a short @fullId@ exactly as it did before.
--
-- 'sceneObjectToResolveInput' and the 'Storable' instance are deliberately NOT
-- deleted. They are the marshal used by the mod-240 shadow oracle and by the
-- Haskell fallback lane, and keeping the two spellings INDEPENDENT is precisely
-- what lets the shadow cross-check this one: a divergence introduced here would
-- have to be reproduced, by hand, in a different module to escape the audit.
{-# INLINE pokeResolveInputFrom #-}
pokeResolveInputFrom :: Ptr Word8 -> SceneObject -> IO ()
pokeResolveInputFrom p so = do
  pokeByteOff p 0  (soLocalID  so)
  pokeByteOff p 4  (soParentID so)
  pokeByteOff p 8  (soPCode    so)
  pokeByteOff p 9  (soState    so)
  pokeUUID    p 10 (uuidBytes (soFullID so))
  pokeByteOff p 26 (soPosX    so)
  pokeByteOff p 30 (soPosY    so)
  pokeByteOff p 34 (soPosZ    so)
  pokeByteOff p 38 (soRotX    so)
  pokeByteOff p 42 (soRotY    so)
  pokeByteOff p 46 (soRotZ    so)
  pokeByteOff p 50 (soRotW    so)
  pokeByteOff p 54 (soScaleX  so)
  pokeByteOff p 58 (soScaleY  so)
  pokeByteOff p 62 (soScaleZ  so)
  pokeByteOff p 66 (soAngVelX so)
  pokeByteOff p 70 (soAngVelY so)
  pokeByteOff p 74 (soAngVelZ so)
  pokeByteOff p 78 (resolveInputPetDraw so)

-- | Convert a CSceneObject (peeked from C++) back to a Haskell SceneObject.
{-# INLINE cToSceneObject #-}
cToSceneObject :: CSceneObject -> SceneObject
cToSceneObject c = SceneObject
  { soLocalID     = csoLocalId c
  , soFullID      = LLUUID (csoFullId c)
  , soPCode       = csoPCode c
  , soMaterial    = csoMaterial c
  , soClickAction = csoClickAction c
  , soState       = csoState c
  , soParentID    = csoParentId c
  , soUpdateFlags = csoUpdateFlags c
  , soPosX = csoPosX c, soPosY = csoPosY c, soPosZ = csoPosZ c
  , soRotX = csoRotX c, soRotY = csoRotY c, soRotZ = csoRotZ c, soRotW = csoRotW c
  , soScaleX = csoScaleX c, soScaleY = csoScaleY c, soScaleZ = csoScaleZ c
  , soVelX = csoVelX c, soVelY = csoVelY c, soVelZ = csoVelZ c
  , soAngVelX = csoAngVelX c, soAngVelY = csoAngVelY c, soAngVelZ = csoAngVelZ c
  , soVolume = cToVolume (csoVolume c)
  , soTextureIDs = map LLUUID (csoTextureIDs c)
  , soFaceData = map cToTextureEntry (csoFaceData c)
  , soMeshID = if csoHasMeshID c /= 0 then Just (LLUUID (csoMeshID c)) else Nothing
  , soIsSculpt = csoIsSculpt c /= 0
  , soSculptID = if csoHasSculptID c /= 0 then Just (LLUUID (csoSculptID c)) else Nothing
  , soSculptType = csoSculptType c
  , soRenderMaterials = Map.fromList
      [ (f, LLUUID u)
      | (f, u) <- zip (csoRenderMaterialFaces c) (csoRenderMaterialUUIDs c) ]
  , soGLTFOverrides = Map.fromList
      [ (f, LLUUID u)
      | (f, u) <- zip (csoGltfOverrideFaces c) (csoGltfOverrideUUIDs c) ]
  , soSoundUUID = if csoHasSoundUUID c /= 0 then Just (LLUUID (csoSoundUUID c)) else Nothing
  , soSoundGain = csoSoundGain c
  , soSoundFlags = csoSoundFlags c
  , soReflectionExtraParams = Nothing
  , soTextureAnimBlock = Nothing
  , soParticleBlock = Nothing -- native scene struct does not carry wire payload
  , soHoverText = Nothing
  , soSoundRadius = csoSoundRadius c
  }

-- | Read just the LocalID (4 bytes) from a CSceneObject in a buffer.
-- ~50x cheaper than full peek: zero ByteString allocations.
{-# INLINE peekLocalID #-}
peekLocalID :: Ptr CSceneObject -> Int -> IO Word32
peekLocalID bufPtr i =
  peekByteOff (castPtr bufPtr `plusPtr` (i * cSceneObjectSize)) 0

-- | Read just the PCode byte (\@20) from a CSceneObject slot — the cheap signal
-- the S6 slim marshal uses to keep AVATAR roots full while slimming everything
-- else. Zero allocations; mirrors 'peekLocalID'.
{-# INLINE peekPCode #-}
peekPCode :: Ptr CSceneObject -> Int -> IO Word8
peekPCode bufPtr i =
  peekByteOff (castPtr bufPtr `plusPtr` (i * cSceneObjectSize)) 20

-- | [DL-1b] (lane-HPC 2026-11-20) The particle-parent walk's slim marshal: only the 'ParentView'
-- fields of one CSceneObject, straight from the buffer (the 'peekLocalID' / 'peekPCode' pattern).
-- Offsets are the 'Storable CSceneObject' peek's: lid \@0, fullID \@4 (16 bytes), pcode \@20,
-- state \@23, parentID \@24, pos x/y/z \@32/36/40, rot x/y/z/w \@44/48/52/56. One 16-byte
-- ByteString (fullID, the same pack as the full peek) instead of the full peek's per-texture and
-- per-face allocations. Must equal @parentViewOf . cToSceneObject@ byte for byte (the DL-1b oracle).
{-# INLINE peekParentView #-}
peekParentView :: Ptr CSceneObject -> IO ParentView
peekParentView ptr = do
  lid <- peekByteOff ptr 0  :: IO Word32
  fid <- BS.packCStringLen (castPtr (plusPtr ptr 4), 16)
  pc  <- peekByteOff ptr 20 :: IO Word8
  st  <- peekByteOff ptr 23 :: IO Word8
  pid <- peekByteOff ptr 24 :: IO Word32
  px  <- peekByteOff ptr 32 :: IO Float
  py  <- peekByteOff ptr 36 :: IO Float
  pz  <- peekByteOff ptr 40 :: IO Float
  rx  <- peekByteOff ptr 44 :: IO Float
  ry  <- peekByteOff ptr 48 :: IO Float
  rz  <- peekByteOff ptr 52 :: IO Float
  rw  <- peekByteOff ptr 56 :: IO Float
  pure $! ParentView { pvLocalID = lid, pvFullID = LLUUID fid, pvState = st, pvPCode = pc
                     , pvParentID = pid, pvPosX = px, pvPosY = py, pvPosZ = pz
                     , pvRotW = rw, pvRotX = rx, pvRotY = ry, pvRotZ = rz }

-- | Update only transform fields (pos, rot, vel, angvel) of a cached SceneObject
-- from the C buffer. Reuses all structural fields (textures, mesh, face data) →
-- avoids ~97 BS.packCStringLen allocations per object.
{-# INLINE peekTransformUpdate #-}
peekTransformUpdate :: SceneObject -> Ptr CSceneObject -> Int -> IO SceneObject
peekTransformUpdate cached bufPtr i = do
  let p = castPtr bufPtr `plusPtr` (i * cSceneObjectSize)
  px  <- peekByteOff p 32 :: IO Float
  py  <- peekByteOff p 36 :: IO Float
  pz  <- peekByteOff p 40 :: IO Float
  rx  <- peekByteOff p 44 :: IO Float
  ry  <- peekByteOff p 48 :: IO Float
  rz  <- peekByteOff p 52 :: IO Float
  rw  <- peekByteOff p 56 :: IO Float
  vx  <- peekByteOff p 72 :: IO Float
  vy  <- peekByteOff p 76 :: IO Float
  vz  <- peekByteOff p 80 :: IO Float
  avx <- peekByteOff p 84 :: IO Float
  avy <- peekByteOff p 88 :: IO Float
  avz <- peekByteOff p 92 :: IO Float
  pure $! cached { soPosX = px, soPosY = py, soPosZ = pz
                 , soRotX = rx, soRotY = ry, soRotZ = rz, soRotW = rw
                 , soVelX = vx, soVelY = vy, soVelZ = vz
                 , soAngVelX = avx, soAngVelY = avy, soAngVelZ = avz }

-- ================================================================
-- S6 (off-heap arc): the SLIM object marshal. Builds a full SceneObject from a
-- resident CSceneObject slot reading ONLY the scalar spine + the 4 small identity
-- UUIDs (fullId\/meshID\/sculptID\/soundUUID) directly via peekByteOff, and leaves
-- the 4 FAT fields EMPTY: soTextureIDs, soFaceData, soRenderMaterials,
-- soGLTFOverrides. This eliminates ~92 of the ~97 pinned ByteStrings\/object that
-- the full 'cToSceneObject' allocates (the per-frame crash-arming storm,
-- _STEP1_REMARSHAL_KILL_SPEC §0). Every scalar SceneObject field is preserved
-- (vel\/material\/clickAction\/updateFlags\/sound — the fields SlimObj omits — so a
-- slim object is transform\/spine-identical to a full one). The 4 fat fields are
-- served by a mix of engine-owned accessors and bounded independent re-peeks.
-- Mission 44 records every direct reader in
-- tools/slim_fat_consumer_manifest.json: a consumer that requires one of these
-- fields must prove full provenance or hydrate it before use. Offsets mirror the
-- CSceneObject Storable peek above exactly.
{-# INLINE peekSceneObjectSlim #-}
peekSceneObjectSlim :: Ptr CSceneObject -> Int -> IO SceneObject
peekSceneObjectSlim bufPtr i = do
  let p = castPtr bufPtr `plusPtr` (i * cSceneObjectSize)
  lid  <- peekByteOff p 0   :: IO Word32
  fid  <- BS.packCStringLen (castPtr (plusPtr p 4), 16)
  pc   <- peekByteOff p 20  :: IO Word8
  mat  <- peekByteOff p 21  :: IO Word8
  ca   <- peekByteOff p 22  :: IO Word8
  st   <- peekByteOff p 23  :: IO Word8
  pid  <- peekByteOff p 24  :: IO Word32
  uf   <- peekByteOff p 28  :: IO Word32
  px   <- peekByteOff p 32  :: IO Float
  py   <- peekByteOff p 36  :: IO Float
  pz   <- peekByteOff p 40  :: IO Float
  rx   <- peekByteOff p 44  :: IO Float
  ry   <- peekByteOff p 48  :: IO Float
  rz   <- peekByteOff p 52  :: IO Float
  rw   <- peekByteOff p 56  :: IO Float
  sx   <- peekByteOff p 60  :: IO Float
  sy   <- peekByteOff p 64  :: IO Float
  sz   <- peekByteOff p 68  :: IO Float
  vx   <- peekByteOff p 72  :: IO Float
  vy   <- peekByteOff p 76  :: IO Float
  vz   <- peekByteOff p 80  :: IO Float
  avx  <- peekByteOff p 84  :: IO Float
  avy  <- peekByteOff p 88  :: IO Float
  avz  <- peekByteOff p 92  :: IO Float
  vol  <- peek (castPtr (plusPtr p 96) :: Ptr CVolumeParams)
  hmid <- peekByteOff p 2025 :: IO Word8
  mid  <- BS.packCStringLen (castPtr (plusPtr p 2026), 16)
  isc  <- peekByteOff p 2042 :: IO Word8
  hsid <- peekByteOff p 2043 :: IO Word8
  sid  <- BS.packCStringLen (castPtr (plusPtr p 2044), 16)
  scty <- peekByteOff p 2060 :: IO Word8
  hsu  <- peekByteOff p 2607 :: IO Word8
  su   <- BS.packCStringLen (castPtr (plusPtr p 2608), 16)
  sg   <- peekByteOff p 2624 :: IO Float
  sf   <- peekByteOff p 2628 :: IO Word8
  sr   <- peekByteOff p 2629 :: IO Float
  pure $! SceneObject
    { soLocalID     = lid
    , soFullID      = LLUUID fid
    , soPCode       = pc
    , soMaterial    = mat
    , soClickAction = ca
    , soState       = st
    , soParentID    = pid
    , soUpdateFlags = uf
    , soPosX = px, soPosY = py, soPosZ = pz
    , soRotX = rx, soRotY = ry, soRotZ = rz, soRotW = rw
    , soScaleX = sx, soScaleY = sy, soScaleZ = sz
    , soVelX = vx, soVelY = vy, soVelZ = vz
    , soAngVelX = avx, soAngVelY = avy, soAngVelZ = avz
    , soVolume = cToVolume vol
    , soTextureIDs = []            -- SLIM: served by S5 hydrate / sceneAvatarBakedTexIds
    , soFaceData = []              -- SLIM: served by S5 hydrate
    , soMeshID = if hmid /= 0 then Just (LLUUID mid) else Nothing
    , soIsSculpt = isc /= 0
    , soSculptID = if hsid /= 0 then Just (LLUUID sid) else Nothing
    , soSculptType = scty
    , soRenderMaterials = Map.empty  -- SLIM: served by S3 fp / S4 asset-set
    , soGLTFOverrides = Map.empty    -- SLIM: served by S3 fp / S4 asset-set
    , soSoundUUID = if hsu /= 0 then Just (LLUUID su) else Nothing
    , soSoundGain = sg
    , soSoundFlags = sf
    , soReflectionExtraParams = Nothing
  , soTextureAnimBlock = Nothing
  , soParticleBlock = Nothing
  , soHoverText = Nothing
    , soSoundRadius = sr
    }

-- ================================================================
-- S5 (off-heap arc) marshal-free per-FACE peeks over a resident CSceneObject
-- slot. getMaterialForFace'' needs ONE face's TE + ONE textureID per emitted
-- face of a cache-miss draw survivor — NOT the whole soFaceData/soTextureIDs
-- lists (~97 BS). These read a single field group directly from the packed slot
-- at (bufPtr + i*cSceneObjectSize). Offsets verified vs the CSceneObject/
-- CTextureEntry Storable instances above. Bounds are the caller's job (peek the
-- counts first). Proven by the OPENGIRL_S5_PEEK_ORACLE before the hot-closure
-- rewire uses them (spec _S5_HYDRATE_SPEC_2026-07-17.md).
-- ================================================================

-- | (faceCount@119, texIdCount@120) for slot i.
{-# INLINE peekFaceCounts #-}
peekFaceCounts :: Ptr CSceneObject -> Int -> IO (Word8, Word8)
peekFaceCounts bufPtr i = do
  let p = castPtr bufPtr `plusPtr` (i * cSceneObjectSize)
  fc  <- peekByteOff p 119 :: IO Word8
  tic <- peekByteOff p 120 :: IO Word8
  pure (fc, tic)

-- | ONE face's CTextureEntry (slot i, face fi) — faceData[fi] @ 841 + fi*74.
-- Caller must ensure fi < min(faceCount,16). cToTextureEntry it for LLTextureEntry.
{-# INLINE peekFaceTERaw #-}
peekFaceTERaw :: Ptr CSceneObject -> Int -> Int -> IO CTextureEntry
peekFaceTERaw bufPtr i fi =
  peek (castPtr (castPtr bufPtr `plusPtr` (i * cSceneObjectSize + 841 + fi * cTextureEntrySize)))

-- | ONE textureID's 16 UUID bytes (slot i, tex j) — textureIDs[j] @ 121 + j*16.
-- Caller must ensure j < min(texIdCount,45). Wrap in LLUUID for the UUID.
{-# INLINE peekFaceTexIdRaw #-}
peekFaceTexIdRaw :: Ptr CSceneObject -> Int -> Int -> IO BS.ByteString
peekFaceTexIdRaw bufPtr i j =
  BS.packCStringLen (castPtr (castPtr bufPtr `plusPtr` (i * cSceneObjectSize + 121 + j * 16)), 16)

-- | Ordered baked-textureID list for a resident CSceneObject slot, read
-- marshal-free (peekFaceTexIdRaw over texIdCount@120). Byte-identical order to
-- 'soTextureIDs' from cToSceneObject (both walk textureIDs[0..texIdCount) @121+j*16).
{-# INLINE peekAvatarTexIds #-}
peekAvatarTexIds :: Ptr CSceneObject -> Int -> IO [LLUUID]
peekAvatarTexIds bufPtr i = do
  (_fc, tic) <- peekFaceCounts bufPtr i
  let n = fromIntegral tic
  mapM (\j -> LLUUID <$> peekFaceTexIdRaw bufPtr i j) [0 .. n - 1]

-- | Fetch an avatar root's resident slot and return its ordered textureIDs.
-- Returns [] when the lid is not resident.
{-# INLINE sceneAvatarBakedTexIds #-}
sceneAvatarBakedTexIds :: Word32 -> IO [LLUUID]
sceneAvatarBakedTexIds lid =
  allocaBytes cSceneObjectSize $ \buf -> do
    n <- sceneGetObjectsBatch [lid] buf 1
    if n > 0 then peekAvatarTexIds buf 0 else pure []

-- | ★ READY-DEDUP rung (2026-09-06): the in-order first-occurrence DISTINCT
-- sibling of 'peekAvatarTexIds', with the raw slot count carried out for the
-- census. Returns @(texIdCount, distinctIds)@ where @distinctIds@ is exactly
-- @nub@ of the raw list (same values, first-occurrence order — QuickCheck
-- 'prop_peekAvatarTexIdsDistinct_is_nub').
--
-- WHY: the TE wire decoder fills all 45 lanes with the field default and
-- overwrites only the exception faces (TextureEntry.hs 'unpackFieldVector' /
-- 'applyBitmaskVector'), so a mesh part's 45 stored ids hold at most 8 distinct
-- values (one per face), typically 1–4 — the other ~40 are copies. The readiness
-- fold's per-id walk is a pure function of the id SET up to the first failure
-- (the design's §3.1 theorem), so emitting only first occurrences deletes ~40 of
-- every 45 visits AND ~40 of every 45 'packCStringLen' pinned copies with a
-- byte-identical verdict, first-failing id, memo key set and engine lookup set.
--
-- HOW: each 16-byte slot is read as two 'Word64' (x86-64 tolerates the odd
-- @121+16j@ alignment; two loads, no allocation); the pair is scanned against the
-- already-emitted pairs (a strict unboxed spine, ≤ 8 entries in practice); ONLY a
-- new value is 'packCStringLen'-copied and emitted. Equality of both 'Word64'
-- halves is equality of the 16 bytes (a bijective reinterpretation of the same
-- bytes regardless of endianness), and the emitted 'ByteString' is packed from
-- the identical slot bytes 'peekFaceTexIdRaw' would copy — so the k-th emitted
-- id IS the k-th distinct raw id, byte for byte. POD in (caller-owned record
-- buffer), POD out (fresh copies): PIN class FREE; runs wherever the raw peek
-- already runs.
{-# INLINE peekAvatarTexIdsDistinctN #-}
peekAvatarTexIdsDistinctN :: Ptr CSceneObject -> Int -> IO (Int, [LLUUID])
peekAvatarTexIdsDistinctN bufPtr i = do
  (_fc, tic) <- peekFaceCounts bufPtr i
  let n    = fromIntegral tic :: Int
      base = castPtr bufPtr `plusPtr` (i * cSceneObjectSize + 121) :: Ptr Word8
      go :: Int -> SeenIds -> [LLUUID] -> IO (Int, [LLUUID])
      go !j seen acc
        | j >= n    = pure (n, reverse acc)
        | otherwise = do
            lo <- peekByteOff base (j * 16)     :: IO Word64
            hi <- peekByteOff base (j * 16 + 8) :: IO Word64
            if seenIds lo hi seen
              then go (j + 1) seen acc
              else do
                bs <- BS.packCStringLen (castPtr (base `plusPtr` (j * 16)), 16)
                go (j + 1) (SeenCons lo hi seen) (LLUUID bs : acc)
  go 0 SeenNil []

-- | The already-emitted (lo, hi) pairs of one distinct peek: a strict, unpacked
-- spine so the per-slot scan is two unboxed compares per entry and allocates
-- nothing on the (dominant) already-seen path.
data SeenIds = SeenNil | SeenCons {-# UNPACK #-} !Word64 {-# UNPACK #-} !Word64 SeenIds

seenIds :: Word64 -> Word64 -> SeenIds -> Bool
seenIds _  _  SeenNil = False
seenIds lo hi (SeenCons a b rest) = (lo == a && hi == b) || seenIds lo hi rest

-- | 'peekAvatarTexIdsDistinctN' without the census count: @== nub <$> peekAvatarTexIds@.
{-# INLINE peekAvatarTexIdsDistinct #-}
peekAvatarTexIdsDistinct :: Ptr CSceneObject -> Int -> IO [LLUUID]
peekAvatarTexIdsDistinct bufPtr i = snd <$> peekAvatarTexIdsDistinctN bufPtr i

-- | Per-part DISTINCT sibling of 'sceneAvatarBakedTexIds' (same single-record
-- engine fetch, distinct peek). @(0, [])@ when the lid is not resident.
{-# INLINE sceneAvatarBakedTexIdsDistinctN #-}
sceneAvatarBakedTexIdsDistinctN :: Word32 -> IO (Int, [LLUUID])
sceneAvatarBakedTexIdsDistinctN lid =
  allocaBytes cSceneObjectSize $ \buf -> do
    n <- sceneGetObjectsBatch [lid] buf 1
    if n > 0 then peekAvatarTexIdsDistinctN buf 0 else pure (0, [])

-- | 'sceneAvatarBakedTexIdsDistinctN' without the census count.
{-# INLINE sceneAvatarBakedTexIdsDistinct #-}
sceneAvatarBakedTexIdsDistinct :: Word32 -> IO [LLUUID]
sceneAvatarBakedTexIdsDistinct lid = snd <$> sceneAvatarBakedTexIdsDistinctN lid

-- | ★ BATCHHYD rung (2026-09-06): the batched sibling of 'sceneAvatarBakedTexIds'.
-- ONE scene_get_objects_batch per chunk (one scene shared_lock, one id-array
-- marshal, one out-buffer) over a whole lid set, instead of one per part.
-- Returns (localId, orderedTexIds) pairs in NO particular order — key on them.
--
-- WHY KEYED BY THE RECORD, NOT THE INPUT INDEX: the engine batch COMPACTS — it
-- skips not-found and returns a count, so out[i] does NOT align with ids[i]
-- (scene_object_manager.h:420; getObjectsBatch walks ids in order and writes
-- only the found ones). Each record's own localId (offset 0 — the same read
-- 'peekSceneObjectSlim' makes) is the key. A lid absent from the store at batch
-- time is simply absent from the result.
--
-- BYTE-IDENTITY: each record's id list is read by the SAME 'peekAvatarTexIds'
-- the per-part call uses (textureIDs[0..texIdCount) @121+j*16), so for a given
-- record the pair's list is exactly what 'sceneAvatarBakedTexIds lid' returns —
-- same values, same order. The two differ only in WHEN the record is
-- snapshotted (one lock-hold per chunk vs one per part).
--
-- Chunking bounds the out-buffer (chunk*2633 B; 256 -> ~674 KB, one allocaBytes
-- reused across chunks) and the per-lock memcpy the UDP writer (unique_lock)
-- waits behind. Every ByteString is copied out (packCStringLen) inside the
-- alloca scope; nothing retains the buffer.
--
-- READY-DEDUP: this is 'sceneAvatarBakedTexIdsBatchWith' at the raw peek; the
-- shipped raw path is unchanged. The fold's pre-pass picks the DISTINCT peek
-- ('peekAvatarTexIdsDistinctN') through the generalised form below.
{-# INLINE sceneAvatarBakedTexIdsBatch #-}
sceneAvatarBakedTexIdsBatch :: Int -> [Word32] -> IO [(Word32, [LLUUID])]
sceneAvatarBakedTexIdsBatch = sceneAvatarBakedTexIdsBatchWith peekAvatarTexIds

-- | The batch, generalised over the per-record peek: the SAME engine call
-- sequence, chunking, buffer scope and record keying as
-- 'sceneAvatarBakedTexIdsBatch'; only what is read out of each resident record
-- is the caller's choice (raw list, distinct list, distinct list + slot count).
-- Every peek runs inside the alloca scope; nothing retains the buffer.
{-# INLINE sceneAvatarBakedTexIdsBatchWith #-}
sceneAvatarBakedTexIdsBatchWith
  :: (Ptr CSceneObject -> Int -> IO a)   -- ^ per-record peek (slot i of the out-buffer)
  -> Int -> [Word32] -> IO [(Word32, a)]
sceneAvatarBakedTexIdsBatchWith peekRec chunk0 lids
  | null lids = pure []
  | otherwise = allocaBytes (cap * cSceneObjectSize) $ \buf -> goChunks buf lids []
  where
    cap = max 1 (min chunk0 (length lids))
    goChunks _   []  acc = pure acc
    goChunks buf xs  acc = do
      let (now, rest) = splitAt cap xs
      n <- sceneGetObjectsBatch now buf (fromIntegral cap)
      acc' <- goRecs buf 0 (fromIntegral n) acc
      goChunks buf rest acc'
    goRecs buf !i !n acc
      | i >= n    = pure acc
      | otherwise = do
          lid <- peekByteOff buf (i * cSceneObjectSize) :: IO Word32
          r   <- peekRec buf i
          goRecs buf (i + 1) n ((lid, r) : acc)

-- ================================================================
-- Sub-struct conversions
-- ================================================================

{-# INLINE volumeToC #-}
volumeToC :: VolumeParams -> CVolumeParams
volumeToC v = CVolumeParams
  { cvpPathCurve       = vpPathCurve v
  , cvpProfileCurve    = vpProfileCurve v
  , cvpPathBegin       = vpPathBegin v
  , cvpPathEnd         = vpPathEnd v
  , cvpPathScaleX      = vpPathScaleX v
  , cvpPathScaleY      = vpPathScaleY v
  , cvpPathShearX      = fromIntegral (vpPathShearX v)
  , cvpPathShearY      = fromIntegral (vpPathShearY v)
  , cvpPathTwist       = fromIntegral (vpPathTwist v)
  , cvpPathTwistBegin  = fromIntegral (vpPathTwistBegin v)
  , cvpPathRadiusOffset = fromIntegral (vpPathRadiusOffset v)
  , cvpPathTaperX      = fromIntegral (vpPathTaperX v)
  , cvpPathTaperY      = fromIntegral (vpPathTaperY v)
  , cvpPathRevolutions = vpPathRevolutions v
  , cvpPathSkew        = fromIntegral (vpPathSkew v)
  , cvpProfileBegin    = vpProfileBegin v
  , cvpProfileEnd      = vpProfileEnd v
  , cvpProfileHollow   = vpProfileHollow v
  }

{-# INLINE cToVolume #-}
cToVolume :: CVolumeParams -> VolumeParams
cToVolume c = VolumeParams
  { vpPathCurve       = cvpPathCurve c
  , vpProfileCurve    = cvpProfileCurve c
  , vpPathBegin       = cvpPathBegin c
  , vpPathEnd         = cvpPathEnd c
  , vpPathScaleX      = cvpPathScaleX c
  , vpPathScaleY      = cvpPathScaleY c
  , vpPathShearX      = fromIntegral (cvpPathShearX c)
  , vpPathShearY      = fromIntegral (cvpPathShearY c)
  , vpPathTwist       = fromIntegral (cvpPathTwist c)
  , vpPathTwistBegin  = fromIntegral (cvpPathTwistBegin c)
  , vpPathRadiusOffset = fromIntegral (cvpPathRadiusOffset c)
  , vpPathTaperX      = fromIntegral (cvpPathTaperX c)
  , vpPathTaperY      = fromIntegral (cvpPathTaperY c)
  , vpPathRevolutions = cvpPathRevolutions c
  , vpPathSkew        = fromIntegral (cvpPathSkew c)
  , vpProfileBegin    = cvpProfileBegin c
  , vpProfileEnd      = cvpProfileEnd c
  , vpProfileHollow   = cvpProfileHollow c
  }

{-# INLINE textureEntryToC #-}
textureEntryToC :: LLTextureEntry -> CTextureEntry
textureEntryToC te = CTextureEntry
  { cteID        = uuidBytes (teID te)
  , cteColorR    = teColorR te
  , cteColorG    = teColorG te
  , cteColorB    = teColorB te
  , cteColorA    = teColorA te
  , cteScaleS    = teScaleS te
  , cteScaleT    = teScaleT te
  , cteOffsetS   = teOffsetS te
  , cteOffsetT   = teOffsetT te
  , cteRotation  = teRotation te
  , cteBump      = teBump te
  , cteMediaFlags = teMediaFlags te
  , cteGlow      = teGlow te
  , cteMaterialID = uuidBytes (teMaterialID te)
  }

{-# INLINE cToTextureEntry #-}
cToTextureEntry :: CTextureEntry -> LLTextureEntry
cToTextureEntry c = LLTextureEntry
  { teID        = LLUUID (cteID c)
  , teColorR    = cteColorR c
  , teColorG    = cteColorG c
  , teColorB    = cteColorB c
  , teColorA    = cteColorA c
  , teScaleS    = cteScaleS c
  , teScaleT    = cteScaleT c
  , teOffsetS   = cteOffsetS c
  , teOffsetT   = cteOffsetT c
  , teRotation  = cteRotation c
  , teBump      = cteBump c
  , teMediaFlags = cteMediaFlags c
  , teGlow      = cteGlow c
  , teMaterialID = LLUUID (cteMaterialID c)
  }

-- ================================================================
-- FFI imports
-- ================================================================

-- Size verification
foreign import ccall "scene_sizeof_object"
  sceneSizeofObject :: IO Word32
foreign import ccall "scene_sizeof_texture_entry"
  sceneSizeofTextureEntry :: IO Word32
foreign import ccall "scene_sizeof_volume_params"
  sceneSizeofVolumeParams :: IO Word32

-- Write operations
foreign import ccall "scene_insert"
  c_scene_insert :: Ptr CSceneObject -> IO ()
foreign import ccall "scene_restore_cached_attachment"
  c_scene_restore_cached_attachment :: Ptr CSceneObject -> Ptr Word8 -> IO Word32
foreign import ccall "scene_cached_attachment_epoch"
  sceneCachedAttachmentEpoch :: IO Word64
foreign import ccall "scene_expire_cached_attachment"
  c_scene_expire_cached_attachment :: Ptr Word8 -> Word64 -> IO Word32
foreign import ccall "scene_remove"
  c_scene_remove :: Word32 -> IO ()
foreign import ccall "scene_remove_batch"
  c_scene_remove_batch :: Ptr Word32 -> Word32 -> IO ()
foreign import ccall "scene_update_terse"
  c_scene_update_terse :: Word32
    -> Float -> Float -> Float    -- pos
    -> Float -> Float -> Float    -- vel
    -> Float -> Float -> Float -> Float  -- rot (quaternion)
    -> Float -> Float -> Float    -- angvel
    -> IO ()
foreign import ccall "scene_update_sound"
  c_scene_update_sound :: Ptr Word8 -> Ptr Word8
    -> Float -> Word8 -> Float -> IO ()
foreign import ccall "scene_update_sound_gain"
  c_scene_update_sound_gain :: Ptr Word8 -> Float -> IO ()
foreign import ccall "scene_update_gltf_override"
  c_scene_update_gltf_override :: Word32 -> Word8 -> Ptr Word8 -> IO ()
foreign import ccall "scene_update_gltf_override_factors"
  c_scene_update_gltf_override_factors :: Word32 -> Word8 -> Word8
    -> Float -> Float -> Float -> Float -> Word8 -> Float -> Word8
    -> Float -> Float -> Float -> Float -> Float -> IO ()
foreign import ccall "scene_clear"
  c_scene_clear :: IO ()

sceneClear :: IO ()
sceneClear = withHomeSceneOp HomeSceneClear c_scene_clear

-- Read operations
foreign import ccall "scene_get_generation"
  sceneGetGeneration :: IO Word64
foreign import ccall "scene_get_transform_generation"
  sceneGetTransformGeneration :: IO Word64
-- Structural churn signal — bumps ONLY on object add/remove/removeBatch/clear/reparent
-- (NOT terse-move, NOT content updates). The exact invalidation for the frustum
-- membership-reuse gate (MeshEviction.hs): membership can change only when the scene
-- POPULATION changes. Symbol already in the shipped DLL (export ordinal 334) — no rebuild.
foreign import ccall "scene_get_struct_generation"
  sceneGetStructGeneration :: IO Word64
foreign import ccall "scene_get_count"
  sceneGetCount :: IO Word32
foreign import ccall "scene_get_store_orphans"
  c_scene_get_store_orphans :: Ptr CSceneOrphan -> Word32 -> IO Word32
foreign import ccall "scene_get_nearby_objects"
  c_scene_get_nearby_objects :: Float -> Float -> Float -> Float
    -> Ptr CSceneObject -> Word32 -> IO Word32

-- | [SNAP-SPLIT rung-2b] read-AND-RESET the getNearbyObjects P1/P2/P3 accumulators
-- (already-exported diagnostic — no engine rebuild). Returns
-- (lockWaitTotMs, lockWaitMaxMs, p1TotMs, p2TotMs, p3TotMs, bodyMaxMs, calls).
-- Bracket a single query with two calls (first resets, second reads the deltas) on
-- the render thread — the only getNearbyObjects caller between the two points — to
-- isolate that query's membership (P1+P2) vs 45 MB copy (P3) split.
foreign import ccall "scene_get_nearby_perf"
  c_scene_get_nearby_perf :: Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double
    -> Ptr Double -> Ptr Double -> Ptr Word32 -> IO ()

sceneGetNearbyPerf :: IO (Double, Double, Double, Double, Double, Double, Word32)
sceneGetNearbyPerf =
  alloca $ \pLwT -> alloca $ \pLwM -> alloca $ \pP1 -> alloca $ \pP2 ->
  alloca $ \pP3 -> alloca $ \pBody -> alloca $ \pCalls -> do
    c_scene_get_nearby_perf pLwT pLwM pP1 pP2 pP3 pBody pCalls
    lwt <- peek pLwT; lwm <- peek pLwM
    p1 <- peek pP1;  p2 <- peek pP2;  p3 <- peek pP3
    body <- peek pBody; calls <- peek pCalls
    pure (lwt, lwm, p1, p2, p3, body, calls)

-- | Authoritative store-resident orphan census.  The returned total is not
-- clipped by sampleCap; only the identity sample list is bounded.
sceneGetStoreOrphans :: Word32 -> IO (Word32, [CSceneOrphan])
sceneGetStoreOrphans sampleCap
  | sampleCap == 0 = do
      total <- c_scene_get_store_orphans nullPtr 0
      pure (total, [])
  | otherwise =
      allocaArray (fromIntegral sampleCap) $ \buf -> do
        total <- c_scene_get_store_orphans buf sampleCap
        let n = min total sampleCap
        rows <- mapM (peekElemOff buf) [0 .. fromIntegral n - 1 :: Int]
        pure (total, rows)

-- Camera structs are naturally aligned (24/36 bytes), NOT pack(1).
foreign import ccall safe "scene_camera_probe"
  sceneCameraProbe :: Ptr Float -> Ptr Float -> Ptr () -> Ptr () -> IO Word8
foreign import ccall safe "scene_camera_probe_set_draw_distance"
  sceneCameraProbeSetDrawDistance :: Float -> IO ()

foreign import ccall "scene_get_object"
  c_scene_get_object :: Word32 -> Ptr CSceneObject -> IO Word8
foreign import ccall "scene_get_objects_batch"
  c_scene_get_objects_batch :: Ptr Word32 -> Word32 -> Ptr CSceneObject -> Word32 -> IO Word32
-- Scene-graph→C++ migration B1 (additive keystone): enumerate root avatars +
-- BFS an attachment subtree. The child query filters state>0 C++-side (matching
-- the Haskell shelterSelf root-attachment predicate). Out-buffer + count, same
-- as the siblings above. Nothing consumes these yet (B2/B3 repoint the readers).
foreign import ccall "scene_get_avatars"
  c_scene_get_avatars :: Ptr CSceneObject -> Word32 -> IO Word32
foreign import ccall "scene_get_children"
  c_scene_get_children :: Word32 -> Ptr CSceneObject -> Word32 -> IO Word32
foreign import ccall "scene_get_changes_since"
  c_scene_get_changes_since :: Word64 -> Ptr Word32 -> Ptr Word32
    -> Word32 -> Ptr Word32 -> Ptr Word32 -> IO Word8
foreign import ccall "scene_find_by_uuid"
  c_scene_find_by_uuid :: Ptr Word8 -> IO Word32
foreign import ccall "scene_get_avatar_closure"
  c_scene_get_avatar_closure :: Ptr Word8 -> Word32 -> Word8
    -> Ptr CSceneObject -> Word32
    -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word64
    -> IO Word32
foreign import ccall "scene_part_shelter_refresh"
  c_scene_part_shelter_refresh :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall "scene_part_shelter_arm"
  c_scene_part_shelter_arm :: Ptr Word8 -> IO Word32
foreign import ccall "scene_part_shelter_is_synthetic"
  c_scene_part_shelter_is_synthetic :: Word32 -> IO Word8
foreign import ccall "scene_part_shelter_tick"
  scenePartShelterTick :: IO ()
foreign import ccall "scene_update_texture_ids"
  c_scene_update_texture_ids :: Ptr Word8 -> Ptr Word8 -> Word8 -> IO ()
foreign import ccall "scene_update_face_data"
  c_scene_update_face_data :: Ptr Word8 -> Ptr CTextureEntry -> Word8 -> IO ()

-- C++ transform resolve (cpp-scene-graph SLICE 1+2). Plain (safe) ccall — the
-- resolve does std::vector/unordered_map allocation + a recursive parent walk
-- (not trivially fast), so a safe call is correct (an unsafe call must not
-- block/allocate heavily). Reads the EXACT snapshot Haskell passes (nearbyBuf),
-- applies angVel (self-excluded by selfUUID), composes attachments against the
-- packed per-avatar joint world-matrices (avatarLids/jointMats/nAvatars),
-- writes OutXform rows.
foreign import ccall "scene_resolve_transforms"
  c_scene_resolve_transforms
    :: Ptr ResolveInput   -- in (compact marshal)
    -> Word32             -- count
    -> Ptr Word8          -- selfUUID (16 bytes)
    -> Float              -- angvelTime
    -> Ptr Word32         -- avatarLids (nAvatars)
    -> Ptr Float          -- jointMats (nAvatars * NJ * 16)
    -> Word32             -- nAvatars
    -> Ptr OutXform       -- out
    -> Word32             -- maxOut
    -> IO Word32          -- rows written
-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-2 — the caller-state resolve surface (the SHADOW)
-- ---------------------------------------------------------------------------
-- Full contract in engine/scene_resolve.h's INC-2 block. The one-line version:
-- these are 'scene_resolve_transforms' / the ordered-visible readback / the
-- freshness gen, bound to a CALLER-OWNED 'CullState' ('scene_cull_state_create')
-- instead of the engine's render-thread instance — so the SDB worker can run the
-- C++ resolve without touching g_render and without ever dereferencing a palette
-- buffer (its joint mats come from the INC-1 ring slot it CLAIMED).
--
-- In INC-2 these drive NOTHING. The worker runs them in shadow on a sampled
-- cadence, compares against the Haskell resolve, and discards. They exist to
-- MEASURE the engine resolve so INC-3's go/no-go stops being a guess.
--
-- SAFE (not 'unsafe') ccalls, matching 'c_scene_resolve_transforms' above and for
-- the same reason: the resolve does std::vector/unordered_map allocation plus a
-- recursive parent walk over ~21 k rows, which an unsafe call must not do (it
-- would block a whole capability's scheduler for the duration). The readback
-- allocates + stable_sorts ~14 k indices, same argument.

-- | Resolve into the CALLER'S 'CullState'. Identical contract to
-- 'c_scene_resolve_transforms' except for which state it fills. Returns the
-- emitted row count, or 'resolveExBailSentinel' when the handle is null (or is
-- the render instance, which the engine refuses).
foreign import ccall "scene_resolve_transforms_ex"
  c_scene_resolve_transforms_ex
    :: Ptr ()             -- st (scene_cull_state_create handle)
    -> Ptr ResolveInput   -- in (compact marshal)
    -> Word32             -- count
    -> Ptr Word8          -- selfUUID (16 bytes)
    -> Float              -- angvelTime
    -> Ptr Word32         -- avatarLids (INC-1 claimed slot)
    -> Ptr Float          -- jointMats (INC-1 claimed slot, nAvatars * NJ * 16)
    -> Word32             -- nAvatars (0 => rest-pose only; a LEGAL snapshot)
    -> Ptr OutXform       -- out
    -> Word32             -- maxOut
    -> IO Word32          -- rows written, or the bail sentinel

-- | Nearest-first visible readback from the CALLER'S state. ⚠ Reads that state's
-- @thisVis@ as INPUT INDICES (the 'scene_cull_order_state' scratch contract), NOT
-- as localIds — see the engine header. Must be called AFTER
-- 'c_scene_resolve_transforms_ex' + 'cullOrderState' on the SAME state for the
-- SAME frame. Returns the TRUE nVis (caller treats @nVis > maxOut@ as a cap hit),
-- or 'resolveExBailSentinel'.
foreign import ccall "scene_resolve_get_ordered_visible_ex"
  c_scene_resolve_get_ordered_visible_ex
    :: Ptr ()             -- st
    -> Ptr OutXform       -- out
    -> Word32             -- maxOut
    -> IO Word32          -- TRUE nVis, or the bail sentinel

-- | The caller state's resolve freshness generation (bumped on every
-- 'c_scene_resolve_transforms_ex' entry, early-outs included). Printed by the
-- shadow so "the resolve actually ran this sample" is witnessed rather than
-- inferred from a nonzero row count; INC-4 gates its transform read-through on it.
-- 'unsafe' is correct here — it is a single field read.
foreign import ccall unsafe "scene_resolve_gen_ex"
  c_scene_resolve_gen_ex :: Ptr () -> IO Word64

-- INC-2 boot skew gate — see 'verifySceneSizes'. FROZEN at 1.
foreign import ccall "scene_resolve_ex_abi"
  sceneResolveExAbi :: IO Word32

-- | The scene_resolve_*_ex contract version this build was written against.
-- FROZEN; a contract change takes the NEXT integer, never a re-purposed 0/1.
-- SEPARATE from the cull/joint-snapshot tokens on purpose: they version
-- independently, and one shared token would let a change to either silently
-- disarm the other.
resolveExAbiExpected :: Word32
resolveExAbiExpected = 1

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-4 — the DRAW BIND
-- ---------------------------------------------------------------------------
-- Full contract in engine/scene_resolve.h's INC-4 block. The one-line version:
-- INC-3 moved the production resolve onto the worker's 'CullState', which left
-- the C++ draw builder's @xformFresh@ gate permanently FALSE — it has been
-- recomputing every object's transform from the engine-stored rotation while the
-- authoritative row sat in the worker's state and was re-boxed into 16 boxed
-- Floats per visible row for a consumer that never read them. These exports let
-- the RENDER thread name the (state, gen) the bundle it is drawing was published
-- at; the two exports the draw builder already calls answer against that binding,
-- so @draw_builder.cpp@ is untouched and the boxing dies.

-- | Bind the 'CullState' + generation whose transforms the CURRENT frame is drawn
-- against. 'nullPtr' CLEARS (restoring exact pre-INC-4 g_render behaviour for that
-- frame: Nothing-bundle frames, worker-bail frames, the @=0@ opt-out).
-- RENDER-THREAD ONLY. 'unsafe' is correct: two pointer-sized stores.
foreign import ccall unsafe "scene_resolve_bind_draw_state"
  c_scene_resolve_bind_draw_state :: Ptr () -> Word64 -> IO ()

-- | What the render thread currently has bound. The WORKER reads this to take the
-- OTHER half of the ping-pong pair, so the state it is about to clear and refill
-- is never the one being read this frame.
foreign import ccall unsafe "scene_resolve_draw_bound_state"
  c_scene_resolve_draw_bound_state :: IO (Ptr ())

-- | Witness readback. First out-param = lookups REJECTED because the bound
-- state's gen had already moved on (a writer caught mid-frame — nonzero on a
-- settled leg is INC-4's revert condition). Second = lookups SERVED from the
-- binding, i.e. the direct evidence the read-through drew the frame.
foreign import ccall unsafe "scene_resolve_bind_stats"
  c_scene_resolve_bind_stats :: Ptr Word64 -> Ptr Word64 -> IO ()

-- | Caller-state transform lookup — the @_ex@ twin of @scene_resolve_lookup_xform@,
-- sharing its one body. INC-4's ORACLE reads it: the worker samples the mm it just
-- published out of its OWN state on its OWN thread and compares it against a
-- Haskell 'buildObjectDrawAnimated' recompute at EPS=0. Returns 1 + fills the
-- out-buffers when present, else 0.
foreign import ccall unsafe "scene_resolve_lookup_xform_ex"
  c_scene_resolve_lookup_xform_ex
    :: Ptr ()      -- st
    -> Word32      -- localId
    -> Ptr Float   -- mmOut (column-major 16; may be null)
    -> Ptr Float   -- wcOut (3; may be null)
    -> Ptr Float   -- wrOut (1; may be null)
    -> IO Int32    -- 1 = present, 0 = absent (caller recomputes)

-- INC-4 boot skew gate — see 'verifySceneSizes'. FROZEN at 1.
foreign import ccall "scene_resolve_bind_abi"
  sceneResolveBindAbi :: IO Word32

-- | The @scene_resolve_bind_*@ contract version this build was written against.
-- FROZEN; a contract change takes the NEXT integer. SEPARATE from
-- 'resolveExAbiExpected' on purpose — one shared token would let a change to
-- either contract silently disarm the other.
resolveBindAbiExpected :: Word32
resolveBindAbiExpected = 1

-- | The per-call BAIL SENTINEL the @_ex@ exports return on a null / render-state
-- handle. Deliberately NOT 0: a 0 return is indistinguishable from a legitimately
-- empty frame, and the caller would consume an empty result as a correct one.
-- 0xFFFFFFFF exceeds any possible @maxOut@, so it lands in the caller's EXISTING
-- cap-hit branch — discard, fall back, counted.
resolveExBailSentinel :: Word32
resolveExBailSentinel = 0xFFFFFFFF

foreign import ccall "scene_resolve_sizeof_outxform"
  sceneResolveSizeofOutXform :: IO Word32
foreign import ccall "scene_resolve_sizeof_resolveinput"
  sceneResolveSizeofResolveInput :: IO Word32

-- engine-owned-draw SLICE 1: cull-snapshot sizeof guard + readback getter.
-- The getter copies the last resolve's cull rows for the EPS=0 oracle; nothing
-- in the draw path consumes the snapshot yet (zero behavior change).
foreign import ccall "scene_resolve_sizeof_resolvedcull"
  sceneResolveSizeofResolvedCull :: IO Word32

-- cullSort RELOCATION INC-1 boot skew gate — see 'verifySceneSizes'. FROZEN at 1.
foreign import ccall "scene_cull_order_abi"
  sceneCullOrderAbi :: IO Word32

-- | The scene_cull_order_rows contract version this build was written against.
-- FROZEN: a contract change takes the NEXT integer, never a re-purposed 0/1.
cullOrderAbiExpected :: Word32
cullOrderAbiExpected = 1

-- cullSort RELOCATION INC-5 boot skew gate. A SEPARATE frozen token from
-- 'cullOrderAbiExpected' on purpose: the caller-buffer contract
-- (scene_cull_order_rows) and the engine-resident-state contract
-- (scene_cull_state_* / scene_cull_order_state) version INDEPENDENTLY, and
-- sharing one token would make a change to either silently disarm the other.
foreign import ccall "scene_cull_state_abi"
  sceneCullStateAbi :: IO Word32

-- | The scene_cull_state_* / scene_cull_order_state contract version this build
-- was written against. FROZEN; a contract change takes the NEXT integer.
cullStateAbiExpected :: Word32
cullStateAbiExpected = 1
foreign import ccall "scene_resolve_get_cull"
  c_scene_resolve_get_cull
    :: Ptr ResolvedCull   -- out
    -> Word32             -- maxOut
    -> IO Word32          -- rows available (== last resolve's emitted count)

-- SLICE-2 boot handshake: register the attachmentJointIndices CAF so C++ can
-- map global joint index -> per-avatar jointMats slot. Returns NJ.
foreign import ccall "scene_resolve_set_attachment_joints"
  c_scene_resolve_set_attachment_joints
    :: Ptr Int32          -- jointIdxs (NJ global joint indices)
    -> Word32             -- n (NJ)
    -> IO Word32          -- recorded NJ
foreign import ccall "scene_resolve_num_attach_joints"
  sceneResolveNumAttachJoints :: IO Word32

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-1 — the engine-owned joint snapshot (PALETTE SAFETY)
-- ---------------------------------------------------------------------------
-- Full contract in engine/scene_resolve.h's INC-1 block. The one-line version:
-- the RENDER thread publishes a deep copy of the per-avatar joint world-matrices
-- into an engine-resident 3-slot ring, at the exact program point
-- 'snapshotJointLookup' reads the wmBufs today; the SDB WORKER claims a slot for
-- one bundle build. The worker never dereferences a palette pointer, so
-- CLAUDE.md's render-thread-frees rule holds vacuously.
--
-- 'unsafe' on all three: each is a bounded memcpy loop / two atomics with no
-- callback into the RTS, and publish sits on the render thread's per-frame path
-- where a safe-call thunk would cost more than the gather.

-- | RENDER THREAD ONLY. Deep-copies the joint mats of @n@ candidate avatars into
-- a free ring slot. Returns the slot published into (0xFFFFFFFF if the boot
-- handshake has not run); writes the running claim-exclusion counter through the
-- last argument. @n == 0@ is a legal snapshot, not a bail. Each avatar's root lift
-- is added to the z of its copied joints (Viewer.Avatar.RootLift).
foreign import ccall unsafe "scene_joint_snapshot_publish"
  c_scene_joint_snapshot_publish
    :: Ptr Word32          -- avatarLids (n)
    -> Ptr (Ptr Float)     -- wmBufs (n; NULL entry => avatar omitted)
    -> Ptr Float           -- root lifts dz (n, metres; NULL => 0 for all)
    -> Word32              -- n
    -> Ptr Word32          -- out: slotReuseN (running counter)
    -> IO Word32           -- published slot

-- | WORKER ONLY. Claims the last-published slot for one build. Returns the mats
-- base pointer (nullPtr => no snapshot this build, never a torn read).
foreign import ccall unsafe "scene_joint_snapshot_acquire"
  c_scene_joint_snapshot_acquire
    :: Ptr Word32          -- out: n avatars
    -> Ptr (Ptr Word32)    -- out: the slot's lids array
    -> Ptr Word32          -- out: release token
    -> IO (Ptr Float)      -- mats base (nullPtr => nothing claimed)

-- | WORKER ONLY. Releases a claim. CAS inside, so a stale token cannot clear a
-- newer claim; a no-op for 'jointSnapTokNone'.
foreign import ccall unsafe "scene_joint_snapshot_release"
  c_scene_joint_snapshot_release :: Word32 -> IO ()

-- | RENDER THREAD ONLY. INTENT PACING: 1 if this frame should publish (the worker
-- has an outstanding declaration, or @eager@ forces it), 0 if the pacing skips it.
-- Asked BEFORE the render-side candidate walk, because that walk — not the memcpy —
-- is what publish actually costs. Contract in engine/scene_resolve.h.
foreign import ccall unsafe "scene_joint_snapshot_should_publish"
  c_scene_joint_snapshot_should_publish
    :: Word32              -- eager (OPENGIRL_JOINTSNAP_EAGER=1 => always publish)
    -> Ptr Word32          -- out: running pacedSkipN
    -> IO Word32           -- 1 = publish this frame, 0 = paced skip

-- | WORKER ONLY. Declare that a fresh snapshot will be wanted for the NEXT build.
-- Called right after 'c_scene_joint_snapshot_acquire'; one declaration buys exactly
-- one publish, which is what makes publish cadence == BUILD cadence.
foreign import ccall unsafe "scene_joint_snapshot_intent"
  c_scene_joint_snapshot_intent :: IO ()

-- | The INC-1 DLL-skew gate. A DLL built before these exports exist fails at LOAD
-- (0xC0000139); a DLL whose contract moved reports a different integer HERE.
foreign import ccall "scene_joint_snapshot_abi"
  sceneJointSnapshotAbi :: IO Word32

-- | The scene_joint_snapshot_* contract version this build was written against.
-- FROZEN; a contract change takes the NEXT integer, never a re-purposed one.
-- 1 = the pre-pacing contract (publish/acquire/release/abi).
-- 2 = intent pacing (adds should_publish + intent).
-- 3 = publish takes each avatar's root lift.
jointSnapshotAbiExpected :: Word32
jointSnapshotAbiExpected = 3

-- | The "nothing claimed" token (mirrors JS_TOK_NONE in scene_resolve.cpp).
jointSnapTokNone :: Word32
jointSnapTokNone = 0xFFFFFFFF

-- ================================================================
-- Haskell-friendly wrappers
-- ================================================================

-- | Insert a SceneObject into the C++ scene graph.
{-# INLINE sceneInsert #-}
sceneInsert :: SceneObject -> IO ()
sceneInsert so = lidCollideNoteInsert (soLocalID so) >> withHomeSceneOp (HomeLocalIDs [soLocalID so, soParentID so])
                   (childSceneInsertRaw so >> publishHoverText so)

foreign import ccall unsafe "scene_set_hover_text"
  c_scene_set_hover_text :: Word32 -> Ptr Word8 -> Word32 -> Word32 -> IO ()

-- | [HOVERTEXT] Publish an update's llSetText to the engine's floating-text table, ONLY when the
-- update carried the Text field (change-driven: object updates are events, never per frame). An
-- empty text clears. The engine draws the table once per frame on the render thread.
publishHoverText :: SceneObject -> IO ()
publishHoverText so = case soHoverText so of
  Nothing -> pure ()
  Just (txt, rgba) -> BSU.unsafeUseAsCStringLen txt $ \(p, n) ->
    c_scene_set_hover_text (soLocalID so) (castPtr p) (fromIntegral n) rgba

childSceneInsertRaw :: SceneObject -> IO ()
childSceneInsertRaw so = allocaBytes cSceneObjectSize $ \ptr -> do
  pokeSceneObject ptr so
  c_scene_insert ptr

-- | PIN_RENDER cache restore. The scene lock makes identity lookup + insertion
-- atomic with destination arrival. A cached copy must never replace a live row.
{-# INLINE sceneRestoreCachedAttachment #-}
sceneRestoreCachedAttachment :: SceneObject -> LLUUID -> IO Word32
sceneRestoreCachedAttachment so (LLUUID parentBs) =
  withHomeSceneOp (HomeLocalIDs [soLocalID so, soParentID so]) $
    allocaBytes cSceneObjectSize $ \ptr -> do
      pokeSceneObject ptr so
      BSU.unsafeUseAsCStringLen parentBs $ \(parentPtr, _) ->
        c_scene_restore_cached_attachment ptr (castPtr parentPtr)

-- | PIN_RENDER: atomically expire only continuity provenance from this epoch.
-- UUID identity survives relocation; a real row with the same UUID is preserved.
{-# INLINE sceneExpireCachedAttachment #-}
sceneExpireCachedAttachment :: LLUUID -> Word64 -> IO Word32
sceneExpireCachedAttachment (LLUUID uuidBs) epoch =
  withHomeSceneOp (HomeLocalIDs []) $
    BSU.unsafeUseAsCStringLen uuidBs $ \(ptr, _) ->
      c_scene_expire_cached_attachment (castPtr ptr) epoch

-- | Remove a single object by localId.
{-# INLINE sceneRemove #-}
sceneRemove :: Word32 -> IO ()
sceneRemove lid = withHomeSceneOp (HomeLocalIDs [lid]) (c_scene_remove lid)

-- | Remove a batch of objects by localId.
{-# INLINE sceneRemoveBatch #-}
sceneRemoveBatch :: [Word32] -> IO ()
sceneRemoveBatch ids = withHomeSceneOp (HomeLocalIDs ids) (childSceneRemoveBatchRaw ids)

childSceneRemoveBatchRaw :: [Word32] -> IO ()
childSceneRemoveBatchRaw [] = pure ()
childSceneRemoveBatchRaw ids = withArrayLen ids $ \len ptr ->
  c_scene_remove_batch ptr (fromIntegral len)

-- | Terse update: pos/vel/rot/angvel for an existing object.
{-# INLINE sceneUpdateTerse #-}
sceneUpdateTerse :: Word32
                 -> Float -> Float -> Float    -- pos
                 -> Float -> Float -> Float    -- vel
                 -> Float -> Float -> Float -> Float  -- rot
                 -> Float -> Float -> Float    -- angvel
                 -> IO ()
sceneUpdateTerse lid px py pz vx vy vz rx ry rz rw ax ay az =
  withHomeSceneOp (HomeLocalIDs [lid]) (childSceneUpdateTerseRaw lid px py pz vx vy vz rx ry rz rw ax ay az)

childSceneUpdateTerseRaw :: Word32 -> Float -> Float -> Float -> Float -> Float -> Float
                       -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> IO ()
childSceneUpdateTerseRaw = c_scene_update_terse

-- | Update sound fields by fullID (UUID lookup in C++).
{-# INLINE sceneUpdateSound #-}
sceneUpdateSound :: LLUUID -> Maybe LLUUID -> Float -> Word8 -> Float -> IO ()
sceneUpdateSound (LLUUID fidBs) mSndId gain flags radius =
  BSU.unsafeUseAsCStringLen fidBs $ \(fidPtr, _) ->
    case mSndId of
      Just (LLUUID sidBs) ->
        BSU.unsafeUseAsCStringLen sidBs $ \(sidPtr, _) ->
          c_scene_update_sound (castPtr fidPtr) (castPtr sidPtr) gain flags radius
      Nothing ->
        c_scene_update_sound (castPtr fidPtr) nullPtr gain flags radius

-- | Update sound gain only by fullID.
{-# INLINE sceneUpdateSoundGain #-}
sceneUpdateSoundGain :: LLUUID -> Float -> IO ()
sceneUpdateSoundGain (LLUUID fidBs) gain =
  BSU.unsafeUseAsCStringLen fidBs $ \(fidPtr, _) ->
    c_scene_update_sound_gain (castPtr fidPtr) gain

-- | Update GLTF override for a face on an object.
{-# INLINE sceneUpdateGLTFOverride #-}
sceneUpdateGLTFOverride :: Word32 -> Word8 -> LLUUID -> IO ()
sceneUpdateGLTFOverride lid face uuid = withHomeSceneOp (HomeLocalIDs [lid]) (childSceneUpdateGLTFOverrideRaw lid face uuid)

-- | [OVR-BC] Per-face glTF override factors: mask (1 bc, 2 am, 4 ac, 8 ds; 0 = clear the
-- face), base colour RGBA (linear), alpha mode, alpha cutoff, double-sided;
-- [OVR-MRE] mask 16 mf, 32 rf, 64 ec: metallic, roughness, emissive RGB.
{-# INLINE sceneUpdateGLTFOverrideFactors #-}
sceneUpdateGLTFOverrideFactors :: Word32 -> Word8 -> Word8 -> Float -> Float -> Float -> Float
                               -> Word8 -> Float -> Word8
                               -> Float -> Float -> Float -> Float -> Float -> IO ()
sceneUpdateGLTFOverrideFactors lid face mask r g b a am ac ds mf rf er eg eb =
  withHomeSceneOp (HomeLocalIDs [lid])
    (c_scene_update_gltf_override_factors lid face mask r g b a am ac ds mf rf er eg eb)

childSceneUpdateGLTFOverrideRaw :: Word32 -> Word8 -> LLUUID -> IO ()
childSceneUpdateGLTFOverrideRaw lid face (LLUUID uBs) =
  BSU.unsafeUseAsCStringLen uBs $ \(uPtr, _) ->
    c_scene_update_gltf_override lid face (castPtr uPtr)

-- | Get nearby objects into a pre-allocated buffer.
-- Returns the count of objects written.
{-# INLINE sceneGetNearbyObjects #-}
sceneGetNearbyObjects :: Float -> Float -> Float -> Float
                      -> Ptr CSceneObject -> Word32 -> IO Word32
sceneGetNearbyObjects = c_scene_get_nearby_objects

-- | Get a single object by localId. Returns Nothing if not found.
{-# INLINE sceneGetObject #-}
sceneGetObject :: Word32 -> IO (Maybe CSceneObject)
sceneGetObject lid = allocaBytes cSceneObjectSize $ \ptr -> do
  found <- c_scene_get_object lid ptr
  if found /= 0
    then Just <$> peek ptr
    else pure Nothing

-- | [DL-1b] One object by localId into a stack buffer, then a reader of the caller's choice runs
-- on that buffer while it is live (e.g. 'peekParentView', or both readers in ONE read for the
-- DL-1b oracle). Same safe import and buffer as 'sceneGetObject'; no new FFI.
{-# INLINE sceneWithObject #-}
sceneWithObject :: Word32 -> (Ptr CSceneObject -> IO a) -> IO (Maybe a)
sceneWithObject lid k = allocaBytes cSceneObjectSize $ \ptr -> do
  found <- c_scene_get_object lid ptr
  if found /= 0
    then Just <$> k ptr
    else pure Nothing

-- | Batch fetch objects by localId. Returns list of (localId, CSceneObject).
{-# INLINE sceneGetObjectsBatch #-}
sceneGetObjectsBatch :: [Word32] -> Ptr CSceneObject -> Word32 -> IO Word32
sceneGetObjectsBatch [] _ _ = pure 0
sceneGetObjectsBatch ids outBuf maxOut =
  withArrayLen ids $ \len idsPtr ->
    c_scene_get_objects_batch idsPtr (fromIntegral len) outBuf maxOut

-- | Scene-graph→C++ migration B1: enumerate all ROOT avatars (pcode==47 &&
-- parentId==0) from the C++ store, decoded to SceneObjects via cToSceneObject.
-- Mirrors the Haskell snapshotAll avatar predicate. Allocates its own
-- out-buffer (caller passes the cap = expected max root-avatar count).
{-# INLINE sceneGetAvatars #-}
sceneGetAvatars :: Word32 -> IO [CSceneObject]
sceneGetAvatars maxOut
  | maxOut == 0 = pure []
  | otherwise =
      allocaBytes (fromIntegral maxOut * cSceneObjectSize) $ \buf -> do
        n <- c_scene_get_avatars buf maxOut
        mapM (peekElemOff buf) [0 .. fromIntegral n - 1 :: Int]

-- | Scene-graph→C++ migration B1: BFS the attachment subtree rooted at
-- parentLid, child-filtered C++-side by (parentId==parent && state>0). Decoded
-- to SceneObjects. Allocates its own out-buffer (caller passes the cap).
{-# INLINE sceneGetChildren #-}
sceneGetChildren :: Word32 -> Word32 -> IO [CSceneObject]
sceneGetChildren parentLid maxOut
  | maxOut == 0 = pure []
  | otherwise =
      allocaBytes (fromIntegral maxOut * cSceneObjectSize) $ \buf -> do
        n <- c_scene_get_children parentLid buf maxOut
        mapM (peekElemOff buf) [0 .. fromIntegral n - 1 :: Int]

-- | One point-consistent, camera-independent SELF closure.  This is the M30
-- truth surface used by Mission 44a; flags preserve cycle/dangling/truncation
-- rather than silently turning a malformed topology into a smaller avatar.
data AvatarClosureSnapshot = AvatarClosureSnapshot
  { acsRootLid     :: !Word32
  , acsDirectCount :: !Word32
  , acsRequired    :: !Word32
  , acsFlags       :: !Word32
  , acsGeneration  :: !Word64
  , acsRows        :: ![CSceneObject]
  }

{-# INLINE sceneGetAvatarClosure #-}
sceneGetAvatarClosure :: LLUUID -> Word32 -> Bool -> Word32
                      -> IO AvatarClosureSnapshot
sceneGetAvatarClosure (LLUUID uuidBs) expectedLid authOnly cap =
  BSU.unsafeUseAsCStringLen uuidBs $ \(uuidPtr, _) ->
    alloca $ \rootPtr -> alloca $ \directPtr ->
      alloca $ \requiredPtr -> alloca $ \flagsPtr ->
        alloca $ \genPtr ->
          if cap == 0
            then do
              _ <- c_scene_get_avatar_closure (castPtr uuidPtr) expectedLid
                     (if authOnly then 1 else 0) nullPtr 0 rootPtr directPtr
                     requiredPtr flagsPtr genPtr
              AvatarClosureSnapshot <$> peek rootPtr <*> peek directPtr
                <*> peek requiredPtr <*> peek flagsPtr <*> peek genPtr <*> pure []
            -- The public cap is intentionally large enough for pathological
            -- attachment closures.  Allocate it off the native stack: an 8192
            -- row CSceneObject buffer is tens of MiB and must not be an alloca.
            else bracket
                   (mallocBytes (fromIntegral cap * cSceneObjectSize))
                   free $ \buf -> do
              _ <- c_scene_get_avatar_closure (castPtr uuidPtr) expectedLid
                     (if authOnly then 1 else 0) buf cap rootPtr directPtr
                     requiredPtr flagsPtr genPtr
              root <- peek rootPtr
              direct <- peek directPtr
              required <- peek requiredPtr
              flags <- peek flagsPtr
              generation <- peek genPtr
              rows <- mapM (peekElemOff buf)
                        [0 .. fromIntegral (min required cap) - 1 :: Int]
              pure AvatarClosureSnapshot
                { acsRootLid = root, acsDirectCount = direct
                , acsRequired = required, acsFlags = flags
                , acsGeneration = generation, acsRows = rows }

{-# INLINE scenePartShelterRefresh #-}
scenePartShelterRefresh :: LLUUID -> Word32 -> IO Word32
scenePartShelterRefresh (LLUUID uuidBs) expectedLid =
  BSU.unsafeUseAsCStringLen uuidBs $ \(uuidPtr, _) ->
    c_scene_part_shelter_refresh (castPtr uuidPtr) expectedLid

{-# INLINE scenePartShelterArm #-}
scenePartShelterArm :: LLUUID -> IO Word32
scenePartShelterArm (LLUUID uuidBs) =
  BSU.unsafeUseAsCStringLen uuidBs $ \(uuidPtr, _) ->
    c_scene_part_shelter_arm (castPtr uuidPtr)

{-# INLINE scenePartShelterIsSynthetic #-}
scenePartShelterIsSynthetic :: Word32 -> IO Bool
scenePartShelterIsSynthetic lid = (/= 0) <$> c_scene_part_shelter_is_synthetic lid

-- | Get changes since a given generation.
-- PIN_SEQ(scene-journal-read): complete IDs or Nothing (overwritten / undersized).
-- Size each lane to the content ring, including bursts larger than 512 IDs.
{-# INLINE sceneGetChangesSince #-}
sceneGetChangesSince :: Word64 -> IO (Maybe ([Word32], [Word32]))
sceneGetChangesSince sinceGen = do
  let maxPerType = 32768
  allocaArray (fromIntegral maxPerType) $ \addedBuf ->
    allocaArray (fromIntegral maxPerType) $ \removedBuf ->
      alloca $ \nAddedPtr ->
        alloca $ \nRemovedPtr -> do
          ok <- c_scene_get_changes_since sinceGen addedBuf removedBuf maxPerType nAddedPtr nRemovedPtr
          if ok /= 0
            then do
              nAdded <- peek nAddedPtr
              nRemoved <- peek nRemovedPtr
              added <- peekArray (fromIntegral nAdded) addedBuf
              removed <- peekArray (fromIntegral nRemoved) removedBuf
              pure (Just (added, removed))
            else pure Nothing

-- | [WORNOFF] the REMOVE lane of the same journal, into two buffers the caller keeps (32,768 numbers each, so no 256 KB
-- a frame on the heap). Nothing = the journal does not reach back that far. PIN_SEQ(scene-journal-read).
{-# INLINE sceneGetRemovedSinceInto #-}
sceneGetRemovedSinceInto :: Ptr Word32 -> Ptr Word32 -> Word64 -> IO (Maybe [Word32])
sceneGetRemovedSinceInto addedBuf removedBuf sinceGen =
  alloca $ \nAddedPtr ->
    alloca $ \nRemovedPtr -> do
      ok <- c_scene_get_changes_since sinceGen addedBuf removedBuf 32768 nAddedPtr nRemovedPtr
      if ok == 0
        then pure Nothing
        else do
          nRemoved <- peek nRemovedPtr
          Just <$> peekArray (fromIntegral nRemoved) removedBuf

-- | COLLECT RIP rung 0 (2026-09-04): the collect's OWN journal cursor read.
-- Same C call as 'sceneGetChangesSince' but the cap is the caller's. Keep the
-- conservative full-buffer refusal too: an older engine may silently truncate
-- at the cap (a truncated dirty set would drop changed objects from the scan).
-- Only the ADD lane is returned: the collect scans lids that are IN nearbyAll,
-- and a removed lid drops at its 'Map.lookup' regardless.
{-# INLINE sceneGetChangesSinceCapped #-}
sceneGetChangesSinceCapped :: Word64 -> Word32 -> IO (Maybe [Word32])
sceneGetChangesSinceCapped sinceGen cap =
  allocaArray (fromIntegral cap) $ \addedBuf ->
    allocaArray (fromIntegral cap) $ \removedBuf ->
      alloca $ \nAddedPtr ->
        alloca $ \nRemovedPtr -> do
          ok <- c_scene_get_changes_since sinceGen addedBuf removedBuf cap nAddedPtr nRemovedPtr
          if ok /= 0
            then do
              nAdded   <- peek nAddedPtr
              nRemoved <- peek nRemovedPtr
              if nAdded >= cap || nRemoved >= cap
                then pure Nothing                       -- buffer full = possibly truncated = overflow
                else Just <$> peekArray (fromIntegral nAdded) addedBuf
            else pure Nothing

-- ================================================================
-- R2 (scSnap, 2026-09-04): the persistent incremental C++ snapshot.
-- scene_snapshot_advance replaces the per-frame wholesale nearby query + Map
-- rebuild in OpenGirl.hs with ONE canonical unique delta (lid-ascending rows +
-- kinds, removed lids) or a replaceAll. Contract, modes, kinds and rails are on
-- the C export in scene_object_manager.h. Import is SAFE (default) like the
-- scene_get_nearby_objects it replaces: the κ path dispatches job_parallel_for
-- and may block on the job gate.
-- ================================================================

-- | CSceneSnapMeta (pack(1), 132 B) — asserted by verifySceneSizes.
cSceneSnapMetaSize :: Int
cSceneSnapMetaSize = 132
-- gen(8)@0 tgen@8 sgen@16 epoch@24 cContent@32 cXform@40 | mode(4)@48 nRows@52
-- nArrived@56 nFull@60 nXform@64 nReplaced@68 nRemoved@72 nMembers@76 nPolicy@80
-- nOracle@84 | anchor(12)@88 | lock1Us@100 lock2Us@104 p2Us@108 p3Us@112 p6Us@116
-- totalUs@120 parallelMask@124 | seamClass@128 replaceAll@129 oracleFrame@130
-- contention@131 = 132

data CSceneSnapMeta = CSceneSnapMeta
  { snapGen, snapTGen, snapSGen, snapEpoch, snapCContent, snapCXform :: !Word64
  , snapMode, snapNRows, snapNArrived, snapNFull, snapNXform, snapNReplaced
  , snapNRemoved, snapNMembers, snapNPolicy, snapNOracle :: !Word32
  , snapAnchorX, snapAnchorY, snapAnchorZ :: !Float
  , snapLock1Us, snapLock2Us, snapP2Us, snapP3Us, snapP6Us, snapTotalUs, snapParallelMask :: !Word32
  , snapSeamClass, snapReplaceAll, snapOracleFrame, snapContention :: !Word8
  } deriving (Show)

instance Storable CSceneSnapMeta where
  sizeOf    _ = cSceneSnapMetaSize
  alignment _ = 1
  peek p = do
    g   <- peekByteOff p 0   :: IO Word64
    tg  <- peekByteOff p 8   :: IO Word64
    sg  <- peekByteOff p 16  :: IO Word64
    ep  <- peekByteOff p 24  :: IO Word64
    cc  <- peekByteOff p 32  :: IO Word64
    cx  <- peekByteOff p 40  :: IO Word64
    md  <- peekByteOff p 48  :: IO Word32
    nr  <- peekByteOff p 52  :: IO Word32
    na  <- peekByteOff p 56  :: IO Word32
    nf  <- peekByteOff p 60  :: IO Word32
    nx  <- peekByteOff p 64  :: IO Word32
    np  <- peekByteOff p 68  :: IO Word32
    nrm <- peekByteOff p 72  :: IO Word32
    nm  <- peekByteOff p 76  :: IO Word32
    npo <- peekByteOff p 80  :: IO Word32
    no  <- peekByteOff p 84  :: IO Word32
    ax  <- peekByteOff p 88  :: IO Float
    ay  <- peekByteOff p 92  :: IO Float
    az  <- peekByteOff p 96  :: IO Float
    l1  <- peekByteOff p 100 :: IO Word32
    l2  <- peekByteOff p 104 :: IO Word32
    p2  <- peekByteOff p 108 :: IO Word32
    p3  <- peekByteOff p 112 :: IO Word32
    p6  <- peekByteOff p 116 :: IO Word32
    tt  <- peekByteOff p 120 :: IO Word32
    pm  <- peekByteOff p 124 :: IO Word32
    sc  <- peekByteOff p 128 :: IO Word8
    ra  <- peekByteOff p 129 :: IO Word8
    ofr <- peekByteOff p 130 :: IO Word8
    ct  <- peekByteOff p 131 :: IO Word8
    return $! CSceneSnapMeta g tg sg ep cc cx md nr na nf nx np nrm nm npo no
                             ax ay az l1 l2 p2 p3 p6 tt pm sc ra ofr ct
  poke p _ = fillBytes (castPtr p) 0 cSceneSnapMetaSize   -- engine-written; never poked

foreign import ccall safe "scene_snapshot_advance"
  c_scene_snapshot_advance :: Float -> Float -> Float -> Float
    -> Word8 -> Word8                       -- forceFull, slimObjects
    -> Ptr Word32 -> Word32                 -- hudFullLids, count
    -> Ptr CSceneObject -> Ptr Word8 -> Word32   -- outRows, outKinds, rowCap
    -> Ptr Word32 -> Word32                 -- outRemoved, removeCap
    -> Ptr CSceneObject -> Word32           -- oracleRows (nullable), oracleCap
    -> Ptr CSceneSnapMeta -> IO Word8
foreign import ccall unsafe "scene_sizeof_snap_meta"
  c_scene_sizeof_snap_meta :: IO Word32
foreign import ccall unsafe "scene_snapshot_counters"
  c_scene_snapshot_counters :: Ptr Word64 -> Word32 -> IO Word32
-- R1 drains — diagnostics only (no per-frame consumer; the advance drains internally).
foreign import ccall unsafe "scene_journal_drain"
  c_scene_journal_drain :: Word64 -> Word64 -> Word32 -> Ptr Word64 -> Ptr Word32
    -> Ptr Word8 -> Ptr Word32 -> Ptr Word64 -> Ptr Word64 -> IO Word8
foreign import ccall unsafe "scene_xform_drain"
  c_scene_xform_drain :: Word64 -> Word64 -> Word32 -> Ptr Word64 -> Ptr Word32
    -> Ptr Word32 -> Ptr Word64 -> Ptr Word64 -> IO Word8

{-# INLINE sceneSizeofSnapMeta #-}
sceneSizeofSnapMeta :: IO Word32
sceneSizeofSnapMeta = c_scene_sizeof_snap_meta

-- | One frame of the snapshot. Returns (rc, meta): rc 0 = REFUSED (run the legacy
-- block; the engine has invalidated its base), rc 1 = meta valid (mode 6 = run
-- legacy too). The hud list is marshalled per call (dozens of lids).
{-# INLINE sceneSnapshotAdvance #-}
sceneSnapshotAdvance :: Float -> Float -> Float -> Float
                     -> Bool -> Bool -> [Word32]
                     -> Ptr CSceneObject -> Ptr Word8 -> Word32
                     -> Ptr Word32 -> Word32
                     -> Ptr CSceneObject -> Word32
                     -> Ptr CSceneSnapMeta
                     -> IO (Word8, CSceneSnapMeta)
sceneSnapshotAdvance cx cy cz dd forceFull slim hud outRows outKinds rowCap
                     outRemoved removeCap oracleRows oracleCap metaPtr =
  withArrayLen hud $ \n hudPtr -> do
    rc <- c_scene_snapshot_advance cx cy cz dd (b forceFull) (b slim)
            hudPtr (fromIntegral n) outRows outKinds rowCap
            outRemoved removeCap oracleRows oracleCap metaPtr
    m <- peek metaPtr
    pure (rc, m)
  where b x = if x then 1 else 0

-- | Cumulative engine counters, in 'scsnapCounterNames' order.
sceneSnapshotCounters :: IO [Word64]
sceneSnapshotCounters =
  allocaArray 64 $ \buf -> do
    n <- c_scene_snapshot_counters buf 64
    peekArray (fromIntegral n) buf

-- | Mirror of enum SceneSnapCounter (scene_object_manager.h) — index == slot.
scsnapCounterNames :: [String]
scsnapCounterNames =
  [ "calls", "mode0", "mode1", "mode2", "mode3", "mode4", "mode5", "mode6", "mode2p"
  , "refusals", "refusalThread", "refusalCap", "refusalMode4Cap", "refusalArgs", "disabledFrames"
  , "seamMutations", "seamAccepts", "seamRejects"
  , "rejEpoch", "rejOverflow", "rejExistence", "rejTopology", "rejFlip"
  , "kappaMemberMismatch", "seamAcceptDisagreement", "transitionMismatch"
  , "memberMismatch", "rowMismatch", "committedMismatch", "exportMismatch", "oracleFrames"
  , "mode4ClosureMismatch"
  , "xformAbsent", "entrantAbsent", "touchedAbsent"
  , "contention", "csrRebuilds", "emittedRows", "removedRows"
  , "parOracleFrames", "parMismatch", "overflowReplaceAll", "epochReplaceAll"
  , "negctlInjected", "negctlNoCandidate", "emptyBaseDeltas" ]

-- | R1 drain probes (diagnostic): (rc, n, pushedNow, epochNow) — the window
-- contents are discarded; callers only need the cursor/epoch/refusal shape.
sceneJournalDrainProbe :: Word64 -> Word64 -> IO (Word8, Word32, Word64, Word64)
sceneJournalDrainProbe sinceOrd sinceEpoch =
  allocaArray 32768 $ \sq -> allocaArray 32768 $ \ld -> allocaArray 32768 $ \ac ->
  alloca $ \pn -> alloca $ \pp -> alloca $ \pe -> do
    rc <- c_scene_journal_drain sinceOrd sinceEpoch 32768 sq ld ac pn pp pe
    n <- peek pn; p <- peek pp; e <- peek pe
    pure (rc, n, p, e)

sceneXformDrainProbe :: Word64 -> Word64 -> IO (Word8, Word32, Word64, Word64)
sceneXformDrainProbe sinceOrd sinceEpoch =
  allocaArray 32768 $ \sq -> allocaArray 32768 $ \ld ->
  alloca $ \pn -> alloca $ \pp -> alloca $ \pe -> do
    rc <- c_scene_xform_drain sinceOrd sinceEpoch 32768 sq ld pn pp pe
    n <- peek pn; p <- peek pp; e <- peek pe
    pure (rc, n, p, e)

-- | Find a scene object's localId by its fullId UUID.
-- Returns 0 if not found (localId 0 is never valid).
{-# INLINE sceneFindByUUID #-}
sceneFindByUUID :: LLUUID -> IO Word32
sceneFindByUUID (LLUUID bs) =
  BSU.unsafeUseAsCStringLen bs $ \(ptr, _) ->
    c_scene_find_by_uuid (castPtr ptr)

-- | [OBJECT-NUMBER] The number an object has in the scene now: the remembered one while it still is this object's, else the
-- one its full id has. 0 = the object is not in the scene.
sceneNumberNow :: LLUUID -> Word32 -> IO Word32
sceneNumberNow full remembered = do
  there <- sceneGetObject remembered
  if maybe False ((== uuidBytes full) . csoFullId) there then pure remembered else sceneFindByUUID full

-- | Update only the texture IDs for a scene object (by fullId UUID).
-- Does NOT bump _transformGen — avoids invalidating transform caches.
{-# INLINE sceneUpdateTextureIds #-}
sceneUpdateTextureIds :: LLUUID -> [LLUUID] -> IO ()
sceneUpdateTextureIds (LLUUID fidBs) texIds = do
  let n = min (length texIds) sceneMaxTexIds
      packed = BS.concat [bs | LLUUID bs <- take n texIds]
  BSU.unsafeUseAsCStringLen fidBs $ \(fidPtr, _) ->
    BSU.unsafeUseAsCStringLen packed $ \(texPtr, _) ->
      c_scene_update_texture_ids (castPtr fidPtr) (castPtr texPtr) (fromIntegral n)

-- | Update face data (texture entries) for a scene object (by fullId UUID).
-- Bumps _transformGen — face alpha affects visibility classifier.
{-# INLINE sceneUpdateFaceData #-}
sceneUpdateFaceData :: LLUUID -> [LLTextureEntry] -> IO ()
sceneUpdateFaceData (LLUUID fidBs) faces = do
  let n = min (length faces) sceneMaxFaces
      cFaces = map textureEntryToC (take n faces)
  allocaArray n $ \arrPtr -> do
    mapM_ (\(i, cte) -> pokeElemOff arrPtr i cte) (zip [0..] cFaces)
    BSU.unsafeUseAsCStringLen fidBs $ \(fidPtr, _) ->
      c_scene_update_face_data (castPtr fidPtr) arrPtr (fromIntegral n)

-- | Apply a full TextureEntry (per-face colours/alpha/offsets + texture IDs) to
-- an EXISTING object identified by its localId — the terse-update TE apply path.
-- ImprovedTerseObjectUpdate carries a full TE for script-driven colour/alpha/
-- texture flips (SL HUD buttons are terse-DOMINANT: the green/red toggle sent
-- 57 terse TEs vs 4 Full12 in _hudcache_test4). The old terse handler parsed the
-- Data blob for pos/rot and SKIPPED the TE blob, so every terse-borne flip was
-- dropped at parse — the headline "button colour never changes" root cause
-- (Firestorm applies the terse TE: llvovolume.cpp:490 unpackTEMessage).
--
-- Resolves lid->fullID via the store, then routes through the same content
-- update the Full12 apply uses (updateFaceData/updateTextureIds — each bumps the
-- C++ _generation, which is the key objectsRaw re-marshals on and the HUD draw
-- cache busts on). MUST run on the SceneBuffer CONSUMER thread (same as
-- sceneInsert/sceneUpdateTerse) — never the UDP recv thread. No-op if the object
-- isn't in the store yet (a later Full12 establishes it).
{-# INLINE sceneUpdateTEByLid #-}
sceneUpdateTEByLid :: Word32 -> [LLUUID] -> [LLTextureEntry] -> IO ()
sceneUpdateTEByLid lid texIDs faces = withHomeSceneOp (HomeLocalIDs [lid]) (childSceneUpdateTEByLidRaw lid texIDs faces)

childSceneUpdateTEByLidRaw :: Word32 -> [LLUUID] -> [LLTextureEntry] -> IO ()
childSceneUpdateTEByLidRaw lid texIDs faces = do
  mC <- sceneGetObject lid
  case mC of
    Nothing -> pure ()
    Just c  -> do
      let !uuid = LLUUID (csoFullId c)
      when (uuid /= nullUUID) $ do
        when (not (null faces))  $ sceneUpdateFaceData uuid faces
        when (not (null texIDs)) $ sceneUpdateTextureIds uuid texIDs

-- ================================================================
-- Size verification (call at startup)
-- ================================================================

verifySceneSizes :: IO [String]
verifySceneSizes = do
  cObj <- sceneSizeofObject
  cTE  <- sceneSizeofTextureEntry
  cVP  <- sceneSizeofVolumeParams
  cOX  <- sceneResolveSizeofOutXform
  cRI  <- sceneResolveSizeofResolveInput
  cRC  <- sceneResolveSizeofResolvedCull
  -- cullSort RELOCATION INC-1: the DLL-skew gate. scene_cull_order_abi() is a
  -- FROZEN 1; a DLL built before the export exists fails at LOAD (0xC0000139),
  -- and a DLL whose contract moved reports a different integer HERE — loud at
  -- boot, not silently mid-frame with a wrong permutation. Never re-purpose 0/1.
  cCOA <- sceneCullOrderAbi
  -- INC-5: the engine-resident-state contract's own frozen token. Same three-layer
  -- skew ladder (boot token / 0xC0000139 at load / per-frame bail), documented in
  -- full in engine/scene_resolve.h's INC-5 block.
  cCSA <- sceneCullStateAbi
  -- RESOLVE RELOCATION INC-1: the joint-snapshot contract's own frozen token.
  -- SEPARATE from the two cull tokens on purpose — the palette-safety ring and the
  -- cull-order contracts version independently, and sharing one token would make a
  -- change to either silently disarm the other.
  cJSA <- sceneJointSnapshotAbi
  -- RESOLVE RELOCATION INC-2: the caller-state resolve surface's own frozen token.
  -- Same three-layer skew ladder as its siblings (boot token here / 0xC0000139 at
  -- load if the exports are missing / the 0xFFFFFFFF per-call bail sentinel), and
  -- deliberately NOT shared with the cull tokens — a change to either contract
  -- must not silently disarm the other. Full contract in scene_resolve.h's INC-2
  -- block; a mismatch disarms the shadow at BOOT rather than mid-frame.
  cREA <- sceneResolveExAbi
  -- RESOLVE RELOCATION INC-4: the draw-bind surface's own frozen token, versioned
  -- independently of INC-2's for the same reason INC-2's is independent of the
  -- cull's. This one guards the contract the FRAME's transforms are read through,
  -- so a skew here is a wrong-transform class rather than a disarmed diagnostic:
  -- a mismatch must stop the bind at BOOT, and it does, because a nonempty return
  -- from this function disarms the whole engine-resolve ladder.
  cRBA <- sceneResolveBindAbi
  -- R2 (scSnap): the snapshot meta block the per-frame advance peeks (132 B packed).
  cSM  <- sceneSizeofSnapMeta
  let checks =
        [ ("CSceneObject", cObj, fromIntegral cSceneObjectSize)
        , ("CSceneSnapMeta", cSM, fromIntegral cSceneSnapMetaSize)
        , ("CTextureEntry", cTE, fromIntegral cTextureEntrySize)
        , ("CVolumeParams", cVP, fromIntegral cVolumeParamsSize)
        , ("OutXform", cOX, fromIntegral outXformSize)
        , ("ResolveInput", cRI, fromIntegral resolveInputSize)
        , ("ResolvedCull", cRC, fromIntegral resolvedCullSize)
        , ("scene_cull_order_abi", cCOA, cullOrderAbiExpected)
        , ("scene_cull_state_abi", cCSA, cullStateAbiExpected)
        , ("scene_joint_snapshot_abi", cJSA, jointSnapshotAbiExpected)
        , ("scene_resolve_ex_abi", cREA, resolveExAbiExpected)
        , ("scene_resolve_bind_abi", cRBA, resolveBindAbiExpected)
        ]
  return [ name ++ ": C++=" ++ show cSize ++ " Haskell=" ++ show hSize
         | (name, cSize, hSize) <- checks
         , cSize /= hSize
         ]

-- | lane-HPFEED SDBW (2026-11-26), append-only import. The HUD candidate lids of the last
-- 'c_scene_resolve_transforms_ex' into this state, in input (lid-ascending) order. Returns the TRUE
-- total and writes min(total, maxOut); 0xFFFFFFFF = not available. 'unsafe' is correct: a bounded
-- copy with no callback, on the SDB worker. M31_LINK_STUB: test/Gate/ffi_stubs.c (last entry).
foreign import ccall unsafe "scene_resolve_hud_candidates_ex"
  c_scene_resolve_hud_candidates_ex :: Ptr () -> Ptr Word32 -> Word32 -> IO Word32
