-- | Scene-object types for the viewer.
-- SceneObject holds parsed ObjectUpdate data. The authoritative scene store is
-- the C++ SceneObjectManager; the old shared-Haskell SceneGraph TVar was retired
-- in B4 (see the note below the VolumeParams defaults).
module Viewer.SceneTypes
  ( SceneObject(..)
  , VolumeParams(..)
  , defaultVolumeParams
  , PrimLight(..)
  , LightImage(..)
  , ParentView(..)
  ) where

import Data.Map.Strict (Map)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word16, Word32)
import LLCommon.UUID (LLUUID)
import LLPrimitive.TextureEntry (LLTextureEntry)

-- | [DL-1b] (lane-HPC 2026-11-20) The particle-parent resolver's CLOSED input: exactly the fields
-- the pose walk reads (DL-1 paper R1 binding rule). A new resolver input (e.g. joints) must enter
-- this type, so any change key built from it (DL-1c) sees the new input or does not compile.
-- Built from the scene buffer by 'Viewer.SceneFFI.peekParentView' (slim) or from a full
-- 'SceneObject' by 'Viewer.ParticleParent.parentViewOf'; both must agree byte for byte.
data ParentView = ParentView
  { pvLocalID  :: !Word32
  , pvFullID   :: !LLUUID
  , pvState    :: !Word8
  , pvPCode    :: !Word8
  , pvParentID :: !Word32
  , pvPosX     :: !Float
  , pvPosY     :: !Float
  , pvPosZ     :: !Float
  , pvRotW     :: !Float
  , pvRotX     :: !Float
  , pvRotY     :: !Float
  , pvRotZ     :: !Float
  }

-- | A single object in the scene, populated from ObjectUpdate (High 12).
data SceneObject = SceneObject
  { soLocalID     :: !Word32
  , soFullID      :: !LLUUID
  , soPCode       :: !Word8       -- ^ 9=prim, 47=avatar, etc.
  , soMaterial    :: !Word8
  , soClickAction :: !Word8
  , soState       :: !Word8       -- ^ Attachment state
  , soParentID    :: !Word32      -- ^ 0 = root object
  , soUpdateFlags :: !Word32
  -- Geometry
  , soScaleX      :: !Float
  , soScaleY      :: !Float
  , soScaleZ      :: !Float
  , soPosX        :: !Float
  , soPosY        :: !Float
  , soPosZ        :: !Float
  , soRotX        :: !Float       -- ^ Quaternion X
  , soRotY        :: !Float       -- ^ Quaternion Y
  , soRotZ        :: !Float       -- ^ Quaternion Z
  , soRotW        :: !Float       -- ^ Quaternion W (reconstructed)
  , soVelX        :: !Float
  , soVelY        :: !Float
  , soVelZ        :: !Float
  , soAngVelX     :: !Float
  , soAngVelY     :: !Float
  , soAngVelZ     :: !Float
  -- Volume params (for prim tessellation)
  , soVolume      :: !VolumeParams
  -- Texture UUIDs per face (from TextureEntry — for quick lookup)
  , soTextureIDs  :: ![LLUUID]
  -- Per-face texture/material data (from TextureEntry)
  , soFaceData    :: ![LLTextureEntry]
  -- Mesh asset UUID (from ExtraParams sculpt entry, type=5)
  , soMeshID      :: !(Maybe LLUUID)
  -- True if object uses a sculpt map (sculptType 0-4 in the low 3 bits, NOT mesh type 5)
  , soIsSculpt    :: !Bool
  -- Sculpt texture UUID and type (low 3 bits: 0=no stitching, 1=sphere, 2=torus, 3=plane, 4=cylinder;
  -- 0x40=inside-out, 0x80=mirrored)
  , soSculptID    :: !(Maybe LLUUID)
  , soSculptType  :: !Word8
  -- GLTF render material overrides: face index → material asset UUID (from ExtraParams 0x80)
  , soRenderMaterials :: !(Map Word8 LLUUID)
  -- GLTF texture overrides: face index → base color texture UUID (from GenericStreamingMessage)
  , soGLTFOverrides :: !(Map Word8 LLUUID)
  -- Sound attached to this object (from ObjectUpdate / ObjectUpdateCompressed)
  , soSoundUUID   :: !(Maybe LLUUID)  -- ^ Sound asset to play (Nothing = no sound)
  , soSoundGain   :: !Float           -- ^ Volume 0.0–1.0+
  , soSoundFlags  :: !Word8           -- ^ Bit 0 = looping
  , soReflectionExtraParams :: !(Maybe BS.ByteString) -- complete counted ExtraParams; Nothing means unobserved
  , soTextureAnimBlock :: !(Maybe BS.ByteString) -- unobserved versus explicit empty clear; not in native packed object
  , soParticleBlock :: !(Maybe BS.ByteString) -- Nothing: no particle-field observation; Just empty: explicit clear
  , soHoverText   :: !(Maybe (BS.ByteString, Word32))
    -- ^ [HOVERTEXT] llSetText (UTF-8 bytes, cut at the first NUL; TextColor as R,G,B,A in byte order,
    --   alpha byte INVERTED on the wire). Nothing: this update carried no Text field; Just ("", _):
    --   explicit clear. The bytes are COPIED and forced at parse (the blackholing rule).
  , soSoundRadius :: !Float           -- ^ 3D attenuation radius (meters)
  } deriving (Show)

-- | Prim point-light parameters from the ExtraParams LIGHT entry (0x10).
-- Wire blob (public SL protocol docs): Color RGBA (4 bytes, A = intensity
-- 0-255) + Radius F32 + Cutoff F32 + Falloff F32. Lives in the Haskell-side
-- light registry (ucPrimLights), NOT in the packed CSceneObject marshal —
-- positions join per-frame from objectsRaw, so the C++ struct is untouched.
data PrimLight = PrimLight
  { plR         :: !Float   -- ^ Color 0-1
  , plG         :: !Float
  , plB         :: !Float
  , plIntensity :: !Float   -- ^ 0-1 (wire color alpha byte)
  , plRadius    :: !Float   -- ^ Meters
  , plFalloff   :: !Float   -- ^ SL falloff exponent-ish (0-2 typical)
  , plImage     :: !(Maybe LightImage)
    -- ^ [LLAW 2026-10-01] the LIGHT_IMAGE (0x40) entry of the same ExtraParams
    --   block, when it names a non-null texture: the light is a projector.
    --   Riding on the PrimLight puts it under the registry's existing lifecycle
    --   (re-sent blocks replace it, KillObject and region change drop it).
  } deriving (Show, Eq)

-- | Projector parameters from ExtraParams LIGHT_IMAGE (0x40), 28 bytes on the
-- wire (public SL protocol): texture UUID(16) + FOV F32 + focus F32 + ambiance
-- F32. Public semantics: light leaves along the prim's local -Z; FOV is the full
-- cone angle in radians (0-3.0); ambiance is a fill inside the cone. Decoded
-- strictly at parse time (the blackholing rule).
data LightImage = LightImage
  { liTexture  :: !LLUUID
  , liFov      :: !Float
  , liFocus    :: !Float
  , liAmbiance :: !Float
  } deriving (Show, Eq)

-- | Volume parameters from PathCurve..ProfileHollow.
-- Stored as raw wire values; dequantize when needed for tessellation.
data VolumeParams = VolumeParams
  { vpPathCurve       :: !Word8
  , vpProfileCurve    :: !Word8
  , vpPathBegin       :: !Word16
  , vpPathEnd         :: !Word16
  , vpPathScaleX      :: !Word8
  , vpPathScaleY      :: !Word8
  , vpPathShearX      :: !Int     -- ^ S8 on wire
  , vpPathShearY      :: !Int     -- ^ S8 on wire
  , vpPathTwist       :: !Int     -- ^ S8
  , vpPathTwistBegin  :: !Int     -- ^ S8
  , vpPathRadiusOffset :: !Int    -- ^ S8
  , vpPathTaperX      :: !Int     -- ^ S8
  , vpPathTaperY      :: !Int     -- ^ S8
  , vpPathRevolutions :: !Word8
  , vpPathSkew        :: !Int     -- ^ S8
  , vpProfileBegin    :: !Word16
  , vpProfileEnd      :: !Word16
  , vpProfileHollow   :: !Word16
  } deriving (Show, Eq, Ord)

-- | Default volume params (box: line path, square profile).
defaultVolumeParams :: VolumeParams
defaultVolumeParams = VolumeParams
  { vpPathCurve = 16         -- LL_PCODE_PATH_LINE
  , vpProfileCurve = 1       -- LL_PCODE_PROFILE_SQUARE
  , vpPathBegin = 0
  , vpPathEnd = 0
  , vpPathScaleX = 100
  , vpPathScaleY = 100
  , vpPathShearX = 0
  , vpPathShearY = 0
  , vpPathTwist = 0
  , vpPathTwistBegin = 0
  , vpPathRadiusOffset = 0
  , vpPathTaperX = 0
  , vpPathTaperY = 0
  , vpPathRevolutions = 0
  , vpPathSkew = 0
  , vpProfileBegin = 0
  , vpProfileEnd = 0
  , vpProfileHollow = 0
  }

-- B4 (scene-graph → C++ migration, 2026-06-17): the Haskell `SceneGraph`
-- (`TVar (Map Word32 SceneObject)`) + its `SceneGeneration` counter were RETIRED.
-- The C++ SceneObjectManager is the single authoritative scene store; the render
-- cache invalidates on the C++ generation (`sceneGetGeneration`/scene_get_generation),
-- never the old Haskell counter. Removing the shared SceneObject-bearing TVar kills
-- the scene-graph AV lineage (lazy SceneObject collection-field thunks force-raced
-- across GHC HECs). The `newSceneGraph`/`newSceneGeneration`/`bumpGeneration`/
-- `readGeneration` functions + the `SceneGraph`/`SceneGeneration` types are gone;
-- nothing reads them anymore. See [[project_scenegraph_cpp_migration_scope_2026-06-16]].
