-- | Texture entry for a single face.
-- Replaces lltextureentry.h.
module LLPrimitive.TextureEntry
  ( LLTextureEntry(..)
  , uniformFaceEntries
  , defaultTextureEntry
  , ETexGen(..)
  , teGetBumpMap
  , teGetShiny
  , teGetFullbright
  , teGetTexGen
  , teGetMediaFlags
  , pattern TEM_CHANGE_NONE
  , pattern TEM_CHANGE_COLOR
  , pattern TEM_CHANGE_TEXTURE
  , pattern TEM_CHANGE_MEDIA
  , pattern TEM_INVALID
  , pattern TEM_BUMPMAP_COUNT
  , pattern TEM_BUMP_MASK
  , pattern TEM_FULLBRIGHT_MASK
  , pattern TEM_SHINY_MASK
  , pattern TEM_BUMP_SHINY_MASK
  , pattern TEM_FULLBRIGHT_SHIFT
  , pattern TEM_SHINY_SHIFT
  , pattern TEM_MEDIA_MASK
  , pattern TEM_TEX_GEN_MASK
  , pattern TEM_TEX_GEN_SHIFT
  , pattern MF_NONE
  , pattern MF_HAS_MEDIA
  ) where

import Data.Word (Word8, Word32)
import Data.Int (Int32)
import Data.Bits ((.&.), shiftR)
import LLCommon.UUID (LLUUID, nullUUID)

-- | Texture change flags.
pattern TEM_CHANGE_NONE :: Int32
pattern TEM_CHANGE_NONE = 0x0

pattern TEM_CHANGE_COLOR :: Int32
pattern TEM_CHANGE_COLOR = 0x1

pattern TEM_CHANGE_TEXTURE :: Int32
pattern TEM_CHANGE_TEXTURE = 0x2

pattern TEM_CHANGE_MEDIA :: Int32
pattern TEM_CHANGE_MEDIA = 0x4

pattern TEM_INVALID :: Int32
pattern TEM_INVALID = 0x8

-- | Bumpmap count.
pattern TEM_BUMPMAP_COUNT :: Word32
pattern TEM_BUMPMAP_COUNT = 32

-- | Bitmasks.
pattern TEM_BUMP_MASK :: Word8
pattern TEM_BUMP_MASK = 0x1F

pattern TEM_FULLBRIGHT_MASK :: Word8
pattern TEM_FULLBRIGHT_MASK = 0x01

pattern TEM_SHINY_MASK :: Word8
pattern TEM_SHINY_MASK = 0x03

pattern TEM_BUMP_SHINY_MASK :: Word8
pattern TEM_BUMP_SHINY_MASK = 0xDF

pattern TEM_FULLBRIGHT_SHIFT :: Int
pattern TEM_FULLBRIGHT_SHIFT = 5

pattern TEM_SHINY_SHIFT :: Int
pattern TEM_SHINY_SHIFT = 6

pattern TEM_MEDIA_MASK :: Word8
pattern TEM_MEDIA_MASK = 0x01

pattern TEM_TEX_GEN_MASK :: Word8
pattern TEM_TEX_GEN_MASK = 0x06

pattern TEM_TEX_GEN_SHIFT :: Int
pattern TEM_TEX_GEN_SHIFT = 1

-- | Media flags.
pattern MF_NONE :: Word8
pattern MF_NONE = 0x0

pattern MF_HAS_MEDIA :: Word8
pattern MF_HAS_MEDIA = 0x1

-- | Texture generation mode.
data ETexGen
  = TEX_GEN_DEFAULT
  | TEX_GEN_PLANAR
  | TEX_GEN_SPHERICAL
  | TEX_GEN_CYLINDRICAL
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | A single texture entry (per-face texture state).
data LLTextureEntry = LLTextureEntry
  { teID        :: !LLUUID
  , teColorR    :: !Float
  , teColorG    :: !Float
  , teColorB    :: !Float
  , teColorA    :: !Float
  , teScaleS    :: !Float
  , teScaleT    :: !Float
  , teOffsetS   :: !Float
  , teOffsetT   :: !Float
  , teRotation  :: !Float
  , teBump      :: !Word8   -- packed: bump(0-4) | fullbright(5) | shiny(6-7)
  , teMediaFlags :: !Word8  -- packed: media(0) | texgen(1-2)
  , teGlow      :: !Float
  , teMaterialID :: !LLUUID  -- RenderMaterialID (field 11, optional)
  } deriving (Show, Eq)

-- | Default texture entry (white, 1x1 scale, no bump/glow).
defaultTextureEntry :: LLTextureEntry
defaultTextureEntry = LLTextureEntry
  { teID        = nullUUID
  , teColorR    = 1.0
  , teColorG    = 1.0
  , teColorB    = 1.0
  , teColorA    = 1.0
  , teScaleS    = 1.0
  , teScaleT    = 1.0
  , teOffsetS   = 0.0
  , teOffsetT   = 0.0
  , teRotation  = 0.0
  , teBump      = 0
  , teMediaFlags = 0
  , teGlow      = 0.0
  , teMaterialID = nullUUID
  }

-- | Extract bump map index from packed bump byte.
teGetBumpMap :: LLTextureEntry -> Word8
teGetBumpMap te = teBump te .&. TEM_BUMP_MASK

-- | Extract shininess from packed bump byte.
teGetShiny :: LLTextureEntry -> Word8
teGetShiny te = (teBump te `shiftR` TEM_SHINY_SHIFT) .&. TEM_SHINY_MASK

-- | Extract fullbright from packed bump byte.
teGetFullbright :: LLTextureEntry -> Bool
teGetFullbright te = ((teBump te `shiftR` TEM_FULLBRIGHT_SHIFT) .&. TEM_FULLBRIGHT_MASK) /= 0

-- | Extract texture generation mode.
teGetTexGen :: LLTextureEntry -> Word8
teGetTexGen te = (teMediaFlags te .&. TEM_TEX_GEN_MASK) `shiftR` TEM_TEX_GEN_SHIFT

-- | Check if face has media.
teGetMediaFlags :: LLTextureEntry -> Bool
teGetMediaFlags te = (teMediaFlags te .&. TEM_MEDIA_MASK) /= 0

-- | Conservative whole-range admission. Missing slots and planar mapping cannot
-- establish equality here; planar projection can depend on the geometric face.
-- Sparse PBR/override maps must additionally be empty at the call site.
uniformFaceEntries :: [LLUUID] -> [LLTextureEntry] -> Int -> Bool
uniformFaceEntries ids faces count
  | count <= 1 = count == 1
  | otherwise = case (take count ids, take count faces) of
      (us@(u:_), ts@(t:_)) -> length us == count && length ts == count
        && all (== u) us && all (== t) ts && all finiteEntry ts
        && all ((== 0) . teGetTexGen) ts
      _ -> False
  where
    finiteEntry t = all (\x -> not (isNaN x || isInfinite x))
      [teColorR t, teColorG t, teColorB t, teColorA t,
       teScaleS t, teScaleT t, teOffsetS t, teOffsetT t, teRotation t, teGlow t]
