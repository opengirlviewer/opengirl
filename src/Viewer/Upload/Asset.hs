{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | What a mesh asset is made from, what comes out, and why a model may not become one.
--
-- The limits are those of the format and of the programs that read it. Where one was looked up in the source of the
-- Second Life Viewer, the comment names the file and the lines (which version: THIRD-PARTY-NOTICES.md).
module Viewer.Upload.Asset
  ( -- * What goes in
    Source(..), Levels(..), levelList, Physics(..), wrapLimit, WornSkin(..)
    -- * What comes out
  , Asset(..), Block(..), blockName, levelBytes
    -- * Why not
  , Refused(..)
    -- * Rules that the writer and the proof share
  , mostFaces, mostPoints, mostTriangles, mostJoints, mostBytes, usualWrap, mostWrap, faintest, nameIn, faceKey
  ) where

import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import Data.Char (chr, isAsciiLower, ord)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)

import Viewer.Upload.Model (Affine, Mesh, Vec3)

-- | Everything one asset is made from.
data Source = Source
  { sourceLevels  :: Levels Mesh        -- ^ all in one mesh space
  , sourcePhysics :: Physics            -- ^ in the same space
  , sourceSkin    :: Maybe WornSkin     -- ^ the joints of the points are numbers into this one
  , sourceNames   :: V.Vector Text      -- ^ the names of the materials: they decide the order of the faces
  } deriving (Show, Eq, Generic, NFData)

-- | One thing for each level of detail. The high one is always there.
data Levels a = Levels
  { levelHigh   :: a
  , levelMedium :: Maybe a
  , levelLow    :: Maybe a
  , levelLowest :: Maybe a
  } deriving (Show, Eq, Functor, Foldable, Traversable, Generic)

instance NFData a => NFData (Levels a)

-- | The levels that are there, the high one first.
levelList :: Levels a -> [(Block, a)]
levelList (Levels high medium low lowest) =
  (HighBlock, high) : [ (block, x) | (block, Just x) <- [(MediumBlock, medium), (LowBlock, low), (LowestBlock, lowest)] ]
{-# INLINABLE levelList #-}

-- | The shape that other things bump into.
data Physics
  = OneHull Int                 -- ^ one wrap around the high level, with at most so many points
  | Pieces [VS.Vector Float]    -- ^ several pieces without dents, each as its points: x y z, x y z, ...
  | Exact Mesh                  -- ^ exactly these triangles
  deriving (Show, Eq, Generic, NFData)

-- | How many points the wrap may have that every asset carries. Beside pieces or exact triangles it is only a spare.
wrapLimit :: Physics -> Int
wrapLimit physics = case physics of
  OneHull n -> max 4 (min 256 n)
  _         -> usualWrap
{-# INLINABLE wrapLimit #-}

-- | How a mesh hangs on the body.
data WornSkin = WornSkin
  { wornJoints       :: V.Vector Text            -- ^ names of joints that every body has
  , wornInverseBinds :: V.Vector Affine          -- ^ for each joint: mesh space to the space of the joint
  , wornOffsets      :: Maybe (V.Vector Vec3)    -- ^ for each joint its place seen from its parent, when the mesh brings a skeleton of its own
  , wornLockScale    :: Bool                     -- ^ the body sliders do not stretch these joints; only with offsets
  , wornPelvisOffset :: Double                   -- ^ lifts the whole body, in metres; only with offsets
  } deriving (Show, Eq, Generic, NFData)

data Asset = Asset
  { assetBytes  :: ByteString
  , assetCentre :: Vec3
  , assetSize   :: Vec3              -- ^ a point of the asset * size + centre = the point in mesh space
  , assetFaces  :: [Int]             -- ^ the material of each face, -1 = none
  , assetShape  :: Int               -- ^ the shape type the upload request has to name: 0 = as in the asset, 2 = one wrap
  , assetHulls  :: [Int]             -- ^ the points of each hull that the server charges for: of the wrap, or of each piece. None = an
                                     --   exact shape, and only the server knows what that costs
  , assetBlocks :: [(Text, Int)]     -- ^ compressed bytes of each block, in the order of the file
  } deriving (Show, Eq, Generic, NFData)

-- | The blocks of an asset, in the order in which they lie in the file (llmodel.cpp:42-49).
data Block = SkinBlock | ConvexBlock | LowestBlock | LowBlock | MediumBlock | HighBlock | PhysicsBlock
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

-- | Compressed bytes of the high, medium, low and lowest level; 0 = the asset does not have it.
levelBytes :: Asset -> (Int, Int, Int, Int)
levelBytes asset = (size HighBlock, size MediumBlock, size LowBlock, size LowestBlock)
  where size b = fromMaybe 0 (lookup (blockName b) (assetBlocks asset))
{-# INLINABLE levelBytes #-}

blockName :: Block -> Text
blockName b = case b of
  SkinBlock    -> "skin"
  ConvexBlock  -> "physics_convex"
  LowestBlock  -> "lowest_lod"
  LowBlock     -> "low_lod"
  MediumBlock  -> "medium_lod"
  HighBlock    -> "high_lod"
  PhysicsBlock -> "physics_mesh"
{-# INLINABLE blockName #-}

-- | Why something cannot be uploaded as it is, and where the trouble lies. The words for the creator are made elsewhere.
data Refused
  = EmptyLevel Block              -- ^ this level has no triangle
  | OverEightFaces Int            -- ^ so many materials on one object
  | HeavyFace Block Text Int      -- ^ one material with so many points
  | LongFace Block Text Int       -- ^ one material with so many triangles
  | UnknownMaterial Block Text    -- ^ a lower level shows a material that the high level does not have
  | ExtraFace Block Text          -- ^ or it shows one in more parts than the high level does
  | MissingWeights Block Text     -- ^ the object is worn, but this part of it follows no joint
  | UnknownJoint Block Int        -- ^ a point follows a joint that the skin does not have
  | OverJointLimit Int            -- ^ the object follows so many joints
  | EmptyPhysics                  -- ^ a physics shape without a piece or a triangle that has area
  | BadPiece Int Int              -- ^ number of the piece (from 1) and how many points it has: 4 to 256 are possible
  | FlatBones                     -- ^ the bones squash the object flat
  | FlatObject                    -- ^ the object is placed with a scale of 0
  | SecondLevel Block             -- ^ two objects want to be the same level of one object
  | HeavyWhole                    -- ^ with this object all assets together would be more than we can prepare
  | HeavyAsset Int                -- ^ the asset takes so many bytes, all of it together and compressed
  deriving (Show, Eq, Ord, Generic, NFData)

-- | Faces of one asset, points of one face, joints of one skin (llvolume.h:204, llvolume.cpp:2524-2529, lljoint.h:48).
mostFaces, mostPoints, mostJoints :: Int
mostFaces  = 8
mostPoints = 65535
mostJoints = 110

-- | Bytes of one asset after compression (https://wiki.secondlife.com/wiki/Limits: 8MB).
mostBytes :: Int
mostBytes = 8 * 1048576

-- | Triangles of one face. Our own decoder reads at most 16 MB for one table (LLCommon.LLSDSerialize).
mostTriangles :: Int
mostTriangles = 16 * 1048576 `quot` 6

-- | Points of a wrap: 11 cost 0.48 of land impact, less than the 0.5 that every object costs anyway. Where there is room
-- for more it may have up to 64. (Of 6,254 files of the grid, measured on 2026-12-21, the one in the middle has 8.)
usualWrap, mostWrap :: Int
usualWrap = 11
mostWrap  = 64

-- | A weight that would be stored as less than this comes back stronger than it was: readers lift it to 0.001
-- (llvolume.cpp:2708).
faintest :: Int
faintest = 66

-- | The name that decides where a face stands. Linden's uploader calls a surface without a material this
-- (llgltfloader.cpp:727-744).
nameIn :: V.Vector Text -> Int -> Text
nameIn names material = fromMaybe "mat_default" (names V.!? material)
{-# INLINE nameIn #-}

-- | Faces lie in the order of their materials' names, small and capital letters alike (llmodel.cpp:134-171). Scripts
-- count faces, so the order may not change when a creator changes the uploader. Only a-z have a capital here: what the
-- others do depends on the computer.
faceKey :: Text -> Text
faceKey = T.map (\c -> if isAsciiLower c then chr (ord c - 32) else c)
{-# INLINABLE faceKey #-}
