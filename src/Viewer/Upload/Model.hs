{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE StrictData #-}
-- | What a model file holds once it is read. Everything is in Second Life axes from the start (metres, Z up), whatever
-- the file used, and it has been checked: no part names a vertex, bone, material or picture that is not there.
module Viewer.Upload.Model
  ( -- * Space
    Vec3(..), Quat(..), Affine(..)
  , identity, translation, moveOf, linearPart, columns
  , compose, applyPoint, applyDirection, determinant, inverse
  , fromTRS, toTRS, isFlat, isSheared, splitPlace, isFinite
    -- * The scene
  , Scene(..), Object(..), Mesh(..), Part(..), Skin(..), Material(..), Alpha(..), Image(..), Unused(..)
  , vertexCount, triangleCount, objectMesh, restPlacement
    -- * What we tell the creator
  , Finding(..), Level(..), Kind(..)
  ) where

import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word16, Word32)
import GHC.Generics (Generic)

data Vec3 = Vec3 Double Double Double
  deriving (Show, Eq, Generic, NFData)

-- | x y z w, unit length.
data Quat = Quat Double Double Double Double
  deriving (Show, Eq, Generic, NFData)

-- | A 3x4 matrix, row by row: three columns that turn, scale and skew, and a fourth that moves.
data Affine = Affine
  Double Double Double Double
  Double Double Double Double
  Double Double Double Double
  deriving (Show, Eq, Ord, Generic, NFData)

identity :: Affine
identity = translation (Vec3 0 0 0)
{-# INLINE identity #-}

translation :: Vec3 -> Affine
translation (Vec3 x y z) = Affine 1 0 0 x  0 1 0 y  0 0 1 z
{-# INLINE translation #-}

-- | Where the origin goes.
moveOf :: Affine -> Vec3
moveOf (Affine _ _ _ x _ _ _ y _ _ _ z) = Vec3 x y z
{-# INLINE moveOf #-}

-- | The same matrix without its move.
linearPart :: Affine -> Affine
linearPart (Affine a b c _ d e f _ g h i _) = Affine a b c 0  d e f 0  g h i 0
{-# INLINE linearPart #-}

-- | Where the three axes go.
columns :: Affine -> (Vec3, Vec3, Vec3)
columns (Affine a b c _ d e f _ g h i _) = (Vec3 a d g, Vec3 b e h, Vec3 c f i)
{-# INLINE columns #-}

-- | @compose outer inner@: first inner, then outer.
compose :: Affine -> Affine -> Affine
compose m@(Affine a b c _ d e f _ g h i _) n@(Affine _ _ _ x _ _ _ y _ _ _ z) =
  Affine p0 q0 r0 mx  p1 q1 r1 my  p2 q2 r2 mz
  where
    (u, v, w)     = columns n
    Vec3 p0 p1 p2 = turn u
    Vec3 q0 q1 q2 = turn v
    Vec3 r0 r1 r2 = turn w
    Vec3 mx my mz = applyPoint m (Vec3 x y z)
    turn (Vec3 s t o) = Vec3 (a * s + b * t + c * o) (d * s + e * t + f * o) (g * s + h * t + i * o)
{-# INLINABLE compose #-}

applyPoint :: Affine -> Vec3 -> Vec3
applyPoint (Affine a b c x d e f y g h i z) (Vec3 s t o) =
  Vec3 (a * s + b * t + c * o + x) (d * s + e * t + f * o + y) (g * s + h * t + i * o + z)
{-# INLINE applyPoint #-}

applyDirection :: Affine -> Vec3 -> Vec3
applyDirection (Affine a b c _ d e f _ g h i _) (Vec3 s t o) =
  Vec3 (a * s + b * t + c * o) (d * s + e * t + f * o) (g * s + h * t + i * o)
{-# INLINE applyDirection #-}

-- | Negative = the matrix mirrors.
determinant :: Affine -> Double
determinant (Affine a b c _ d e f _ g h i _) = a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)
{-# INLINE determinant #-}

-- | Nothing for a matrix that squashes everything flat.
inverse :: Affine -> Maybe Affine
inverse m@(Affine a b c x d e f y g h i z)
  | isFlat m || not (isFinite whole) = Nothing
  | otherwise                        = Just whole
  where
    k = 1 / determinant m
    turned = Affine (k * (e * i - f * h)) (k * (c * h - b * i)) (k * (b * f - c * e)) 0
                    (k * (f * g - d * i)) (k * (a * i - c * g)) (k * (c * d - a * f)) 0
                    (k * (d * h - e * g)) (k * (b * g - a * h)) (k * (a * e - b * d)) 0
    Vec3 bx by bz = applyDirection turned (Vec3 (-x) (-y) (-z))
    whole = compose (translation (Vec3 bx by bz)) turned
{-# INLINABLE inverse #-}

fromTRS :: Vec3 -> Quat -> Vec3 -> Affine
fromTRS (Vec3 x y z) (Quat qx qy qz qw) (Vec3 sx sy sz) = Affine
  ((1 - 2 * (qy * qy + qz * qz)) * sx) (2 * (qx * qy - qz * qw) * sy) (2 * (qx * qz + qy * qw) * sz) x
  (2 * (qx * qy + qz * qw) * sx) ((1 - 2 * (qx * qx + qz * qz)) * sy) (2 * (qy * qz - qx * qw) * sz) y
  (2 * (qx * qz - qy * qw) * sx) (2 * (qy * qz + qx * qw) * sy) ((1 - 2 * (qx * qx + qy * qy)) * sz) z
{-# INLINABLE fromTRS #-}

-- | Move, turn and scale, when the matrix is no more than that. A mirroring matrix gets a negative X scale.
toTRS :: Affine -> Maybe (Vec3, Quat, Vec3)
toTRS m
  | isFlat m || isSheared m = Nothing
  | otherwise               = Just (moveOf m, turnOf (over sx cx) (over sy cy) (over sz cz), Vec3 sx sy sz)
  where
    (cx, cy, cz) = columns m
    sx = (if determinant m < 0 then negate else id) (size cx)
    sy = size cy
    sz = size cz
    over s (Vec3 x y z) = Vec3 (x / s) (y / s) (z / s)
{-# INLINABLE toTRS #-}

-- | The turn whose axes are these three unit vectors. It divides by the largest of the four numbers it could divide by.
turnOf :: Vec3 -> Vec3 -> Vec3 -> Quat
turnOf (Vec3 a d g) (Vec3 b e h) (Vec3 c f i)
  | w >= x && w >= y && w >= z = quat (h - f) (c - g) (d - b) w
  | x >= y && x >= z           = quat x (b + d) (c + g) (h - f)
  | y >= z                     = quat (b + d) y (f + h) (c - g)
  | otherwise                  = quat (c + g) (f + h) z (d - b)
  where
    w = 1 + a + e + i
    x = 1 + a - e - i
    y = 1 - a + e - i
    z = 1 - a - e + i
    quat p q r s = let n = sqrt (p * p + q * q + r * r + s * s) in Quat (p / n) (q / n) (r / n) (s / n)
{-# INLINABLE turnOf #-}

-- | A scale of zero in some direction, or axes that all lie in one plane.
isFlat :: Affine -> Bool
isFlat m = any (< 1e-9) [lx, ly, lz] || abs (determinant m) < 1e-9 * lx * ly * lz
  where
    (cx, cy, cz) = columns m
    (lx, ly, lz) = (size cx, size cy, size cz)
{-# INLINABLE isFlat #-}

-- | The axes are no longer at right angles, which move + turn + scale cannot say.
isSheared :: Affine -> Bool
isSheared m = skew cx cy || skew cy cz || skew cx cz
  where
    (cx, cy, cz) = columns m
    skew p@(Vec3 a b c) q@(Vec3 d e f) = abs (a * d + b * e + c * f) > 1e-4 * size p * size q
{-# INLINABLE isSheared #-}

-- | Second Life can move, turn and scale an object, but not mirror or skew it. So that has to go into the points of its mesh.
-- The answer is what goes into them, and the place that is left for the object.
--
-- Of a mirrored object only the mirror goes in, and always the same one. So all mirrored copies need the same points, however
-- they are turned and scaled, and share one asset; each asset costs money. Of a skewed object everything goes in but its move.
splitPlace :: Affine -> (Maybe Affine, Affine)
splitPlace world
  | isSheared world       = (Just (linearPart world), translation (moveOf world))
  | determinant world < 0 = (Just mirror, compose world mirror)     -- a mirror undoes itself
  | otherwise             = (Nothing, world)
  where mirror = Affine (-1) 0 0 0  0 1 0 0  0 0 1 0
{-# INLINABLE splitPlace #-}

isFinite :: Affine -> Bool
isFinite (Affine a b c x d e f y g h i z) = all (\v -> not (isNaN v || isInfinite v)) [a, b, c, x, d, e, f, y, g, h, i, z]
{-# INLINABLE isFinite #-}

size :: Vec3 -> Double
size (Vec3 x y z) = sqrt (x * x + y * y + z * z)
{-# INLINE size #-}

data Scene = Scene
  { sceneObjects   :: V.Vector Object
  , sceneMeshes    :: V.Vector Mesh   -- ^ where some are exactly the same, all objects show the first of them, and nobody the others
  , sceneMaterials :: V.Vector Material
  , sceneImages    :: V.Vector Image
  , sceneSkins     :: V.Vector Skin
  , sceneUnused    :: Unused
  } deriving (Show, Eq, Generic, NFData)

-- | One thing the creator placed. Objects with the same shape share one mesh. The reader limits the triangles of all meshes
-- together; whoever draws each object has to limit the sum over the objects, which can be ten thousand times as many.
data Object = Object
  { objectName   :: Text
  , objectMeshId :: Int
  , objectWorld  :: Affine   -- ^ the identity for a skinned object: its bones place it
  , objectSkin   :: Int      -- ^ -1 = none
  } deriving (Show, Eq, Generic, NFData)

data Mesh = Mesh
  { meshName  :: Text
  , meshParts :: [Part]
  } deriving (Show, Eq, Generic, NFData)

-- | The triangles of one material.
data Part = Part
  { partMaterial   :: Int                 -- ^ -1 = none
  , partPositions  :: VS.Vector Float     -- ^ x y z for each vertex, always real numbers
  , partNormals    :: VS.Vector Float     -- ^ x y z for each vertex, length 1; or empty
  , partUvs        :: VS.Vector Float     -- ^ u v for each vertex; or empty
  , partJoints     :: VS.Vector Word16    -- ^ 4 for each vertex, always a joint of the object's skin; or empty
  , partWeights    :: VS.Vector Float     -- ^ 4 for each vertex, strongest first, sum 1; or empty
  , partIndices    :: VS.Vector Word32    -- ^ 3 for each triangle, always below the vertex count
  , partUnweighted :: Int                 -- ^ vertices the file ties to no bone; they follow the first one here
  , partOverweight :: Int                 -- ^ vertices that had more than 4 bones in the file
  } deriving (Show, Eq, Generic, NFData)

data Skin = Skin
  { skinJoints       :: V.Vector Text
  , skinInverseBinds :: V.Vector Affine   -- ^ mesh space to the space of each joint
  , skinRest         :: V.Vector Affine   -- ^ where each joint stands in the file
  } deriving (Show, Eq, Generic, NFData)

data Alpha = Opaque | Mask Double | Blend
  deriving (Show, Eq, Generic, NFData)

-- | Pictures are indices into 'sceneImages', -1 = none.
data Material = Material
  { materialName      :: Text
  , materialColour    :: (Double, Double, Double, Double)
  , materialMetallic  :: Double
  , materialRoughness :: Double
  , materialEmissive  :: Vec3
  , materialAlpha     :: Alpha
  , materialTwoSided  :: Bool
  , materialColourMap, materialNormalMap, materialRoughMap, materialGlowMap :: Int
  } deriving (Show, Eq, Generic, NFData)

data Image = Image
  { imageName   :: Text
  , imageMime   :: Text         -- ^ told from the bytes where they can tell
  , imageBytes  :: ByteString   -- ^ as they lie in the file, not decoded; look at the size before you do that
  , imageWidth  :: Int          -- ^ 0 x 0 = the header could not be read
  , imageHeight :: Int
  } deriving (Show, Eq, Generic, NFData)

-- | What the file holds and Second Life cannot use.
data Unused = Unused
  { unusedAnimations, unusedShapeKeys, unusedCameras, unusedLights, unusedColours, unusedUvMaps, unusedLines :: Int
  } deriving (Show, Eq, Generic, NFData)

vertexCount :: Part -> Int
vertexCount p = VS.length (partPositions p) `quot` 3
{-# INLINE vertexCount #-}

triangleCount :: Part -> Int
triangleCount p = VS.length (partIndices p) `quot` 3
{-# INLINE triangleCount #-}

objectMesh :: Scene -> Object -> Mesh
objectMesh s o = maybe (Mesh (objectName o) []) id (sceneMeshes s V.!? objectMeshId o)
{-# INLINE objectMesh #-}

-- | Mesh space to the world as the file shows it. A skinned mesh stands where its bones hold it, so its own size alone
-- says nothing (a skeleton with scale 0.01 carries a mesh a hundred times too large).
restPlacement :: Scene -> Object -> Affine
restPlacement s o = maybe (objectWorld o) id $ do
  skin <- sceneSkins s V.!? objectSkin o
  compose <$> skinRest skin V.!? 0 <*> skinInverseBinds skin V.!? 0
{-# INLINABLE restPlacement #-}

-- | Only 'MustFix' stops an upload: the file cannot be read, or Second Life would refuse what is in it. Everything else is
-- advice, and the creator decides.
data Level = MustFix | ShouldFix | GoodToKnow
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

-- | One thing the creator should hear about, in words for somebody who never read a manual.
data Finding = Finding
  { findingKind  :: Kind
  , findingLevel :: Level
  , findingWhere :: [Text]   -- ^ names of objects, materials, pictures or files, as the creator typed them
  , findingText  :: Text
  , findingFix   :: [Text]
  } deriving (Show, Eq, Generic, NFData)

-- | One name for each rule.
data Kind
  -- The file cannot be read at all.
  = FileNotOpened | FileTooBig | NotAModel | OldFormat | FileCutOff | DamagedText | StrangeText
  | CompressedModel | NeedsExtension | DataFileMissing | DataFileRefused
  | TooManyObjects | TooManyPoints | TooManyTriangles | TooManyPictures | TreeTooDeep
  -- Something in it cannot be read, the rest can.
  | DamagedPart | BadTriangles | BadPositions | DamagedDetail | DamagedTree | BadPlacement | FlatScale
  | DamagedBones | PictureMissing | CopiesMissing | NormalsMended
  -- The file is fine, but Second Life or the people who see the object will have trouble.
  | NoTriangles | TooManyMaterials | MaterialTooHeavy | TooLarge | ManyObjects | UnknownBones | TooManyBones | SkeletonSize | OtherSkeleton
  | NoLowerLevels | LevelAlone | LevelsMade | ObjectHeavy | TooSmall | NoThickness | NoUvMap | EmptyTriangles | LoosePoints | InsideOut
  | PointsWithoutWeight | WeightsCut | PictureTooLarge | PictureFormat | MovedPicture | SeveralUvMaps | ShapeKeysOn | EmptyMaterial | LongNames | OnlyColour | NotUsed
  -- One object cannot go up as it is: a lower level, its physics shape or its bones do not fit ("Viewer.Upload.Solid").
  | LevelEmpty | LevelMaterial | LevelParts | LevelTwice | SolidEmpty | SolidTooHeavy | SolidPiece | PartWithoutBone | BonesFlat
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)
