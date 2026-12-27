{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
-- | How high an avatar's skeleton stands: every avatar at its own height (lane-AVATAR 2026-12-22).
--
-- The server sends one position per avatar, the middle of its body box. A standing avatar's root (the pelvis) is
-- that position, minus half the body size, plus the distance from pelvis to foot, plus two hover values. Body size
-- and pelvis to foot come from the avatar's own shape and from the joint positions its worn meshes bring. An avatar
-- seated on an object has no standing part: its position is the root, and only the appearance hover is added.
--
-- The base of every root in the viewer is the rule for the DEFAULT body. On top of it each avatar gets ONE number
-- per frame, @dz@: how much higher its skeleton stands than that rule puts it, in metres, along the avatar's own up
-- axis. The body, the attachments, the name tag and our own camera all add the same dz.
--
-- Ported from the Second Life viewer (https://github.com/secondlife/viewer, commit 7cf7086a):
-- indra/llappearance/llavatarappearance.cpp (computeBodySize) and indra/newview/llvoavatar.cpp
-- (updateRootPositionAndRotation, and the ground-sit block of updateCharacter).
-- Copyright (C) 2010, Linden Research, Inc., LGPL 2.1.
--
-- PIN class: FREE (pure, POD in, POD out). The maps are read and written by hs-render only (app/OpenGirl.hs,
-- [ROOTLIFT], PIN_RENDER).
module Viewer.Avatar.RootLift
  ( RootLift(..)
  , rootLiftEnabled
    -- * One shape
  , bodyMeasures
  , shapeRootLift
  , meshBonesLift
  , overridesToFeed
    -- * One frame
  , rootOnSeat
  , rootDz
  , stepRootDz
    -- * The root itself
  , avatarRootPos
  , rootEyeZ
  , raiseZ
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Word (Word32)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import Linear (V3(..))
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID)
import TransformModel (Pos(..), Rot, SL, rotateVector)
import Viewer.Skeleton (JointDef(..), defaultBodySize, defaultPelvisToFoot, defaultSkeleton, lookupJointIndex)
import Viewer.VisualParams (AvatarDistortions(..), emptyDistortions)

-- | What one avatar's shape and worn meshes say about its height, in metres. Kept from one appearance to the next.
data RootLift
  = MeshBones !Float
    -- ^ The shape is not here yet, but a worn mesh has moved joints already: how much longer pelvis to foot of the
    -- default bones is with them. Those bones are drawn until the shape comes.
  | RootLift
  { rlStand :: !Float
    -- ^ Root above the server's position when standing: hover slider - 0.5 * body size + pelvis to foot.
  , rlHover :: !Float
    -- ^ The appearance hover (AvatarAppearance, AppearanceHover block, z). Standing and seated avatars both get it.
  } deriving (Eq, Show)

-- | Default ON. @OPENGIRL_ROOT_LIFT=0@ = the old picture: everybody at the default body's height, seated avatars
-- included. The engine's resolver reads the same variable (scene_resolve.cpp rootLiftOn).
{-# NOINLINE rootLiftEnabled #-}
rootLiftEnabled :: Bool
rootLiftEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ROOT_LIFT"
  pure $! v /= Just "0"

-- | The default body's root above the server's position (0.1256 m).
defaultLift :: Float
defaultLift = (-0.5) * defaultBodySize + defaultPelvisToFoot

-- | A number that can go into a matrix.
usable :: Float -> Bool
usable x = not (isNaN x || isInfinite x)

-- | Skeleton index of a joint by name. An unknown name gives the pelvis; root-lift-selftest checks the ten names.
joint :: String -> Int
joint = fromMaybe 0 . lookupJointIndex

jPelvis, jTorso, jChest, jNeck, jHead, jSkull, jHip, jKnee, jAnkle, jFoot :: Int
jPelvis = joint "mPelvis"
jTorso  = joint "mTorso"
jChest  = joint "mChest"
jNeck   = joint "mNeck"
jHead   = joint "mHead"
jSkull  = joint "mSkull"
jHip    = joint "mHipLeft"
jKnee   = joint "mKneeLeft"
jAnkle  = joint "mAnkleLeft"
jFoot   = joint "mFootLeft"

-- | (body size, pelvis to foot) in metres: computeBodySize over one shape. A joint sits where the worn mesh puts it
-- (the override map), else at its rest position plus the shape's offset, which is the solver's own order
-- (PaletteEngine.hs computeAndPokeWorldMatrices). Each distance is scaled by the parent's height scale.
{-# INLINE bodyMeasures #-}
bodyMeasures :: AvatarDistortions -> Map Int (V3 Float) -> (Float, Float)
bodyMeasures dist overrides = (size, p2f)
  where
    zOf :: Vector (V3 Float) -> Int -> Float
    zOf v i = case v V.!? i of
      Just (V3 _ _ z) -> z
      Nothing         -> 0
    restZ i = case defaultSkeleton V.!? i of
      Just j  -> let V3 _ _ z = jdRestPos j in z
      Nothing -> 0
    posZ i = case Map.lookup i overrides of
      Just (V3 _ _ z) -> z
      Nothing         -> restZ i + zOf (adOffsets dist) i
    sclZ i = 1 + zOf (adScales dist) i
    p2f = posZ jHip * sclZ jPelvis - posZ jKnee * sclZ jHip - posZ jAnkle * sclZ jKnee - posZ jFoot * sclZ jAnkle
    -- sqrt 2 is the reference's own correction from the skull joint to the top of the head.
    size = p2f + sqrt 2 * (posZ jSkull * sclZ jHead) + posZ jHead * sclZ jNeck + posZ jNeck * sclZ jChest
               + posZ jChest * sclZ jTorso + posZ jTorso * sclZ jPelvis

-- | The height numbers of one avatar: its shape (with both hover values) and the joint positions its meshes bring.
-- A number that is not finite falls back to the default body's.
{-# INLINE shapeRootLift #-}
shapeRootLift :: AvatarDistortions -> Map Int (V3 Float) -> RootLift
shapeRootLift dist overrides = RootLift (if usable stand then stand else defaultLift) (if usable hover then hover else 0)
  where
    (size, p2f) = bodyMeasures dist overrides
    stand = adHoverSlider dist - 0.5 * size + p2f
    hover = adAppearanceHover dist

-- | The same for an avatar whose shape is not here yet: its slot holds the default bones with the joint positions its
-- meshes bring. What they do to pelvis to foot goes on top of the rule for an avatar without a shape ("rootDz").
{-# INLINE meshBonesLift #-}
meshBonesLift :: Map Int (V3 Float) -> RootLift
meshBonesLift overrides = MeshBones (if usable longer then longer else 0)
  where longer = snd (bodyMeasures emptyDistortions overrides) - snd (bodyMeasures emptyDistortions Map.empty)

-- | The avatars whose mesh joint positions are not the ones their slot was last fed with. Arguments: the positions
-- now, those of the last feed. The positions themselves are compared, not only how many there are: another body can
-- move as many joints to other places. An unchanged avatar has the same map object, so that costs one pointer look.
{-# INLINE overridesToFeed #-}
overridesToFeed :: Map LLUUID (Map Int (V3 Float)) -> Map LLUUID (Map Int (V3 Float)) -> [LLUUID]
overridesToFeed now fed = [ u | (u, m) <- Map.toList now, maybe True (differs m) (Map.lookup u fed) ]
  where differs !a !b = not (isTrue# (reallyUnsafePtrEquality# a b)) && a /= b

-- | Does this parent id mean "seated on an object" for the root rule? False with the switch off, so that the old
-- rule stays as it was.
{-# INLINE rootOnSeat #-}
rootOnSeat :: Word32 -> Bool
rootOnSeat parentId = rootLiftEnabled && parentId /= 0

-- | The per-frame rule. Arguments: seated on an object, the server's size of the avatar (soScaleZ, metres), its
-- height numbers (Nothing = its shape is not here yet).
--
-- Sitting on the ground is the standing rule: the reference leaves the hover out while it runs the sit motion and
-- adds it right after (updateCharacter), so the drawn root has it.
--
-- No shape yet: the default skeleton is drawn, and the server's size is known from the first object update. Half the
-- difference in size puts the default feet where the avatar's own feet will be; joints that a worn mesh has moved
-- already ("MeshBones") add what they do to the legs. A missing or silly size = no lift from the size. (With a hover
-- slider that is not 0 the feet still move when the shape comes: the server's size has the slider in it.)
{-# INLINE rootDz #-}
rootDz :: Bool -> Float -> Maybe RootLift -> Float
rootDz onSeat scaleZ mLift = case mLift of
  Just (RootLift stand hover) | onSeat    -> hover
                              | otherwise -> stand + hover - defaultLift
  Just (MeshBones longer)     | onSeat    -> 0
                              | otherwise -> bySize + longer
  Nothing                     | onSeat    -> 0
                              | otherwise -> bySize
  where
    bySize | scaleZ >= 0.5 && scaleZ <= 4 = 0.5 * (defaultBodySize - scaleZ)
           | otherwise                    = 0

-- | One frame: the height numbers, last frame's dz map and this frame's avatars (id, seated on an object, soScaleZ)
-- give this frame's map and the avatars whose dz is not last frame's (new ones included). When nothing changed, last
-- frame's map comes back as it is: two lookups per avatar and no new map.
{-# INLINE stepRootDz #-}
stepRootDz :: Map LLUUID RootLift -> Map LLUUID Float -> [(LLUUID, Bool, Float)] -> (Map LLUUID Float, Set LLUUID)
stepRootDz lifts prev rows
  | null changed && Map.size prev == nRows = (prev, Set.empty)
  | otherwise =
      let !next | Map.size grown == nRows = grown
                | otherwise               = Map.restrictKeys grown (Set.fromList [ u | (u, _, _) <- rows ])
          !moved = Set.fromList (map fst changed)
      in (next, moved)
  where
    nRows   = length rows
    changed = [ (u, dz) | (u, onSeat, sz) <- rows
                        , let !dz = rootDz onSeat sz (Map.lookup u lifts)
                        , Map.lookup u prev /= Just dz ]
    grown   = Map.union (Map.fromList changed) prev

-- | Add a lift to a height. No lift leaves the number bit for bit as it was.
{-# INLINE raiseZ #-}
raiseZ :: Float -> Float -> Float
raiseZ dz z = if dz == 0 then z else z + dz

-- | The root as drawn: the avatar's world position, the default body's lift unless it is seated on an object, then
-- dz along the avatar's own up axis. Arguments: seated on an object, dz, the drawn rotation, the world position.
{-# INLINE avatarRootPos #-}
avatarRootPos :: Bool -> Float -> Rot SL -> Pos SL -> Pos SL
avatarRootPos onSeat dz rot (Pos (V3 x y z))
  | dz == 0   = Pos base
  | otherwise = Pos (base + rotateVector rot (V3 0 0 dz))
  where
    base = V3 x y (if onSeat then z else z - 0.5 * defaultBodySize + defaultPelvisToFoot)

-- | Eye height above the server's position, for our own camera. Arguments: seated on an object, dz, the eye joint's
-- height above the root.
{-# INLINE rootEyeZ #-}
rootEyeZ :: Bool -> Float -> Float -> Float
rootEyeZ onSeat dz eyeZ
  | onSeat    = raiseZ dz eyeZ
  | otherwise = raiseZ dz ((-0.5) * defaultBodySize + defaultPelvisToFoot + eyeZ)
