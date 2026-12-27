{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Hangs a mesh with bones on the body that everybody wears in Second Life.
--
-- The joints of a file have axes of their own: some people lay a bone along the arm, others let all of them point the
-- same way. The joints of the body have other axes again. So a matrix from the file is never copied. We ask where the
-- file shows a point that follows a joint, and write the matrix that brings it to the same place when the body's joint
-- stands where the file's joint stands.
module Viewer.Upload.Rig
  ( RigChoice(..), usualRig
  , facingForward, wornSkin, wearMesh, joinSkin, shownBy
  , strangersOnly, atRest
  , otherBuild, standing
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (maximumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import GHC.Float (double2Float, float2Double)
import Linear (V3(..), V4(..))

import Viewer.Skeleton
import Viewer.Upload.Asset (Refused(..), WornSkin(..), mostJoints)
import Viewer.Upload.Corners (turnedOver)
import Viewer.Upload.Model
import Viewer.Upload.Shape

-- | What the creator may choose.
data RigChoice = RigChoice
  { choiceOffsets   :: Bool      -- ^ the body takes the places of the file's joints: for bodies of another build
  , choiceLockScale :: Bool      -- ^ and the body sliders do not stretch them
  , choiceLift      :: Double    -- ^ and it is lifted by so many metres
  } deriving (Show, Eq)

-- | Clothes for the usual body.
usualRig :: RigChoice
usualRig = RigChoice False False 0

-- ------------------------------------------------------------------------------------------------ the body

data BodyJoint = BodyJoint
  { bodyName   :: !Text
  , bodyParent :: !Int       -- ^ -1 = none
  , bodyOffset :: !Vec3      -- ^ from its parent, in metres
  , bodyStance :: !Affine    -- ^ how its axes are turned and stretched when the body is at rest
  }

-- | The 133 bones and 26 collision volumes of our own skeleton, by the numbers it gives them. A bone stands straight. A
-- volume is turned and as large as the part of the body it stands for; a mesh that follows one has to undo that, or it
-- shrinks to a tenth (Viewer.Skeleton, the notes to 'cvBaseScales' and 'cvRestRotTable').
body :: V.Vector BodyJoint
body = V.imap joint defaultSkeleton
  where
    joint i j = BodyJoint (T.pack (jdName j)) (jdParent j) (offset j) (stance (i - cvBaseStart))
    -- Our skeleton counts from the pelvis; the one of Second Life from the ground.
    offset j | jdParent j < 0 = Vec3 0 0 (float2Double defaultPelvisZ)
             | otherwise      = let V3 x y z = jdRestPos j in Vec3 (float2Double x) (float2Double y) (float2Double z)
    stance k = fromMaybe identity (turned <$> cvRestRotTable V.!? k <*> cvBaseScales V.!? k)
    turned (V4 w x y z) (V3 a b c) =
      fromTRS (Vec3 0 0 0) (Quat (float2Double x) (float2Double y) (float2Double z) (float2Double w)) (Vec3 (float2Double a) (float2Double b) (float2Double c))
{-# NOINLINE body #-}

nameOfBody :: Int -> Text
nameOfBody b = maybe "" bodyName (body V.!? b)

-- | The body's joint with this number at rest at some place: the space of the joint to the world.
standing :: Int -> Vec3 -> Affine
standing b place = compose (translation place) (maybe identity bodyStance (body V.!? b))
{-# INLINABLE standing #-}

-- | The joint of the body that a name stands for, and how far away from it a thing with this name sits. That is 0 for
-- its own name and for the short one ("Chest" for "mChest"). The name of an attachment point ("Left Ear") stands for
-- the bone that carries it: every viewer knows that one, and the point moves with it.
bodyJoint :: Text -> Maybe (Int, Vec3)
bodyJoint name = do
  b     <- lookupJointIndex (T.unpack name)
  joint <- body V.!? b
  let own = name == bodyName joint || "m" <> name == bodyName joint
  Just (b, if own then Vec3 0 0 0 else M.findWithDefault (Vec3 0 0 0) name attachmentPoints)

attachmentPoints :: M.Map Text Vec3
attachmentPoints = M.fromList
  [ (T.pack name, Vec3 (float2Double x) (float2Double y) (float2Double z)) | (point, name) <- attachmentPointNames, Just (x, y, z) <- [attachmentJointLocalOffset point] ]
{-# NOINLINE attachmentPoints #-}

-- ------------------------------------------------------------------------------------------------ the file's joints

-- | A joint of the file that the body has too.
data Found = Found
  { foundNumber :: !Int       -- ^ in the file
  , foundBody   :: !Int       -- ^ of the body
  , foundPlace  :: !Vec3      -- ^ where the body's joint stands in the world of the file
  , foundShows  :: !Affine    -- ^ where the file shows a point of the mesh that follows this joint
  }

-- | Mesh space to the world, for a point that follows this joint. The axes of the joint have no part in it: the two
-- matrices of the file contain them once each way. In a file that was saved at rest it is the same for all joints.
shownBy :: Skin -> Int -> Affine
shownBy skin j = fromMaybe identity (compose <$> skinRest skin V.!? j <*> skinInverseBinds skin V.!? j)
{-# INLINABLE shownBy #-}

foundJoints :: Skin -> [Found]
foundJoints skin =
  [ Found j b (zipVec (-) (maybe (Vec3 0 0 0) moveOf (skinRest skin V.!? j)) aside) (shownBy skin j)
  | (j, name) <- zip [0 ..] (V.toList (skinJoints skin)), Just (b, aside) <- [bodyJoint name] ]

-- | One of them for each joint of the body: one that pulls on something before one that does not, then one with the
-- body's own name before one with another name, then the first.
foremost :: Skin -> (Int -> Bool) -> [Found] -> IM.IntMap Found
foremost skin pulls found = IM.fromListWith (\new old -> if rank new < rank old then new else old) [ (foundBody f, f) | f <- found ]
  where rank f = (not (pulls (foundNumber f)), skinJoints skin V.!? foundNumber f /= Just (nameOfBody (foundBody f)), foundNumber f)

-- | Where a joint of the body stands in the world of the file. One that the file does not have stands as far from its
-- parent as in the usual body.
placeOf :: IM.IntMap Found -> Int -> Vec3
placeOf joints b = case (IM.lookup b joints, body V.!? b) of
  (Just f, _)           -> foundPlace f
  (Nothing, Just joint)
    | bodyParent joint >= 0 -> zipVec (+) (placeOf joints (bodyParent joint)) (bodyOffset joint)
    | otherwise             -> bodyOffset joint
  (Nothing, Nothing)    -> Vec3 0 0 0

-- | The same seen from its parent. The parent is the one in the body, whatever the file says.
offsetOf :: IM.IntMap Found -> Int -> Vec3
offsetOf joints b = case bodyParent <$> body V.!? b of
  Just parent | parent >= 0 -> zipVec (-) (placeOf joints b) (placeOf joints parent)
  _                         -> placeOf joints b

-- | How far a joint stands from where the usual body has it, in metres.
astray :: IM.IntMap Found -> Int -> Double
astray joints b = sqrt (x * x + y * y + z * z)
  where Vec3 x y z = zipVec (-) (offsetOf joints b) (maybe (Vec3 0 0 0) bodyOffset (body V.!? b))

-- | How another build than that of the usual body changes a mesh that follows these joints of the file: how many times as far apart they
-- stand as in the body, and the joint that ends up farthest from where the file shows it, in metres. The mesh goes where its joints go,
-- so what moves all of them alike is no trouble. Nothing when a single joint carries it, or when they all stand in one point. The skin
-- is looked at once, however many meshes hang on it.
otherBuild :: Skin -> IS.IntSet -> Maybe (Double, (Text, Double))
otherBuild skin = differs
  where
    found = IM.fromList [ (foundNumber f, (nameOfBody (foundBody f), foundPlace f, placeOf IM.empty (foundBody f))) | f <- foundJoints (facingForward skin) ]
    differs pulls
      | here > 0 && there > 0 = Just (here / there, maximumBy (comparing snd) moved)
      | otherwise             = Nothing
      where
        held  = IM.elems (IM.restrictKeys found pulls)
        file  = fromMiddle [ place | (_, place, _) <- held ]
        usual = fromMiddle [ place | (_, _, place) <- held ]
        here  = sum (map size file)
        there = sum (map size usual)
        moved = [ (name, size (zipVec (-) a b)) | ((name, _, _), a, b) <- zip3 held file usual ]
    fromMiddle places = map (\place -> zipVec (-) place middle) places
      where
        share  = 1 / fromIntegral (max 1 (length places))
        middle = Vec3 (share * sum [ x | Vec3 x _ _ <- places ]) (share * sum [ y | Vec3 _ y _ <- places ]) (share * sum [ z | Vec3 _ _ z <- places ])
    size (Vec3 x y z) = sqrt (x * x + y * y + z * z)
{-# INLINABLE otherBuild #-}

-- | The body of Second Life looks along X and has its left side at Y. The front of glTF is another one: there a body looks along -Y.
-- Each joint would carry its part of the mesh to its own place, and nothing would turn the whole. So the skeleton is turned here, by
-- quarters. Without a joint on the left and its twin on the right nobody can tell, and it stays. The Second Life Viewer does it for -Y
-- (llgltfloader.cpp:1762-1805), and looks at the shoulders only.
facingForward :: Skin -> Skin
facingForward skin
  | turn == identity = skin
  | otherwise        = skin { skinRest = V.map (compose turn) (skinRest skin) }
  where
    places = IM.fromListWith (\_ first -> first) [ (foundBody f, foundPlace f) | f <- foundJoints skin ]
    place name = lookupJointIndex name >>= (`IM.lookup` places)
    -- From the right side to the left one.
    across = [ zipVec (-) l r | part <- ["mCollar", "mShoulder", "mElbow", "mWrist", "mHip", "mKnee"], Just l <- [place (part ++ "Left")], Just r <- [place (part ++ "Right")] ]
    x = sum [ a | Vec3 a _ _ <- across ]
    y = sum [ b | Vec3 _ b _ <- across ]
    turn
      | abs y >= abs x = if y >= 0 then identity else Affine (-1) 0 0 0  0 (-1) 0 0  0 0 1 0
      | x > 0          = Affine 0 (-1) 0 0  1 0 0 0  0 0 1 0
      | otherwise      = Affine 0 1 0 0  (-1) 0 0 0  0 0 1 0

onceEach :: [Int] -> [Int]
onceEach = go IS.empty
  where go _ []            = []
        go seen (b : more) = if IS.member b seen then go seen more else b : go (IS.insert b seen) more

-- ------------------------------------------------------------------------------------------------ the worn skin

-- | What the body needs to wear these meshes, which all hang on one skin of the file; the matrix that has to be worked
-- into their points ('wearMesh' does that); and the names of joints that the body does not have, though points follow
-- them.
wornSkin :: RigChoice -> Skin -> [Mesh] -> Either Refused (WornSkin, Affine, [Text])
wornSkin choice skin meshes = do
  back <- maybe (Left FlatBones) Right (inverse bake)
  when (length pullers > mostJoints) (Left (OverJointLimit (length pullers)))
  let -- The body's joint at rest, undone; then the way from the points as we write them to where the file shows them.
      bind b = let f = IM.findWithDefault (Found (-1) b (placeOf joints b) bake) b joints
               in compose (fromMaybe identity (inverse (standing b (foundPlace f)))) (compose (foundShows f) back)
      worn = WornSkin
        { wornJoints       = V.fromList (map nameOfBody chosen)
        , wornInverseBinds = V.fromList (map bind chosen)
        , wornOffsets      = if choiceOffsets choice then Just (V.fromList (map (offsetOf joints) chosen)) else Nothing
        , wornLockScale    = choiceOffsets choice && choiceLockScale choice
        , wornPelvisOffset = if choiceOffsets choice then choiceLift choice else 0 }
  Right (worn, bake, [ name | (j, name) <- zip [0 ..] (V.toList (skinJoints skin)), pulls j, isNothing (bodyJoint name) ])
  where
    pulling = pullingJoints (V.length (skinJoints skin)) meshes
    pulls j = fromMaybe False (pulling VU.!? j)
    bake    = shownBy skin (fromMaybe 0 (VU.findIndex id pulling))
    found   = foundJoints skin
    joints  = foremost skin pulls found
    -- Points that have lost all their joints follow the pelvis, so then it has to be there.
    pullers = let own = onceEach [ foundBody f | f <- found, pulls (foundNumber f) ]
              in own ++ [ 0 | 0 `notElem` own, anyLost (known skin) meshes ]
    everyone = onceEach (map foundBody found)
    chosen
      | not (choiceOffsets choice) = pullers
      | length together <= mostJoints = together
      -- Too many: first those that points follow, then those that stand elsewhere than in the usual body.
      | otherwise = pullers ++ take (mostJoints - length pullers) (sortOn ((<= 0.0001) . astray joints) (filter (`notElem` pullers) everyone))
      where together = everyone ++ filter (`notElem` everyone) pullers
{-# INLINABLE wornSkin #-}

-- | For each joint of the file: does the body have it?
known :: Skin -> VU.Vector Bool
known skin = VU.fromList (map (isJust . bodyJoint) (V.toList (skinJoints skin)))

-- | The weight in place k of a table, if it pulls on a joint for which something holds.
pull :: VU.Vector Bool -> Part -> Int -> Float
pull good p k
  | w > 0 && maybe False (\j -> fromMaybe False (good VU.!? fromIntegral j)) (partJoints p VS.!? k) = w
  | otherwise = 0
  where w = partWeights p `at` k
{-# INLINE pull #-}

-- | The joints that pull on a point of some triangle.
pullingJoints :: Int -> [Mesh] -> VU.Vector Bool
pullingJoints count meshes = VU.create $ do
  marks <- VUM.replicate count False
  forM_ (concatMap meshParts meshes) $ \p ->
    VS.forM_ (partIndices p) $ \c ->
      forM_ [4 * fromIntegral c .. 4 * fromIntegral c + 3] $ \k -> do
        let j = maybe count fromIntegral (partJoints p VS.!? k)
        when (j < count && partWeights p `at` k > 0) (VUM.write marks j True)
  pure marks

-- | Is there a point of some triangle that follows none of these joints?
anyLost :: VU.Vector Bool -> [Mesh] -> Bool
anyLost good = any (\p -> VS.any (\c -> all (\k -> pull good p k <= 0) [4 * fromIntegral c .. 4 * fromIntegral c + 3]) (partIndices p)) . concatMap meshParts

-- | A mesh the way the worn skin needs it: its points where the file shows them, and its joints by their new numbers. The
-- weights of joints that the body does not have are dropped, and the others make up for them.
wearMesh :: Skin -> WornSkin -> Affine -> Mesh -> Mesh
wearMesh skin worn bake mesh = baked { meshParts = map (retied numbers pelvis) (meshParts baked) }
  where
    baked   = bakeMesh bake mesh
    places  = M.fromList (zip (V.toList (wornJoints worn)) [0 ..])
    pelvis  = M.findWithDefault 0 (nameOfBody 0) places
    numbers = VU.fromList [ maybe (-1) (\(b, _) -> M.findWithDefault (-1) (nameOfBody b) places) (bodyJoint name) | name <- V.toList (skinJoints skin) ]
{-# INLINABLE wearMesh #-}

retied :: VU.Vector Int -> Int -> Part -> Part
retied numbers pelvis p
  | VS.null (partJoints p) = p
  | otherwise              = p { partJoints = joints, partWeights = weights }
  where
    n    = vertexCount p
    good = VU.map (>= 0) numbers
    (joints, weights) = runST $ do
      js <- VSM.replicate (4 * n) 0
      ws <- VSM.replicate (4 * n) 0
      let point !i
            | i >= n    = pure ()
            | otherwise = do
                let total = sum [ float2Double (pull good p k) | k <- [4 * i .. 4 * i + 3] ]
                if total > 0 then ties (4 * i + 4) (4 * i) (4 * i) total
                             else VSM.write js (4 * i) (fromIntegral pelvis) >> VSM.write ws (4 * i) 1
                point (i + 1)
          -- The order stays: they were strongest first, and they still are.
          ties !end !from !to !total
            | from >= end = pure ()
            | w > 0       = do
                VSM.write js to (fromIntegral (fromMaybe 0 (numbers VU.!? maybe 0 fromIntegral (partJoints p VS.!? from))))
                VSM.write ws to (double2Float (float2Double w / total))
                ties end (from + 1) (to + 1) total
            | otherwise   = ties end (from + 1) to total
            where w = pull good p from
      point 0
      (,) <$> VS.unsafeFreeze js <*> VS.unsafeFreeze ws

-- ------------------------------------------------------------------------------------------------ taken off its joints

-- | The joints that pull on a mesh, if the body does not have a single one of them; otherwise none. Such a mesh cannot be
-- worn, so it becomes an ordinary object ('atRest').
strangersOnly :: Skin -> Mesh -> [Text]
strangersOnly skin mesh
  | any (isJust . bodyJoint) names = []
  | otherwise                      = names
  where names = [ name | (name, True) <- zip (V.toList (skinJoints skin)) (VU.toList (pullingJoints (V.length (skinJoints skin)) [mesh])) ]
{-# INLINABLE strangersOnly #-}

-- | A mesh taken off its joints, with every point where the file shows it: where each of its joints would have it, by their
-- weights. A part without weights stands where the first joint puts it.
atRest :: Skin -> Mesh -> Either Refused Mesh
atRest skin mesh = (\parts -> mesh { meshParts = parts }) <$> mapM part (meshParts mesh)
  where
    spaces   = V.generate (V.length (skinJoints skin)) (shownBy skin)
    uprights = V.map uprightOn spaces
    of' table j = fromMaybe identity (table V.!? j)
    part p
      | triangleCount p > 0 && isFlat space = Left FlatBones
      | otherwise = Right p
          { partPositions = eachNumbered (followed applyPoint spaces) (partPositions p)
          , partNormals   = eachNumbered (\i -> unit . followed (\m -> unit . applyDirection m) uprights i) (partNormals p)
          , partIndices   = if determinant space < 0 then turnedOver (partIndices p) else partIndices p
          , partJoints    = VS.empty, partWeights = VS.empty }
      where
        -- What the strongest joint does to the first point: a skeleton is flat or mirrored as a whole.
        space   = of' spaces (joint (4 * cornerAt (partIndices p) 0))
        joint k = maybe 0 fromIntegral (partJoints p VS.!? k)
        followed act table i v = case [ (w, act (of' table (joint k)) v) | k <- [4 * i .. 4 * i + 3], let w = float2Double (partWeights p `at` k), w > 0 ] of
          []   -> act (of' table 0) v
          ties -> let total = sum (map fst ties) in foldl' (\so (w, there) -> zipVec (+) so (mapVec (* (w / total)) there)) (Vec3 0 0 0) ties
{-# INLINABLE atRest #-}

-- | A level that hangs on another skin of the file than the main object, put onto that one: joints with the same name are
-- the same, the others are added at the end, and the points move into the mesh space of the main object.
joinSkin :: Skin -> Skin -> Mesh -> (Skin, Mesh)
joinSkin main other mesh = (more, moved { meshParts = map renumbered (meshParts moved) })
  where
    -- From one mesh space into the other by way of the world.
    across  = maybe identity (`compose` shownBy other 0) (inverse (shownBy main 0))
    moved   = bakeMesh across mesh
    count   = V.length (skinJoints main)
    named   = M.fromListWith (\_ first -> first) (zip (V.toList (skinJoints main)) [0 ..])
    added   = V.filter ((`M.notMember` named) . (\j -> fromMaybe "" (skinJoints other V.!? j))) (V.enumFromN 0 (V.length (skinJoints other)))
    more    = Skin (skinJoints main <> V.mapMaybe (skinJoints other V.!?) added)
                   (skinInverseBinds main <> V.map (\j -> compose (fromMaybe identity (skinInverseBinds other V.!? j)) (fromMaybe identity (inverse across))) added)
                   (skinRest main <> V.map (\j -> fromMaybe identity (skinRest other V.!? j)) added)
    places  = IM.fromList (zip (V.toList added) [count ..])
    numbers = V.imap (\j name -> fromMaybe (IM.findWithDefault 0 j places) (M.lookup name named)) (skinJoints other)
    renumbered p = p { partJoints = VS.map (\j -> fromIntegral (fromMaybe 0 (numbers V.!? fromIntegral j))) (partJoints p) }
{-# INLINABLE joinSkin #-}
