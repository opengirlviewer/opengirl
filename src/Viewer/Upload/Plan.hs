{-# LANGUAGE OverloadedStrings #-}
-- | From the objects of a file to the assets that have to be uploaded, and where each object goes.
--
-- An object can bring its own levels of detail and its physics shape: other objects with its name and an ending. Objects
-- that look the same share one asset, because each asset costs money.
module Viewer.Upload.Plan
  ( Plan(..), Planned(..), Placement(..)
  , makePlan, roomier, planJson
    -- * For the test
  , Role(..), roleOf, Family(..), familiesOf, makePlanWithin, mostTogether
  ) where

import Control.Monad (join)
import qualified Data.Aeson as A
import Data.Aeson ((.=))
import qualified Data.Aeson.Key as K
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (mapAccumL, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

import Viewer.Upload.Cost (downloadWeight, piecesWeight)
import Viewer.Upload.Encode
import Viewer.Upload.Model
import Viewer.Upload.Rig
import Viewer.Upload.Shape

data Plan = Plan
  { planAssets     :: [Planned]           -- ^ each of them is uploaded once
  , planPlacements :: [Placement]         -- ^ the objects that can be uploaded, in the order of the file
  , planRefused    :: [(Text, Refused)]   -- ^ the others, by name
  } deriving (Show, Eq)

data Planned = Planned
  { plannedSource  :: Source      -- ^ what it was made from, for the proof
  , plannedAsset   :: Asset
  , plannedUnknown :: [Text]      -- ^ bones that points follow and the body does not have; if it has none of them, the asset has no skin
  , plannedMade    :: [Block]     -- ^ levels that the file does not bring: we have made them ("Viewer.Upload.Levels")
  } deriving (Show, Eq)

-- | One object in the world: a point of the asset's cube of side 1 is scaled, turned, and then moved.
data Placement = Placement
  { placementName     :: Text
  , placementAsset    :: Int      -- ^ which of the assets, from 0
  , placementPosition :: Vec3
  , placementTurn     :: Quat
  , placementScale    :: Vec3     -- ^ always above 0
  } deriving (Show, Eq)

-- ------------------------------------------------------------------------------------------------ names

-- | What the name of an object says: whose level it is, and which one. Capital and small letters are the same.
data Role = Role { roleName, roleNumber :: Text, roleBlock :: Block }
  deriving (Show, Eq)

-- | "Chair_LOD1.001" is a low level of "Chair". The endings are those of Linden's uploader
-- (llmodelpreview.cpp:122-134 of the Second Life Viewer), and some that people use beside them.
roleOf :: Text -> Role
roleOf name = case [ (T.dropEnd (T.length ending) whole, block) | (ending, block) <- endings, T.toLower (T.takeEnd (T.length ending) whole) == ending, T.length whole > T.length ending ] of
  (start, block) : _ -> let (base, inside) = withoutNumber start in Role (T.toLower base) (if T.null inside then behind else inside) block
  []                 -> Role (T.toLower whole) behind HighBlock
  where
    (whole, behind) = withoutNumber name
    endings = [ ("_lod3", HighBlock), ("_high", HighBlock), ("_lod2", MediumBlock), ("_med", MediumBlock), ("_medium", MediumBlock), ("_lod1", LowBlock), ("_low", LowBlock)
              , ("_lod0", LowestBlock), ("_lowest", LowestBlock), ("_phys", PhysicsBlock), ("_physics", PhysicsBlock) ]
{-# INLINABLE roleOf #-}

-- | Blender puts ".001" behind a name that is taken.
withoutNumber :: Text -> (Text, Text)
withoutNumber name = case T.breakOnEnd "." name of
  (before, digits) | T.length before > 1, T.length digits >= 3, T.all isDigit digits -> (T.dropEnd 1 before, digits)
  _                                                                                  -> (name, "")

-- | An object that is shown, the object its levels were made for (mostly itself), and those levels.
data Family level = Family { familyObject, familyModel :: Object, familyLevels :: [level] }

-- | The objects that are shown, and levels that are one too many. A level without a main object is shown itself.
familiesOf :: V.Vector Object -> ([Family (Block, Object)], [(Text, Refused)])
familiesOf = familiesWith (const id)

-- | The same with something worked out for each level and the object it was made for. All copies of that object share the
-- answer: there can be ten thousand of them, and a level can have millions of points.
familiesWith :: (Object -> (Block, Object) -> level) -> V.Vector Object -> ([Family level], [(Text, Refused)])
familiesWith about objects = (map familyOf [ x | x@(_, _, role) <- everything, isMain role ], spare)
  where
    everything  = zip3 [0 :: Int ..] (V.toList objects) (map (roleOf . objectName) (V.toList objects))
    mains       = M.fromListWith (flip (++)) [ (roleName role, [(roleNumber role, i)]) | (i, _, role) <- everything, roleBlock role == HighBlock ]
    isMain role = roleBlock role == HighBlock || M.notMember (roleName role) mains
    -- A level belongs to the main object with the same number, or else to the first one with its name.
    levels = [ (null same, owner, i, o, roleBlock role)
             | (i, o, role) <- everything, roleBlock role /= HighBlock, Just owners <- [M.lookup (roleName role) mains]
             , let same = [ k | (n, k) <- owners, n == roleNumber role ], owner : _ <- [same ++ map snd owners] ]
    -- One for each place. One with the same number comes before the others.
    chosen = IM.fromListWith (M.unionWith (\_ first -> first))
               [ (owner, M.singleton block (i, o)) | (_, owner, i, o, block) <- sortOn (\(other, _, _, _, _) -> other) levels ]
    taken  = IS.fromList [ i | own <- IM.elems chosen, (i, _) <- M.elems own ]
    spare  = [ (objectName o, SecondLevel block) | (_, _, i, o, block) <- levels, IS.notMember i taken ]
    -- A copy without levels of its own looks like the object it was copied from, also from far away.
    twins        = M.fromListWith (\_ first -> first) [ (looks o role, (o, own)) | (i, o, role) <- everything, Just own <- [IM.lookup i worked] ]
    looks o role = (roleName role, objectMeshId o, objectSkin o)
    familyOf (i, o, role) = case (IM.lookup i worked, M.lookup (looks o role) twins) of
      (Just own, _)                                             -> Family o o own
      (Nothing, Just (twin, own)) | roleBlock role == HighBlock -> Family o twin own
      _                                                         -> Family o o []
    -- The levels of each main object. The work for a level waits until somebody asks for it.
    worked = IM.mapWithKey (\k own -> [ about o (block, level) | Just o <- [objects V.!? k], (block, (_, level)) <- M.toList own ]) chosen

-- ------------------------------------------------------------------------------------------------ levels in their place

-- | For each mesh of the scene the box around everything it shows.
type Boxes = V.Vector (Maybe Box)

boxOf :: Mesh -> Maybe Box
boxOf = boxAround . map partPositions . visibleParts

boxFor :: Boxes -> Object -> Maybe Box
boxFor boxes o = join (boxes V.!? objectMeshId o)

-- | A level with the matrix that brings it into the mesh space of its main object, by way of the world.
fitted :: Scene -> Boxes -> Object -> (Block, Object) -> (Block, Object, Affine)
fitted scene boxes main (block, level)
  -- The bones of a worn mesh hold all its levels in the same place.
  | worn main && worn level && block /= PhysicsBlock = (block, level, identity)
  | otherwise = (block, level, compose aside across)
  where
    worn o = isJust (sceneSkins scene V.!? objectSkin o)
    across = maybe identity (`compose` restPlacement scene level) (inverse (restPlacement scene main))
    aside  = case (boxFor boxes main, boxOf (bakeMesh across (objectMesh scene level))) of
      (Just here, Just there) | laidOut block here there -> translation (zipVec (-) (boxMiddle here) (boxMiddle there))
      _                                                  -> identity

-- | Does a level stand beside its main object, so that people can look at both? A level that is seen has nearly the same
-- box as the main object, so its middle cannot be a quarter of the size away. A physics shape can be a small part of the
-- whole, the trunk of a tree for example; that one stands beside it only when the two boxes do not touch.
laidOut :: Block -> Box -> Box -> Bool
laidOut block here@(Box low high) there@(Box low' high')
  | block == PhysicsBlock = some (zipVec (-) low' high) || some (zipVec (-) low high')
  | otherwise             = some (zipVec (\size way -> abs way - size / 4) sides (zipVec (-) (boxMiddle there) (boxMiddle here)))
  where
    sides@(Vec3 a b c) = boxSides here
    some (Vec3 x y z)  = maximum [x, y, z] > 0.0001 * maximum [a, b, c]

-- ------------------------------------------------------------------------------------------------ the plan

-- | What makes two objects look the same: the mesh, the bones, a mirroring that has to be worked into the points, and
-- the same levels in the same places.
data Recipe = Recipe Int Int (Maybe Affine) [(Block, Int, Int, [Int])]
  deriving (Eq, Ord)

makePlan :: RigChoice -> Scene -> Plan
makePlan = makePlanWithin mostTogether
{-# INLINABLE makePlan #-}

-- | So many points and triangles may all assets have together. The largest model that we read has 7 million, and it needs
-- nearly every mesh for one asset only. But 5,000 objects can show one heavy mesh, each with another low level of a single
-- triangle, and then a small file asks for 5,000 heavy assets. Triangles count too, because millions of them can share
-- three points.
mostTogether :: Int
mostTogether = 24000000

-- | The same with another limit.
makePlanWithin :: Int -> RigChoice -> Scene -> Plan
makePlanWithin most choice scene = roomier (const True) Plan { planAssets = concat assets, planPlacements = concat placed, planRefused = concat refused ++ spare }
  where
    boxes                     = V.map boxOf (sceneMeshes scene)
    amounts                   = V.map (\m -> sum [ vertexCount p + triangleCount p | p <- meshParts m ]) (sceneMeshes scene)
    (families, spare)         = familiesWith (fitted scene boxes) (sceneObjects scene)
    (assets, placed, refused) = unzip3 (snd (mapAccumL next (M.empty, 0, 0) families))
    next state@(known, count, spent) kin =
      let main       = familyObject kin
          levels     = familyLevels kin
          whole      = spent + sum [ fromMaybe 0 (amounts V.!? objectMeshId o) | o <- main : [ level | (_, level, _) <- levels ] ]
          recipe     = Recipe (objectMeshId main) (objectSkin main) (mirroring main) (map (fingerprint boxes main) levels)
          refuse why = ([], [], [(objectName main, why)])
      -- Asked first, because the recipe has to measure the levels. What cannot be made was work too, so it counts as well.
      in if whole > most then (state, refuse HeavyWhole) else case M.lookup recipe known of
           Just (Left why)           -> (state, refuse why)
           Just (Right (n, planned)) -> (state, ([], [placementOf main n planned], []))
           Nothing                   -> case build choice scene main levels of
             Left why      -> ((M.insert recipe (Left why) known, count, whole), refuse why)
             Right planned -> ((M.insert recipe (Right (count, planned)) known, count + 1, whole), ([planned], [placementOf main count planned], []))
{-# INLINABLE makePlanWithin #-}

-- | More points for the wraps, as far as they cost nothing. The land impact of all objects together is the largest of
-- three sums, and one of them is 0.5 for each object. What the physics weights leave below that is shared equally by
-- all objects. (Only the server knows what a shape of exact triangles weighs, so if there is one all wraps stay small.)
--
-- It asks which assets may change. A wrap that has extra points already counts as if it had none.
roomier :: (Planned -> Bool) -> Plan -> Plan
roomier may plan
  | any (null . assetHulls . snd) objects || limit <= usualWrap && not (any roomyNow (planAssets plan)) = plan
  | otherwise = plan { planAssets = map roomy (planAssets plan) }
  where
    -- A model can have become cheaper since its wraps got more points ("Viewer.Upload.Levels"). Then they have to give them back.
    roomyNow planned = case sourcePhysics (plannedSource planned) of { OneHull n -> may planned && n > usualWrap; _ -> False }
    assets   = V.fromList (map plannedAsset (planAssets plan))
    objects  = [ (placementScale p, asset) | p <- planPlacements plan, Just asset <- [assets V.!? placementAsset p] ]
    count    = fromIntegral (max 1 (length objects)) :: Double
    download = sum [ downloadWeight scale (levelBytes asset) | (scale, asset) <- objects ]
    physics  = sum [ piecesWeight (map (if assetShape asset == 2 then min usualWrap else id) (assetHulls asset)) | (_, asset) <- objects ]
    share    = (max download (0.5 * count) - physics) / count
    -- 0.04 for each point.
    limit    = usualWrap + floor (min (fromIntegral (mostWrap - usualWrap)) (max 0 share * 25 + 1.0e-6))
    roomy planned = case sourcePhysics (plannedSource planned) of
      OneHull _ | may planned -> planned { plannedSource = source, plannedAsset = asset }
        where
          source = (plannedSource planned) { sourcePhysics = OneHull limit }
          old    = plannedAsset planned
          -- A wrap that has ended before the old limit would end at the same point again.
          asset  = if sum (assetHulls old) < usualWrap then old else either (const old) id (rewrapped source old)
      _ -> planned
{-# INLINABLE roomier #-}

-- | The mirror or the skewing that has to be worked into the points of an object. (The reader of .glb files has done this
-- work already; a scene from somewhere else may still need it.)
mirroring :: Object -> Maybe Affine
mirroring = fst . splitPlace . objectWorld

-- | Which mesh a level shows and where it lies, in ten-thousandths of the size of the main object: two copies of a model
-- agree in that, even if the last digits of their numbers do not.
fingerprint :: Boxes -> Object -> (Block, Object, Affine) -> (Block, Int, Int, [Int])
fingerprint boxes main (block, level, m) =
  (block, objectMeshId level, objectSkin level, [ round (10000 * w / size) | corner <- corners, let Vec3 x y z = applyPoint m corner, w <- [x, y, z] ])
  where
    size    = case boxSides <$> boxFor boxes main of
      Just (Vec3 x y z) | maximum [x, y, z] > 0 -> maximum [x, y, z]
      _                                         -> 1
    corners = case boxFor boxes level of
      Just (Box low@(Vec3 a b c) (Vec3 d e f)) -> [low, Vec3 d b c, Vec3 a e c, Vec3 a b f]
      Nothing                                  -> []

-- | The asset of an object with its levels.
build :: RigChoice -> Scene -> Object -> [(Block, Object, Affine)] -> Either Refused Planned
build choice scene main levels
  | isFlat (objectWorld main) = Left FlatObject
  | otherwise = case sceneSkins scene V.!? objectSkin main of
      Nothing   -> let bake = fromMaybe identity (mirroring main)
                   in finished Nothing [] bake [ (block, bakeMesh (compose bake m) (objectMesh scene o)) | (block, o, m) <- visible ]
      Just skin ->
        let (whole, hung) = mapAccumL hang skin visible
        in case strangersOnly whole (objectMesh scene main) of
             [] -> do
               let forward = facingForward whole
               (worn, bake, unknown) <- wornSkin choice forward (map snd hung)
               finished (Just worn) unknown bake [ (block, wearMesh forward worn bake mesh) | (block, mesh) <- hung ]
             -- No joint of the body would hold it where the file shows it. So it becomes an ordinary object and stands there.
             unknown -> finished Nothing unknown (shownBy whole 0) =<< mapM (\(block, mesh) -> (,) block <$> atRest whole mesh) hung
  where
    visible = (HighBlock, main, identity) : [ level | level@(block, _, _) <- levels, block /= PhysicsBlock ]
    -- All levels have to hang on one skin.
    hang skin (block, o, m) = case sceneSkins scene V.!? objectSkin o of
      Just other | objectSkin o /= objectSkin main -> let (more, moved) = joinSkin skin other (objectMesh scene o) in (more, (block, moved))
      _                                            -> (skin, (block, bakeMesh m (objectMesh scene o)))
    finished worn unknown bake meshes = do
      let source = Source
            { sourceLevels  = Levels (fromMaybe (Mesh "" []) (lookup HighBlock meshes)) (lookup MediumBlock meshes) (lookup LowBlock meshes) (lookup LowestBlock meshes)
            , sourcePhysics = case [ bakeMesh (compose bake m) (objectMesh scene o) | (PhysicsBlock, o, m) <- levels ] of { mesh : _ -> Exact mesh; [] -> OneHull usualWrap }
            , sourceSkin    = worn
            , sourceNames   = V.map materialName (sceneMaterials scene) }
      asset <- encode source
      Right (Planned source asset unknown [])

-- | Where an object goes. The points of a mesh with bones are in the world already, worn or not: its bones put them there,
-- and its own place is the identity.
placementOf :: Object -> Int -> Planned -> Placement
placementOf main n planned
  | isJust (sourceSkin (plannedSource planned)) = Placement (objectName main) n centre (Quat 0 0 0 1) size
  | otherwise                                   = Placement (objectName main) n (applyPoint world centre) turn (zipVec (*) scale size)
  where
    centre = assetCentre (plannedAsset planned)
    size   = assetSize (plannedAsset planned)
    world  = snd (splitPlace (objectWorld main))     -- what 'mirroring' leaves of it
    (_, turn, scale) = fromMaybe (moveOf world, Quat 0 0 0 1, Vec3 1 1 1) (toTRS world)

-- ------------------------------------------------------------------------------------------------ for the checker

-- | The plan as text for a program that checks the assets without our code. "download" is for the first object that uses
-- the asset. "physics" is null for a shape of exact triangles, because nobody but the server knows it.
planJson :: Plan -> ByteString
planJson plan = BL.toStrict (A.encode (A.object
  [ "assets" .= zipWith asset [0 :: Int ..] (planAssets plan)
  , "instances" .= map placed (planPlacements plan)
  , "refused" .= [ name <> ": " <> T.pack (show why) | (name, why) <- planRefused plan ] ]))
  where
    scales = IM.fromListWith (\_ first -> first) [ (placementAsset p, placementScale p) | p <- planPlacements plan ]
    asset n (Planned source a _ _) = A.object
      [ "file" .= (T.pack (show n) <> ".llmesh")
      , "faces" .= [ fromMaybe "None" (sourceNames source V.!? material) | material <- assetFaces a ]
      , "centre" .= three (assetCentre a), "size" .= three (assetSize a), "shape" .= assetShape a
      , "blocks" .= A.object [ K.fromText name .= bytes | (name, bytes) <- assetBlocks a ]
      , "download" .= downloadWeight (IM.findWithDefault (assetSize a) n scales) (levelBytes a)
      , "physics" .= (if null (assetHulls a) then Nothing else Just (piecesWeight (assetHulls a)))
      , "skinned" .= isJust (sourceSkin source) ]
    placed (Placement name n position (Quat x y z w) scale) = A.object
      [ "name" .= name, "asset" .= n, "position" .= three position, "rotation" .= [x, y, z, w], "scale" .= three scale ]
    three (Vec3 x y z) = [x, y, z]
{-# INLINABLE planJson #-}
