{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The physics shapes that a creator can choose from, and the numbers and words that the upload window shows beside a
-- model. All of it is worked out from the plan ("Viewer.Upload.Plan"), that is from what will really be sent.
module Viewer.Upload.Solid
  ( -- * The shape that people bump into
    offered, withSolid
    -- * Numbers
  , detailsOf, impactOf, levelAt, switches, radiusOf, isWorn, trianglesIn
    -- * Words
  , refusedFindings
    -- * For the test
  , mostPieces, mostExact
  ) where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import qualified Data.IntMap.Strict as IM
import Data.List (find, maximumBy, nubBy, partition, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import GHC.Float (double2Float)

import Viewer.Upload.Asset
import Viewer.Upload.Check (longestSide)
import Viewer.Upload.Cost (downloadShares, downloadWeight, piecesWeight)
import Viewer.Upload.Encode (rewrapped)
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Shape
import Viewer.Upload.Shown (Detail(..), Impact(..), Solidity(..))
import Viewer.Upload.Words (beyond, counted, exportAgain, megabytes, metres, rounded, tidy, withFewerNames)
import Viewer.Upload.Wrap (wrapOf)

-- ------------------------------------------------------------------------------------------------ the choice

-- | Loose parts: one object gets at most so many pieces, because each of them costs land impact.
mostPieces :: Int
mostPieces = 12

-- | Exact triangles are only offered up to so many in one object. Each one costs land impact, and only the server knows
-- how much.
mostExact :: Int
mostExact = 5000

-- | The shapes that this model can have, at most four, the usual one first. What people wear does not count, because
-- nobody bumps into it. Give it the plan that 'makePlan' made.
offered :: Scene -> Plan -> [Solidity]
offered _ plan = case filter (not . isWorn) (planAssets plan) of
  [] -> [if any fromFile (planAssets plan) then FromFile else OneWrap]
  free
    | any fromFile free -> [FromFile, OneBox, OneWrap] ++ loose
    | otherwise         -> [OneWrap, OneBox] ++ loose ++ [ ExactTriangles | all ((<= mostExact) . trianglesIn . lowestLevel) free ]
    where loose = [ LooseParts | any ((> 1) . length . take 2 . fst . partsOf) free ]
  where fromFile planned = case sourcePhysics (plannedSource planned) of { Exact _ -> True; _ -> False }
{-# INLINABLE offered #-}

-- | The same plan with another physics shape for every object that is not worn. Give it the plan that 'makePlan' made and
-- not one that this function has changed: only the first one still has the shape from the file.
--
-- The levels are not touched and keep their bytes. The place and the size of every object stay too, even when the shape
-- from the file reached further than the object.
withSolid :: Solidity -> Scene -> Plan -> Plan
withSolid solid _ plan
  | solid == FromFile                                           = plan
  | solid == OneWrap && all (\p -> isWorn p || isWrap p) assets = plan
  | otherwise = roomier (not . isWorn) plan { planAssets = map (\p -> if isWorn p then p else reshaped solid p) assets }
  where
    assets   = planAssets plan
    isWrap p = case sourcePhysics (plannedSource p) of { OneHull _ -> True; _ -> False }
{-# INLINABLE withSolid #-}

-- | An asset with this kind of shape. If it cannot have it, it gets one wrap: the box around a needle for example has no
-- inside, and a level of nothing but slivers has no triangle that the server takes.
reshaped :: Solidity -> Planned -> Planned
reshaped solid planned = fromMaybe planned (listToMaybe [ done | physics <- [wanted, OneHull usualWrap], Right done <- [made physics] ])
  where
    source = plannedSource planned
    wanted = case solid of
      OneBox         -> Pieces [boxPiece planned]
      LooseParts     -> Pieces (map (pieceOf (roomOf planned)) (clumpsOf planned))
      ExactTriangles -> Exact (lowestLevel planned)
      _              -> OneHull usualWrap
    made physics =
      let changed = source { sourcePhysics = physics }
      in (\asset -> planned { plannedSource = changed, plannedAsset = asset }) <$> rewrapped changed (plannedAsset planned)

isWorn :: Planned -> Bool
isWorn = isJust . sourceSkin . plannedSource

-- | The simplest level that the file brings. One of ours is made for the eye, from far away: somebody who walks into it
-- would feel the difference.
lowestLevel :: Planned -> Mesh
lowestLevel planned = fromMaybe (levelHigh levels) (own LowestBlock levelLowest <|> own LowBlock levelLow <|> own MediumBlock levelMedium)
  where
    levels         = sourceLevels (plannedSource planned)
    own block level = if block `elem` plannedMade planned then Nothing else level levels

trianglesIn :: Mesh -> Int
trianglesIn = sum . map triangleCount . visibleParts

-- ------------------------------------------------------------------------------------------------ pieces

pointsOf :: VS.Vector Float -> [Vec3]
pointsOf table = map (rowAt table) [0 .. VS.length table `quot` 3 - 1]

tableOf :: [Vec3] -> VS.Vector Float
tableOf points = VS.fromList (concat [ map double2Float [x, y, z] | Vec3 x y z <- points ])

-- | Without the points that lie so close to an earlier one that 16 bits could make them the same, in an object of this
-- size. A piece needs four that stay apart (indra/llprimitive/llmodel.cpp:1895 of the Second Life Viewer).
apart :: Vec3 -> [Vec3] -> [Vec3]
apart size = nubBy (\p q -> let Vec3 x y z = zipVec (/) (zipVec (-) p q) size in maximum [abs x, abs y, abs z] < 1 / 16384)

-- | The box around all levels.
shownBox :: Planned -> Maybe Box
shownBox planned = boxAround [ partPositions p | (_, mesh) <- levelList (sourceLevels (plannedSource planned)), p <- visibleParts mesh ]

-- | The size of the object for 'apart'. On a side that is too thin to count, all points go into the middle ('cubeAround' in
-- "Viewer.Upload.Encode"), so a few thousandths of a millimetre never keep two of them apart there.
roomOf :: Planned -> Vec3
roomOf planned = maybe size (\box -> zipVec (\side s -> if side < 1.0e-5 then 1 else s) (boxSides box) size) (shownBox planned)
  where size = assetSize (plannedAsset planned)

-- | The corners of the box around all levels. A flat thing has four.
boxPiece :: Planned -> VS.Vector Float
boxPiece planned = case shownBox planned of
  Just (Box (Vec3 a b c) (Vec3 d e f)) -> tableOf (apart (roomOf planned) [ Vec3 x y z | x <- [a, d], y <- [b, e], z <- [c, f] ])
  Nothing                              -> VS.empty

-- | Some loose parts that share a wrap: their points, and the box around them.
data Clump = Clump { clumpPoints :: [VS.Vector Float], clumpBox :: !Box }

-- | The square of the way from corner to corner.
clumpSize :: Clump -> Double
clumpSize = square . boxSides . clumpBox

-- | The points of a clump that matter most, as few as for the one wrap of a whole object. A single triangle has only
-- three, so it gets a fourth one in the middle of a side.
pieceOf :: Vec3 -> Clump -> VS.Vector Float
pieceOf size clump = tableOf (case apart size (pointsOf (wrapOf usualWrap (VS.concat (clumpPoints clump)))) of
  [a, b, c] -> [a, b, c, if length (apart size [between a b, c]) == 2 then between a b else between a c]
  points    -> points)
  where between p q = mapVec (/ 2) (zipVec (+) p q)

-- | The loose parts of the high level that can be a piece, and those that cannot because they are no more than a line or a
-- dot.
partsOf :: Planned -> ([Clump], [Clump])
partsOf planned = partition (hasArea (roomOf planned) . concatMap pointsOf . clumpPoints)
                    (looseParts (visibleParts (levelHigh (sourceLevels (plannedSource planned)))))

-- | All of them, the largest first, in no more than 'mostPieces' clumps: the smallest joins the one whose middle is
-- nearest, again and again. What cannot be a piece joins the nearest one from the start.
clumpsOf :: Planned -> [Clump]
clumpsOf planned = fewer (joinAll (small ++ thin) large)
  where
    (wide, thin)   = partsOf planned
    -- A tree can have a hundred thousand leaves. All but the 200 largest parts join one of those in one go.
    (large, small) = splitAt 200 (sortOn (Down . clumpSize) wide)

-- | Is this more than a dot or a line, in an object of this size? What is thinner than a 4096th of it does not count:
-- four points could not stay 'apart' there.
hasArea :: Vec3 -> [Vec3] -> Bool
hasArea size points = any (\way -> square (cross longest way) > square longest / (4096 * 4096)) ways
  where
    ways    = [ zipVec (/) (zipVec (-) p start) size | start <- take 1 points, p <- points ]
    longest = maximumBy (comparing square) ways

fewer :: [Clump] -> [Clump]
fewer clumps
  | length clumps <= mostPieces = clumps
  | otherwise = case splitAt smallest clumps of
      (before, c : after) -> fewer (joinAll [c] (before ++ after))
      _                   -> clumps
  where smallest = snd (minimum (zip (map clumpSize clumps) [0 ..]))

-- | Each of the first ones joins the one of the others whose middle is nearest. Without others they join each other.
joinAll :: [Clump] -> [Clump] -> [Clump]
joinAll joining others
  | null others = [ foldl' takeIn c more | c : more <- [joining] ]
  | otherwise   = [ foldl' takeIn c (IM.findWithDefault [] k coming) | (k, c) <- numbered ]
  where
    numbered  = zip [0 ..] others
    coming    = IM.fromListWith (++) [ (nearest c, [c]) | c <- joining ]
    middles   = [ (k, boxMiddle (clumpBox c)) | (k, c) <- numbered ]
    nearest c = let here = boxMiddle (clumpBox c) in snd (foldl' (nearer here) (1 / 0, 0) middles)
    nearer here (!least, !which) (k, there) = let way = square (zipVec (-) here there) in if way < least then (way, k) else (least, which)

-- | A clump with one more in it.
takeIn :: Clump -> Clump -> Clump
takeIn (Clump points (Box low high)) (Clump more (Box low' high')) = Clump (more ++ points) (Box (zipVec min low low') (zipVec max high high'))

-- | The parts of a level that hang together by their triangles, whatever material they have, in the order of the file.
-- Points at the same place count as one, because a seam or another material has them twice.
looseParts :: [Part] -> [Clump]
looseParts parts = [ Clump [table] box | numbers <- IM.elems members, let table = rows 3 (VU.fromList numbers) points, Just box <- [boxAround [table]] ]
  where
    (points, corners) = joined parts
    count   = VS.length points `quot` 3
    places  = samePlaces points
    firsts  = firstInPiece places corners
    members = IM.fromListWith (++) [ (fromMaybe 0 (firsts VU.!? i), [i]) | i <- [count - 1, count - 2 .. 0], places VU.!? i == Just i ]

-- ------------------------------------------------------------------------------------------------ numbers

-- | Every object that can be uploaded, with the asset it shows.
thingsOf :: Plan -> [(Placement, Planned)]
thingsOf plan = [ (p, planned) | p <- planPlacements plan, Just planned <- [assets V.!? placementAsset p] ]
  where assets = V.fromList (planAssets plan)

-- | The size of a thing as Linden's viewer sees it when it chooses a level: half the way from corner to corner. For what
-- is worn it takes the whole way from corner to corner of the wearer (indra/newview/llvovolume.cpp:1557-1567). That is a
-- box around the joints of the body and a quarter of a metre more on every side (indra/newview/llvoavatar.cpp:1410-1470).
-- It changes with every pose, so 2.5 m is an estimate: a body that just stands there takes about 1.0 x 0.7 x 2.2 m.
radiusOf :: Placement -> Planned -> Double
radiusOf placement planned
  | isWorn planned = 2.5
  | otherwise      = sqrt (square (placementScale placement)) / 2

-- | From how many metres on the medium, the low and the lowest level of a thing are seen.
--
-- Linden's viewer divides the radius by the distance and compares that with 0.24, 0.06 and 0.03. It rounds to hundredths
-- first, so the border lies half a hundredth higher. The distance counts 0.9 * pi / 3 times, and close by still less.
-- These are the numbers of the Second Life Viewer 26.5.2 with its usual detail setting (RenderVolumeLODFactor 1.0,
-- indra/newview/app_settings/settings.xml:10252) and its usual field of view: indra/newview/llvovolume.cpp:1461-1475 and
-- 1608-1643, indra/newview/llviewercontrol.cpp:338, indra/llmath/llvolumemgr.cpp:33-39. For a radius of 1 m that is
-- 4.33, 16.32 and 30.32 m.
switches :: Double -> [Double]
switches radius = [ (if seen < 2 then sqrt (2 * seen) else seen) / 0.9 | share <- [0.245, 0.065, 0.035], let seen = radius / share / (pi / 3) ]

nearFirst :: [Block]
nearFirst = [HighBlock, MediumBlock, LowBlock, LowestBlock]

-- | The level that people see where this one should be. If the asset does not have it, that is the next lower one, and
-- only if there is none the next higher one (llmeshrepository.cpp:3529-3550).
shownFor :: Source -> Block -> Block
shownFor source wanted = fromMaybe HighBlock (find (`elem` map fst (levelList (sourceLevels source))) ([wanted, pred wanted .. LowestBlock] ++ [wanted .. HighBlock]))

-- | Which level this object shows from so many metres: one that its asset has. Whoever asks for many objects gives it the
-- plan once and keeps what comes back, then the plan is looked through only once.
levelAt :: Plan -> Placement -> Double -> Block
levelAt plan = \placement away -> case assets V.!? placementAsset placement of
  Nothing      -> HighBlock
  Just planned ->
    let passed = length (takeWhile (<= away) (switches (radiusOf placement planned)))
    in shownFor (plannedSource planned) (fromMaybe LowestBlock (listToMaybe (drop passed nearFirst)))
  where assets = V.fromList (planAssets plan)
{-# INLINABLE levelAt #-}

-- | The four levels of detail, the near one first. The distances are those of the largest object; everything else is for
-- all objects together.
detailsOf :: Plan -> [Detail]
detailsOf plan =
  [ Detail { detailFrom = from
           , detailTriangles = sum [ triangles | (planned, levels) <- seen, Just triangles <- [lookup (shownFor (plannedSource planned) block) levels] ]
           , detailOwn = any (\(planned, levels) -> any ((== block) . fst) levels && block `notElem` plannedMade planned) seen
           , detailMade = any ((block `elem`) . plannedMade . fst) seen
           , detailShare = if whole > 0 then share / whole else 0 }
  | (block, from, share) <- zip3 nearFirst (0 : switches (maximum (0 : map (uncurry radiusOf) things))) shares ]
  where
    things = thingsOf plan
    -- The levels of each asset with their triangles, counted once however many objects show it.
    counts = V.fromList [ [ (block, trianglesIn mesh) | (block, mesh) <- levelList (sourceLevels (plannedSource planned)) ] | planned <- planAssets plan ]
    seen   = [ (planned, levels) | (placement, planned) <- things, Just levels <- [counts V.!? placementAsset placement] ]
    shares = foldl' (zipWith (+)) [0, 0, 0, 0]
               [ [a, b, c, d] | (placement, planned) <- things, let (a, b, c, d) = downloadShares (placementScale placement) (levelBytes (plannedAsset planned)) ]
    whole  = sum shares
{-# INLINABLE detailsOf #-}

-- | About how much land impact all objects have together: the largest of three sums, which are what it takes to load them,
-- their physics shapes, and 0.5 for each object. Half a point is rounded up, and nothing is free.
impactOf :: Plan -> Impact
impactOf plan = Impact { impactAbout = max 1 (floor (most + 0.5 + 1.0e-6)), impactShape = shape, impactSolid = solid }
  where
    things = thingsOf plan
    shape  = sum [ downloadWeight (placementScale placement) (levelBytes (plannedAsset planned)) | (placement, planned) <- things ]
    hulls  = map (assetHulls . plannedAsset . snd) things
    solid  = if any null hulls then Nothing else Just (sum (map piecesWeight hulls))
    most   = maximum [shape, fromMaybe 0 solid, 0.5 * fromIntegral (length things)]
{-# INLINABLE impactOf #-}

-- ------------------------------------------------------------------------------------------------ words

-- | Why some objects cannot be uploaded, in words for their creator: one finding for each reason, with the names of all
-- objects it is true for. Where "Viewer.Upload.Check" says the same, it is of the same 'Kind'.
--
-- Each of them stops the upload, because nobody wants to pay for half a model. Only an object without any surface does
-- not: there is nothing to upload of it, so it stays behind, unless nothing else is left.
refusedFindings :: Plan -> [Finding]
refusedFindings plan = [ withFewerNames (inWords (null (planPlacements plan)) why (reverse found)) | (why, found) <- M.toList reasons ] ++ maybe [] pure (tooLargeTogether plan)
  where reasons = M.fromListWith (++) [ (bare why, [(name, why)]) | (name, why) <- planRefused plan ]
{-# INLINABLE refusedFindings #-}

-- | An object, its lower levels and its physics shape get one size together. The checks have measured each of them alone, so this is about
-- those that are too large only because one of them reaches out of the others.
tooLargeTogether :: Plan -> Maybe Finding
tooLargeTogether plan = case [ (placementName p, long) | (p, planned) <- thingsOf plan, let long = side (placementScale p), long > longestSide, all ((<= longestSide) . side) (alone p planned) ] of
  []    -> Nothing
  found -> Just (withFewerNames (Finding TooLarge MustFix (map fst found)
    (counted (length found) "object is" "objects are" <> " longer than 64 m together with " <> (if length found == 1 then "its" else "their") <> " lower levels and physics shape ("
      <> metres (maximum (map snd found)) <> "). That is the largest size in Second Life.")
    [ "In Blender: one of them reaches out of the object: look for _PHYS, _LOD2, _LOD1 or _LOD0 at the end of the names. Move it back or make it smaller, so that all together are no longer than 64 m."
    , exportAgain ]))
  where
    side (Vec3 x y z) = maximum [x, y, z]
    -- The object is stretched where it stands, and each of them with it.
    alone p planned = [ zipVec (*) (boxSides box) (zipVec (/) (placementScale p) (assetSize (plannedAsset planned)))
                      | mesh <- [ shape | Exact shape <- [sourcePhysics (plannedSource planned)] ] ++ map snd (levelList (sourceLevels (plannedSource planned)))
                      , Just box <- [boxAround (map partPositions (visibleParts mesh))] ]

-- | A refusal without its details. Those that are the same then are told together.
bare :: Refused -> Refused
bare why = case why of
  EmptyLevel block    -> EmptyLevel (if block == HighBlock then HighBlock else LowBlock)
  OverEightFaces _    -> OverEightFaces 0
  HeavyFace block _ _ -> HeavyFace (shape block) "" 0
  LongFace block _ _  -> LongFace (shape block) "" 0
  UnknownMaterial _ _ -> UnknownMaterial LowBlock ""
  ExtraFace _ _       -> ExtraFace LowBlock ""
  MissingWeights _ _  -> MissingWeights HighBlock ""
  UnknownJoint _ _    -> UnknownJoint HighBlock 0
  OverJointLimit _    -> OverJointLimit 0
  EmptyPhysics        -> EmptyPhysics
  BadPiece _ _        -> BadPiece 0 0
  FlatBones           -> FlatBones
  FlatObject          -> FlatObject
  SecondLevel _       -> SecondLevel LowBlock
  HeavyWhole          -> HeavyWhole
  HeavyAsset _        -> HeavyAsset 0
  where shape block = if block == PhysicsBlock then PhysicsBlock else HighBlock

-- | One finding for some objects that are refused for the same reason. It has to know whether nothing else can be uploaded.
inWords :: Bool -> Refused -> [(Text, Refused)] -> Finding
inWords nothingLeft why found = case why of
  EmptyLevel HighBlock
    | nothingLeft -> say NoTriangles (objects " has" " have" <> " no triangles, so there is nothing to show, and nothing else is left to upload.")
        [ "In Blender: select the objects you want to upload, then export with Include > Selected Objects."
        , "Is it a curve or a text? Then choose Object > Convert > Mesh before you export." ]
    | otherwise -> (say NoTriangles
        (objects " has no triangles, so there is nothing to upload of it. It stays behind." " have no triangles, so there is nothing to upload of them. They stay behind.")
        [ "Only a guide or a helper? Then you need not do anything."
        , "Should people see it? In Blender: give it faces, or if it is a curve or a text, choose Object > Convert > Mesh. Then export again." ]) { findingLevel = ShouldFix }
  EmptyLevel _ -> say LevelEmpty (objects " has" " have" <> " a lower level of detail without a single triangle: " <> levels <> ".")
    ["In Blender: give that level some faces, or delete it. Where a level is missing, people see another one.", exportAgain]
  OverEightFaces _ -> say TooManyMaterials (objects " uses" " use" <> " more than 8 materials (" <> largest <> "). A model upload carries 8 for one object.")
    [ "In Blender: let parts that look alike use the same material, and give each material only one slot (Properties > Material)."
    , "Still more than 8? Press Tab, then A, then P and choose By Material. Now every material is its own object." ]
  HeavyFace PhysicsBlock _ _ -> tooFine " points" "65,535"
  LongFace PhysicsBlock _ _  -> tooFine " triangles" (rounded mostTriangles)
  HeavyFace {} -> say MaterialTooHeavy
    (objects " has" " have" <> " a material with more points than a model upload carries (" <> largest <> "). The most is 65,535 for one material. Blender shows fewer, because at seams and sharp edges a point counts again.")
    (fewerTriangles ++ ["Or give a part of the object another material: press Tab, select the part, then Properties > Material > + and Assign."])
  LongFace {} -> say MaterialTooHeavy
    (objects " has" " have" <> " a material with more triangles than a model upload carries (" <> largest <> "). The most is " <> rounded mostTriangles <> " for one material.") fewerTriangles
  UnknownMaterial _ _ -> say LevelMaterial
    (objects " does not have all the materials of its own lower levels" " do not have all the materials of their own lower levels" <> ". Only on the " <> levels <> ": " <> materials <> ".")
    [ "In Blender: click the lower level, then hold Shift and click the object itself. Then Object > Link/Transfer Data > Link Materials."
    , "Does the lower level still have more materials than the object? Select it, press Tab, then Alt+A so that nothing is selected. Click the material that is too many and press Select, then click another one and press Assign."
    , "Every letter of a name counts: \"Wood.001\" is another material than \"Wood\".", exportAgain ]
  ExtraFace _ _ -> say LevelParts
    ("On the " <> levels <> " of " <> objects "" "" <> " a material sits in more slots than on the object itself: " <> materials <> ".")
    [ "In Blender: select the lower level, press Tab, then Alt+A so that nothing is selected, and open Properties > Material. Is one material there in two slots? Click the second one and press Select, then click the first one and press Assign."
    , "Press Tab again, then Object > Clean Up > Remove Unused Material Slots. " <> exportAgain ]
  MissingWeights _ _ -> say PartWithoutBone
    (objects " hangs on the body, but a part of it follows" " hang on the body, but parts of them follow" <> " no bone: " <> materials <> ".")
    [ "In Blender: select the object, press Tab and select the part. Then Properties > Data > Vertex Groups: choose the bone and press Assign."
    , "Or in Weight Paint Mode: Weights > Assign Automatic from Bones.", exportAgain ]
  UnknownJoint _ _ -> say DamagedBones (objects " follows a bone" " follow bones" <> " that this file does not describe.")
    ["In Blender: export the object together with its skeleton. If you use Include > Selected Objects, select both."]
  OverJointLimit _ -> say TooManyBones (objects " follows" " follow" <> " more than 110 bones (" <> largest <> "). A model upload carries 110 for one object.")
    ["In Blender: cut the object into two, for example at the waist: press Tab, select one half, then Mesh > Separate > Selection.", exportAgain]
  EmptyPhysics -> say SolidEmpty (objects " has" " have" <> " a physics shape (_PHYS) in which no triangle has any area. People would walk right through it.")
    [ "In Blender: delete the object with _PHYS at the end of its name. Then you can choose another shape here."
    , "Or give it real faces. " <> exportAgain ]
  BadPiece _ _ -> say SolidPiece (objects " has" " have" <> " a physics shape with a piece that has too few points or too many. A piece needs 4 to 256 different ones.")
    ["Choose another physics shape here."]
  FlatBones -> say BonesFlat (objects " is squashed flat by its bones" " are squashed flat by their bones" <> ": one bone has a scale of 0.")
    [ "In Blender: select the skeleton, press Ctrl+Tab for Pose Mode, then A. Then Pose > Clear Transform > Scale."
    , "Back in Object Mode, press N and look at the Scale of the skeleton itself. No number may be 0.", exportAgain ]
  FlatObject -> say FlatScale (objects " is squashed flat: its scale is" " are squashed flat: their scale is" <> " 0 in one direction.")
    [ "In Blender: select the object, press N and look at Scale. No number may be 0. Look at the objects it is parented to as well."
    , "Then Object > Apply > Scale, and export again." ]
  SecondLevel _ -> say LevelTwice
    (objects " is one too many: there is already another one" " are too many: there are already others" <> " for the same place, the " <> levels <> ".")
    [ "In Blender: keep one object for each place, and delete or rename the others. At the end of a name, _LOD2 means the medium level, _LOD1 the low one, _LOD0 the lowest, and _PHYS the shape that people bump into."
    , exportAgain ]
  HeavyWhole -> say TooManyPoints
    (objects " is" " are" <> " more than we can prepare. This model shows the same shapes again and again, but each time with other lower levels or another physics shape, so each time it is a new mesh.")
    [ "In Blender: only mirrored copies need levels of their own. Delete those of the other copies (_LOD2, _LOD1, _LOD0 or _PHYS in the name) and keep those of the first one. Then the others use them."
    , "Or upload the model in parts: select some of the objects, then export them with Include > Selected Objects.", exportAgain ]
  HeavyAsset _ -> say ObjectHeavy
    (objects " takes" " take" <> " too much room when packed for the upload (" <> beyond megabytes (maximum (0 : [ n | (_, HeavyAsset n) <- found ])) mostBytes <> "). Second Life accepts at most 8 MB for one object.")
    (fewerTriangles ++ ["Or cut it into two objects: press Tab, select one half, then Mesh > Separate > Selection."])
  where
    say kind text fix = Finding kind MustFix (map fst found) text fix
    objects one many  = counted (length found) "object" "objects" <> (if length found == 1 then one else many)
    tooFine what limit = say SolidTooHeavy
      (objects " has" " have" <> " a physics shape (_PHYS) with more" <> what <> " than a model upload carries (" <> largest <> "). The most is " <> limit <> ".")
      [ "In Blender: take a few simple boxes in its place. Nobody sees this shape, and each triangle of it costs land impact."
      , "Or delete the object with _PHYS at the end of its name. Then you can choose another shape here." ]
    fewerTriangles =
      [ "In Blender: Properties > Modifiers (the wrench) > Add Modifier > Generate > Decimate, then lower Ratio until it just looks good."
      , "Open the small arrow menu of the modifier and choose Apply. Without that the file keeps all triangles." ]
    -- The details of all of them: the largest number, the levels, and three of the materials.
    largest   = rounded (maximum (0 : mapMaybe (amount . snd) found))
    levels    = T.intercalate " and " (map placeName (nubOrd (mapMaybe (place . snd) found)))
    materials = let names = nubOrd (mapMaybe (material . snd) found)
                in T.intercalate ", " (map quoted (take 3 names)) <> (if length names > 3 then " and " <> rounded (length names - 3) <> " more" else "")
    -- The encoder gives a part without a material the name that Linden's uploader gives it.
    quoted name = if name == nameIn V.empty (-1) then "a part without any material" else "\"" <> tidy 40 name <> "\""

-- | The number in a refusal.
amount :: Refused -> Maybe Int
amount why = case why of
  OverEightFaces n -> Just n
  HeavyFace _ _ n  -> Just n
  LongFace _ _ n   -> Just n
  OverJointLimit n -> Just n
  _                -> Nothing

-- | The level in it.
place :: Refused -> Maybe Block
place why = case why of
  EmptyLevel block        -> Just block
  UnknownMaterial block _ -> Just block
  ExtraFace block _       -> Just block
  SecondLevel block       -> Just block
  _                       -> Nothing

-- | The name of the material in it.
material :: Refused -> Maybe Text
material why = case why of
  UnknownMaterial _ name -> Just name
  ExtraFace _ name       -> Just name
  MissingWeights _ name  -> Just name
  _                      -> Nothing

-- | A level, with what stands at the end of the name of its object.
placeName :: Block -> Text
placeName block = case block of
  MediumBlock  -> "medium level (_LOD2)"
  LowBlock     -> "low level (_LOD1)"
  LowestBlock  -> "lowest level (_LOD0)"
  PhysicsBlock -> "physics shape (_PHYS)"
  _            -> "high level"
