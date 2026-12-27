{-# LANGUAGE OverloadedStrings #-}
-- | The lower levels of detail that the viewer makes for a model that brings none ("Viewer.Upload.Levels" and the engine behind it).
--
-- 1. A closed ball with a seam in its texture and two materials, as Blender writes one: its levels are smaller each time, still
--    closed, and as round as they can be; the texture and the light still sit where they did. Also when it is stretched.
-- 2. Random models: what is made is right as bytes too, nothing leaves the box of the high level, and what the file brings and
--    what people wear is untouched.
-- 3. Somebody opens another file in the middle of it, or the time is over.
-- 4. What the window says about it, and when it speaks of loose leaves. 5. How long 204,800 triangles take.
-- 6. The buttons for lighter levels: never more triangles than before, and a tree loses whole leaves while the others grow.
-- 7. --neg-...: something is bent the way a bug would bend it, and the test must FAIL. A good run tries all of them.
module Main (main) where

import Control.Exception (SomeException, bracket, catch, evaluate, fromException, throwIO, try, ErrorCall(..))
import Control.Monad (forM, forM_, unless, void, when)
import Data.Int (Int32)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort, zip4)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word32)
import Foreign.C.Types (CDouble(..))
import Foreign.Ptr (Ptr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (float2Double)
import Numeric (showFFloat)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hSetEncoding, stdout, utf8)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import UploadScenes
import Viewer.Upload.Check
import Viewer.Upload.Encode
import Viewer.Upload.Leaves
import Viewer.Upload.Levels
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Shape (Box(..), boxAround, cross, square, zipVec)
import Viewer.Upload.Shown (Lightness(..))
import Viewer.Upload.Solid (radiusOf, switches, trianglesIn)

-- | A mistake that is planted into what was made.
data Bend = NoBend | Hole | Outside | OwnLost | SeamOpen | AllThree deriving (Eq, Show)

bends :: [(String, Bend, String)]
bends = [("--neg-hole", Hole, "closed"), ("--neg-outside", Outside, "inside"), ("--neg-own", OwnLost, "own"), ("--neg-seam", SeamOpen, "closed"), ("--neg-larger", AllThree, "fewer")]

bent :: Bend -> Plan -> Plan
bent how plan = plan { planAssets = map asset (planAssets plan) }
  where
    asset p | null (plannedMade p) = p
            | otherwise = let s = plannedSource p in p { plannedSource = s { sourceLevels = levels (plannedMade p) (sourceLevels s) } }
    levels mine l = case how of
      OwnLost  -> l { levelMedium = levelLowest l }
      AllThree -> l { levelLowest = Just (levelHigh l) }
      _        -> l { levelMedium = part MediumBlock levelMedium, levelLow = part LowBlock levelLow, levelLowest = part LowestBlock levelLowest }
      where part block get = (if block `elem` mine then fmap wrong else id) (get l)
    wrong mesh = case how of
      Hole     -> onFirst (\p -> p { partIndices = VS.drop 3 (partIndices p) }) mesh
      Outside  -> onFirst (\p -> p { partPositions = partPositions p VS.// [(0, 1.5)] }) mesh
      SeamOpen -> onFirst (\p -> p { partPositions = VS.map (* 0.999) (partPositions p) }) mesh
      _        -> mesh
    onFirst f mesh = mesh { meshParts = zipWith (\n p -> if n == (0 :: Int) then f p else p) [0 ..] (meshParts mesh) }

-- ------------------------------------------------------------------------------------------------ models

-- | A ball of radius 1/2 out of rings, as Blender makes it: the texture goes around it once and has a seam, each triangle at a
-- pole has a point of its own there, and the lower half has another material.
globe :: Int -> [Part]
globe around = [ half 0 0, half 1 (rings `quot` 2) ]
  where
    rings = around `quot` 2
    half material first = partOf material points points' uvs corners
      where
        rows    = [first .. first + rings `quot` 2]
        spots   = [ (i, j) | j <- rows, i <- [0 .. around] ]
        turn i  = 2 * pi * fromIntegral (i `rem` around) / fromIntegral around :: Double
        tilt j  = pi * fromIntegral j / fromIntegral rings :: Double
        on r (i, j)
          | j == 0     = [0, 0, r]
          | j == rings = [0, 0, -r]
          | otherwise  = [r * sin (tilt j) * cos (turn i), r * sin (tilt j) * sin (turn i), r * cos (tilt j)]
        points  = map (on 0.5) spots
        points' = map (on 1) spots
        uvs     = [ [fromIntegral i / fromIntegral around, 1 - fromIntegral j / fromIntegral rings] | (i, j) <- spots ]
        corners = concat [ [ at i j, at i (j + 1), at (i + 1) (j + 1) ] | j <- init rows, j + 1 < rings, i <- [0 .. around - 1] ]
               ++ concat [ [ at i j, at (i + 1) (j + 1), at (i + 1) j ] | j <- init rows, j > 0, i <- [0 .. around - 1] ]
        at i j  = (j - first) * (around + 1) + i

sceneWith :: [(Mesh, Affine)] -> Scene
sceneWith things = sceneOf (V.fromList (map fst things)) [ Object ("Thing " <> letter k) k world (-1) | (k, (_, world)) <- zip [0 ..] things ]
  where letter k = if k == (0 :: Int) then "A" else "B"

stretched :: Vec3 -> Affine
stretched (Vec3 a b c) = Affine a 0 0 0  0 b 0 0  0 0 c 0

-- ------------------------------------------------------------------------------------------------ what has to be true

-- | Of every plan. The first argument is the plan of the file.
rules :: Plan -> Plan -> [String]
rules file new =
  [ "same: there are other objects" | planPlacements file /= planPlacements new || planRefused file /= planRefused new || length (planAssets file) /= length (planAssets new) ]
  ++ concat (zipWith3 one [0 :: Int ..] (planAssets file) (planAssets new))
  where
    one n before after = map (("asset " ++ show n ++ ": ") ++) (
      [ "own: a level of the file has changed" | [ l | l@(block, _) <- now, block `notElem` made ] /= was ]
      ++ [ "worn: it got a level" | Just _ <- [sourceSkin (plannedSource before)], after /= before ]
      -- A level that is no lighter than the one above it is kept only when a lighter one follows ('worthIt' in Viewer.Upload.Levels).
      ++ [ "fewer: " ++ show counts | or [ b `elem` made && many >= minimum (take k counts) && all (>= many) (drop (k + 1) counts) | (k, (b, _), many) <- zip3 [0 ..] now counts, k > 0 ] ]
      ++ [ "inside: a point of the level " ++ show b ++ " lies outside the box of the high one" | (b, m) <- mine, not (within (boxAround (map partPositions (meshParts high))) m) ]
      ++ [ "faces: the level " ++ show b ++ " has a material that the high one does not have" | (b, m) <- mine, any (`notElem` map partMaterial (meshParts high)) (map partMaterial (meshParts m)) ]
      ++ [ "numbers: the level " ++ show b ++ " has one that is none" | (b, m) <- mine, p <- meshParts m, table <- [partPositions p, partNormals p, partUvs p], VS.any (\x -> isNaN x || isInfinite x) table ]
      ++ [ "tables: they do not belong together in the level " ++ show b | (b, m) <- mine, p <- meshParts m, let points = VS.length (partPositions p) `quot` 3
         , VS.length (partNormals p) `notElem` [0, 3 * points] || VS.length (partUvs p) `notElem` [0, 2 * points] || VS.any (>= fromIntegral points) (partIndices p) ]
      ++ [ "bytes: " ++ show why | why <- take 1 (prove (plannedSource after) (plannedAsset after)) ])
      where
        made  = plannedMade after
        was   = levelList (sourceLevels (plannedSource before))
        now   = levelList (sourceLevels (plannedSource after))
        counts = map (trianglesIn . snd) now
        mine  = [ l | l@(block, _) <- now, block `elem` made ]
        high  = levelHigh (sourceLevels (plannedSource after))

within :: Maybe Box -> Mesh -> Bool
within Nothing _ = True
within (Just (Box (Vec3 a b c) (Vec3 d e f))) mesh = and [ VS.and (VS.imap (\i x -> let { k = i `rem` 3; y = float2Double x } in y >= low !! k && y <= high !! k) (partPositions p)) | p <- meshParts mesh ]
  where (low, high) = ([a, b, c], [d, e, f])

-- | Each edge is used as often in one direction as in the other: there is no hole, also not along a seam or between two materials.
closed :: Mesh -> Bool
closed mesh = all (== 0) (M.fromListWith (+) (concat [ edge from to | [a, b, c] <- map (map fst) (cornersOf mesh), (from, to) <- [(a, b), (b, c), (c, a)] ]))
  where edge a b | a == b    = []
                 | a < b     = [((a, b), 1 :: Int)]
                 | otherwise = [((b, a), -1)]

-- | The place and the number of each corner, triangle by triangle.
cornersOf :: Mesh -> [[((Float, Float, Float), (Part, Int))]]
cornersOf mesh = concat [ threes [ (spot p (fromIntegral i), (p, fromIntegral i)) | i <- VS.toList (partIndices p) ] | p <- meshParts mesh ]
  where
    spot p i = let at k = partPositions p VS.! (3 * i + k) in (at 0, at 1, at 2)
    threes xs = case splitAt 3 xs of { (t, more) | length t == 3 -> t : threes more; _ -> [] }

-- | Six times what a closed mesh holds.
holds :: Mesh -> Double
holds mesh = sum [ x1 * (y2 * z3 - z2 * y3) - y1 * (x2 * z3 - z2 * x3) + z1 * (x2 * y3 - y2 * x3)
                 | [a, b, c] <- cornersOf mesh, let { (x1, y1, z1) = wide a; (x2, y2, z2) = wide b; (x3, y3, z3) = wide c } ]
  where wide ((x, y, z), _) = (float2Double x, float2Double y, float2Double z)

-- | Of the ball alone. Its mesh is round, also when the object stretches it. How far a point may lie from it grows with the triangles.
-- The lowest level may be two pixels off: that takes about half of the triangles that one pixel takes (303), and far less than its share.
ballRules :: Planned -> [String]
ballRules planned =
  [ "model: the ball of the test has a hole itself" | not (closed high) ]
  ++ [ "made: only " ++ show (plannedMade planned) | plannedMade planned /= [MediumBlock, LowBlock, LowestBlock] ]
  ++ [ "goal: the level " ++ show b ++ " has " ++ show (trianglesIn m) ++ " triangles of " ++ show (trianglesIn high) | (b, m) <- drop 1 (levelList (sourceLevels (plannedSource planned))), trianglesIn m > trianglesIn high `quot` (case b of { MediumBlock -> 3; LowBlock -> 9; _ -> 45 }) ]
  ++ concat [ map (("the level " ++ show b ++ ": ") ++) (level b m) | (b, m) <- drop 1 (levelList (sourceLevels (plannedSource planned))) ]
  where
    high = levelHigh (sourceLevels (plannedSource planned))
    level b m =
      [ "closed: it has a hole" | not (closed m) ]
      ++ [ "round: it holds " ++ showFFloat (Just 2) (holds m / holds high) " of what the model does" | holds m < 0.75 * holds high || holds m > 1.1 * holds high ]
      ++ [ "round: a point lies " ++ showFFloat (Just 3) (worst away m) " from the middle, and not 1" | worst away m > slack b m ]
      ++ [ "light: a normal looks " ++ showFFloat (Just 2) (worst turned m) " away from where it should" | worst turned m > 0.5 ]
      ++ [ "texture: a point has a place that is " ++ showFFloat (Just 2) (worst painted m) " away from its own" | worst painted m > 0.12 ]
      ++ [ "faces: a material is on the wrong half" | p <- meshParts m, z <- thirds (partPositions p), if partMaterial p == 0 then z < - border b else z > border b ]
    -- In parts of the radius. From where the lowest level begins, the two pixels that it may be off are 0.11 of it.
    slack b m = if b == LowestBlock then 0.07 else 3 / fromIntegral (max 1 (trianglesIn m)) + 0.02
    -- How far one half may reach into the other; the whole height is 1. The stretched ball is flat: there two pixels are 0.26 of it.
    border b = if b == LowestBlock then 0.3 else 0.12
    worst f m = maximum (0 : [ f p i | p <- meshParts m, i <- [0 .. VS.length (partPositions p) `quot` 3 - 1] ])
    unit' p i = let at k = float2Double (partPositions p VS.! (3 * i + k)) in (2 * at 0, 2 * at 1, 2 * at 2)
    long (x, y, z) = sqrt (x * x + y * y + z * z)
    away p i = abs (long (unit' p i) - 1)
    turned p i = let { (x, y, z) = unit' p i; at k = float2Double (partNormals p VS.! (3 * i + k)) } in 1 - (x * at 0 + y * at 1 + z * at 2) / max 1.0e-9 (long (x, y, z) * long (at 0, at 1, at 2))
    -- Near a pole every place around it is as good as any other.
    painted p i =
      let (x, y, z) = unit' p i
          u  = float2Double (partUvs p VS.! (2 * i))
          v  = float2Double (partUvs p VS.! (2 * i + 1))
          u' = atan2 y x / (2 * pi)
          around = let d = abs (u - u') in min (abs (d - fromIntegral (round d :: Int))) 1
      in max (abs (v - (1 - acos (max (-1) (min 1 z)) / pi))) (if x * x + y * y < 0.15 then 0 else around * sqrt (x * x + y * y))
    thirds table = [ table VS.! i | i <- [2, 5 .. VS.length table - 1] ]

-- ------------------------------------------------------------------------------------------------ the runs

planFor :: Scene -> Plan
planFor = makePlan usualRig

-- | First what is wrong with the ball, then what would be wrong with any model.
balls :: Bend -> IO ([String], [String])
balls how = (\found -> (concatMap fst found, concatMap snd found)) <$> forM [("a ball", (1, 1, 1)), ("a large ball", (30, 30, 30)), ("a stretched ball", (1, 3, 0.4))] (\(name, (a, b, c)) -> do
  let file = planFor (sceneWith [(Mesh "" (globe 96), stretched (Vec3 a b c))])
  new <- bent how <$> withOwnLevels AsItLooks (pure ()) file
  putStrLn ("  " ++ name ++ ": " ++ show [ trianglesIn m | p <- planAssets new, (_, m) <- levelList (sourceLevels (plannedSource p)) ] ++ " triangles")
  pure (map ((name ++ ": ") ++) (concatMap ballRules (planAssets new)), map ((name ++ ": ") ++) (rules file new)))

-- | What the file brings stays: one ball has a level of its own in the middle, the next one a very light one, the last one at the end.
owns :: Bend -> IO [String]
owns how = concat <$> forM [ ("medium", \l m -> l { levelMedium = Just m }, 40, [LowBlock, LowestBlock]), ("light medium", \l m -> l { levelMedium = Just m }, 12, [LowBlock, LowestBlock])
                              , ("lowest", \l m -> l { levelLowest = Just m }, 8, [MediumBlock, LowBlock]) ] (\(name, put, around, wanted) -> do
  let plain' = planFor (sceneWith [(Mesh "" (globe 64), identity)])
      file   = plain' { planAssets = map own (planAssets plain') }
      own p  = let { s = plannedSource p; s' = s { sourceLevels = put (sourceLevels s) (Mesh "" (globe around)) } } in p { plannedSource = s', plannedAsset = either (error . show) id (encode s') }
  new <- bent how <$> withOwnLevels AsItLooks (pure ()) file
  lighter <- mapM (\light -> bent how <$> withOwnLevels light (pure ()) file) [Lighter, Lightest]
  pure (map (("own " ++ name ++ ": ") ++) ([ "own: made are " ++ show (plannedMade p) | p <- planAssets new, plannedMade p /= wanted ] ++ rules file new ++ concatMap (rules file) lighter)))

randomModels :: Bend -> Int -> IO (Int, [String])
randomModels how count = do
  results <- forM [1 .. count] $ \n -> do
    let file = planFor (unGen genScene (mkQCGen n) 30)
    new   <- bent how <$> withOwnLevels AsItLooks (pure ()) file
    again <- if n <= 20 then bent how <$> withOwnLevels AsItLooks (pure ()) file else pure new
    pure (length (filter (not . null . plannedMade) (planAssets new)), map (("model " ++ show n ++ ": ") ++) (rules file new ++ [ "same: a second time it is another one" | new /= again ]))
  pure (sum (map fst results), concatMap snd results)

-- | The wraps of a heavy model have got more points, as long as they cost nothing. Our levels make it light, and then the wraps have
-- to be small again, also that of a thing that needs no level from us.
wraps :: IO [String]
wraps = do
  let scene  = sceneWith [(Mesh "" (globe 96), identity), (Mesh "" [boxPart 0 [0, 0, 0] [1, 1, 1], ball 64], identity)]
      file   = planFor scene
      small  = [ p { plannedSource = s, plannedAsset = either (error . show) id (encode s) } | p <- planAssets file, let s = (plannedSource p) { sourcePhysics = OneHull usualWrap } ]
      points = map (assetHulls . plannedAsset) . planAssets
      few    = file { planAssets = [ p { plannedSource = s, plannedAsset = either (error . show) id (encode s) } | (k, p) <- zip [0 :: Int ..] (planAssets file)
                                   , let { old = plannedSource p; s = if k == 0 then old else old { sourceLevels = let h = levelHigh (sourceLevels old) in Levels h (Just h) (Just h) (Just h) } } ] }
  new <- withOwnLevels AsItLooks (pure ()) few
  let again = roomier (const True) new { planAssets = [ p { plannedSource = s, plannedAsset = either (error . show) id (encode s) } | p <- planAssets new, let s = (plannedSource p) { sourcePhysics = OneHull usualWrap } ] }
  pure ([ "wraps: the test is no test any more: " ++ show (points few) | all ((<= usualWrap) . sum) (points few) ]
     ++ [ "wraps: there are " ++ show (length small) ++ " objects" | length small /= 2 ]
     ++ [ "wraps: they have " ++ show (points new) ++ " points, and need " ++ show (points again) | points new /= points again ])

-- | A knob of 2 mm on a ball of 1 m. When both have the same material, each part keeps its place among the faces, so the knob keeps a
-- triangle; with materials of its own it is gone from far away.
knobs :: IO [String]
knobs = concat <$> forM [True, False] (\stays -> do
  let knob = [ p { partMaterial = if stays then 0 else 1 + partMaterial p, partPositions = VS.map (* 0.002) (partPositions p) } | p <- globe 16 ]
      file = planFor (sceneWith [(Mesh "" (knob ++ [ p { partMaterial = 0 } | p <- globe 96 ]), identity)])
  new <- withOwnLevels AsItLooks (pure ()) file
  let last' = [ map (\part -> VS.length (partIndices part) `quot` 3) (meshParts m) | p <- planAssets new, (LowestBlock, m) <- levelList (sourceLevels (plannedSource p)) ]
  pure (map ((if stays then "knob with the same material: " else "knob with its own material: ") ++) (rules file new
    ++ [ "places: the lowest level has " ++ show last' ++ " triangles" | case last' of { [[a, b, c, d]] -> c < 10 || d < 10 || (if stays then (a, b) /= (1, 1) else (a, b) /= (0, 0)); _ -> True } ])))

-- | A hundred beads on a ball. Each keeps two triangles whatever happens. From far away nobody sees small ones: they go, and the ball
-- gets the triangles that they do not need. Large ones stay, and the ball has to stay a ball all the same.
beads :: IO [String]
beads = do
  let body    = globe 48
      place k = let { z = 1 - (2 * fromIntegral k + 1) / 100; r = sqrt (1 - z * z); turn = 2.399963 * fromIntegral k } in [0.5 * r * cos turn, 0.5 * r * sin turn, 0.5 * z]
      bead wide k = [ p { partPositions = VS.imap (\i x -> (place k !! (i `rem` 3)) + wide * x) (partPositions p) } | p <- globe 8 ]
      lowest scene = do
        let file = planFor scene
        new <- withOwnLevels AsItLooks (pure ()) file
        pure (rules file new, [ map (\part -> VS.length (partIndices part) `quot` 3) (meshParts m) | p <- planAssets new, (LowestBlock, m) <- levelList (sourceLevels (plannedSource p)) ])
  (_, alone) <- lowest (sceneWith [(Mesh "" body, identity)])
  let ballAlone = sum (concat alone)
  found <- forM [("small beads", 0.006, 150), ("large beads", 0.06, 40)] (\(name, wide, part) -> do
    (wrong, counts) <- lowest (sceneWith [(Mesh "" (body ++ [joined 2 (concatMap (bead wide) [0 .. 99 :: Int])]), identity)])
    putStrLn ("  " ++ name ++ ": " ++ show counts ++ " triangles, the ball alone " ++ show alone)
    pure (map ((name ++ ": ") ++) (wrong ++ [ "beads: the lowest level has " ++ show counts ++ " triangles, the ball alone " ++ show ballAlone
      | case counts of { [[a, b, c]] -> 100 * (a + b) < part * ballAlone || (c > 0) /= (name == "large beads"); _ -> True } ])))
  pure ([ "beads: the test is no test any more: the ball alone has " ++ show alone | ballAlone < 40 ] ++ concat found)

-- | Twenty-seven boxes with air between them. A box that loses a corner is wrong by more than half of its side. Where the medium level takes
-- over, 4 pixels are a twentieth of the side, and the 16 of the lightest button less than a quarter. So whatever button is pressed, that level
-- keeps every triangle, however far it stays above its share.
boxes :: IO [String]
boxes = concat <$> forM [minBound .. maxBound] (\light -> do
  let at   = [0, 1.25, 2.5]
      file = planFor (sceneWith [(Mesh "" [joined 0 [ boxPart 0 [x, y, z] [1, 1, 1] | x <- at, y <- at, z <- at ]], identity)])
  new <- withOwnLevels light (pure ()) file
  let levels = [ (block, trianglesIn m) | p <- planAssets new, (block, m) <- levelList (sourceLevels (plannedSource p)) ]
  putStrLn ("  boxes, " ++ show light ++ ": " ++ show levels ++ " triangles")
  pure (map (("boxes, " ++ show light ++ ": ") ++) (rules file new
    ++ [ "boxes: the test is no test any more: " ++ show levels | lookup HighBlock levels /= Just 324 ]
    ++ [ "boxes: the medium level has " ++ show n ++ " of 324 triangles" | Just n <- [lookup MediumBlock levels], n /= 324 ])))

-- | Several parts as one, with this material.
joined :: Int -> [Part] -> Part
joined material parts = (partOf material [] [] [] [])
  { partPositions = VS.concat (map partPositions parts), partNormals = VS.concat (map partNormals parts), partUvs = VS.concat (map partUvs parts)
  , partIndices = VS.concat [ VS.map (+ fromIntegral first) (partIndices p) | (p, first) <- zip parts (scanl (+) 0 (map vertexCount parts)) ] }

-- | When small parts go, the engine begins anew with what is left, and would take that for the model itself. So it has to remember what was
-- lost before. A ball that has lost all it may lose keeps its triangles when a knob has gone from it and the same is asked again; one that
-- has lost nothing yet loses as much as it would without a knob.
lostBefore :: IO [String]
lostBefore = do
  let thing      = joined 0 ([ p { partPositions = VS.map (* 0.002) (partPositions p) } | p <- globe 8 ] ++ globe 48)
      count      = triangleCount thing
      wear model = c_work model 1 0.01 1000 >>= \more -> when (more == 1) (wear model)
      -- How many triangles are left after each step.
      after steps = VS.unsafeWith (partPositions thing) $ \p -> VS.unsafeWith (partNormals thing) $ \n -> VS.unsafeWith (partUvs thing) $ \t ->
        VS.unsafeWith (partIndices thing) $ \i -> VS.unsafeWith (VS.replicate count 0) $ \m ->
          bracket (c_open p n t (fromIntegral (vertexCount thing)) i m (fromIntegral count)) c_close (\model -> forM steps (\step -> step model >> fromIntegral <$> c_left model)) :: IO [Int]
      knobOff model = void (c_drop model 0.01)
  worn  <- after [wear, knobOff, wear]
  fresh <- after [knobOff, wear]
  putStrLn ("  a ball with a knob: " ++ show worn ++ " triangles, the knob first: " ++ show fresh)
  pure (map ("lost before: " ++) (case (worn, fresh) of
    ([one, two, three], [before, new]) ->
      [ "lost: the test is no test any more: " ++ show (count, worn, fresh) | 4 * one > 3 * count || two >= one || before >= count ]
      ++ [ "lost: of " ++ show two ++ " triangles that had to stay " ++ show three ++ " are left" | 100 * three < 97 * two ]
      ++ [ "lost: nothing was lost before, and still " ++ show new ++ " triangles are left, not about " ++ show two | 10 * new > 12 * two ]
    _ -> ["lost: the engine has not answered"]))

foreign import ccall safe "upload_levels_open"
  c_open :: Ptr Float -> Ptr Float -> Ptr Float -> Int32 -> Ptr Word32 -> Ptr Int32 -> Int32 -> IO (Ptr ())

foreign import ccall safe "upload_levels_drop"
  c_drop :: Ptr () -> CDouble -> IO Int32

foreign import ccall safe "upload_levels_work"
  c_work :: Ptr () -> Int32 -> CDouble -> Int32 -> IO Int32

foreign import ccall safe "upload_levels_left"
  c_left :: Ptr () -> IO Int32

foreign import ccall safe "upload_levels_close"
  c_close :: Ptr () -> IO ()

-- | One mesh, two objects that are stretched in different ways. What is good enough for the one has to be so for the other one too: no side
-- of either is more than five pixels too short from where a level takes over.
twoShapes :: IO [String]
twoShapes = do
  let scene = sceneWith [(Mesh "" (globe 96), stretched (Vec3 4 0.2 0.1)), (Mesh "" (globe 96), stretched (Vec3 0.5 2 0.1))]
      file  = planFor scene { sceneObjects = V.map (\o -> o { objectMeshId = 0 }) (sceneObjects scene) }
      sizes mesh = case boxAround (map partPositions (meshParts mesh)) of { Just (Box (Vec3 a b c) (Vec3 d e f)) -> [d - a, e - b, f - c]; Nothing -> [0, 0, 0] }
  new <- withOwnLevels AsItLooks (pure ()) file
  let short = [ maximum (zipWith3 (\full level wide -> (1 - level / full) * wide / pixelAt metres) (sizes (levelHigh levels)) (sizes mesh) [x, y, z])
              | planned <- planAssets new, p <- planPlacements new, let { levels = sourceLevels (plannedSource planned); Vec3 x y z = placementScale p }
              , (Just mesh, metres) <- zip [levelMedium levels, levelLow levels, levelLowest levels] (switches (radiusOf p planned)) ]
  putStrLn ("  two shapes of one mesh: too short by " ++ unwords [ showFFloat (Just 1) s "" | s <- short ] ++ " pixels")
  pure (map ("two shapes: " ++) (rules file new ++ [ "shapes: " ++ show (length (planAssets new)) ++ " assets and " ++ show (length short) ++ " levels" | length (planAssets new) /= 1 || length short /= 6 ]
    ++ [ "shapes: a side is " ++ showFFloat (Just 1) s "" ++ " pixels too short" | s <- short, s > 5 ]))

-- | Nobody makes a level for what is worn, and a small thing keeps its triangles.
untouched :: IO [String]
untouched = do
  let ball' = planFor (sceneWith [(Mesh "" (globe 32), identity)])
      worn  = ball' { planAssets = [ p { plannedSource = (plannedSource p) { sourceSkin = Just (WornSkin (V.singleton "mPelvis") (V.singleton identity) Nothing False 0) } } | p <- planAssets ball' ] }
      small = planFor (sceneWith [(Mesh "" [boxPart 0 [0, 0, 0] [1, 1, 1], boxPart 1 [2, 0, 0] [1, 1, 1]], identity)])
  concat <$> forM [("worn", worn), ("small", small)] (\(name, file) -> do
    new <- withOwnLevels AsItLooks (pure ()) file
    pure [ name ++ ": it has changed" | new /= file ])

-- | Somebody opens a newer file at one moment or another: that ends it, and the next one is made as if nothing had been.
stops :: IO (Int, [String])
stops = do
  let file = planFor (sceneWith [(hills, identity)])
      ball' = planFor (sceneWith [(Mesh "" (globe 32), identity)])
  good  <- withOwnLevels AsItLooks (pure ()) ball'
  found <- forM [1, 2, 3, 7, 12] $ \n -> do
    asked <- newIORef (0 :: Int)
    let ask = modifyIORef' asked (+ 1) >> readIORef asked >>= \k -> when (k >= n) (throwIO (ErrorCall "newer"))
    t0  <- getMonotonicTimeNSec
    got <- try (withOwnLevels AsItLooks ask file)
    t1  <- getMonotonicTimeNSec
    next <- withOwnLevels AsItLooks (pure ()) ball'
    let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
    pure ([ "stop: after " ++ show n ++ " questions it was ready" | Right _ <- [got :: Either ErrorCall Plan] ]
       ++ [ "stop: the end after " ++ show n ++ " questions took " ++ showFFloat (Just 0) ms " ms" | ms > 1500 + 300 * fromIntegral n ]
       ++ [ "stop: the next one is another one" | next /= good ])
  -- Without any time the plan stays as it was.
  late <- withOwnLevelsIn 0 AsItLooks (pure ()) ball'
  pure (length found + 1, concat found ++ [ "late: something was made without time" | late /= ball' ])

-- | What the window says: that we have made them, and nothing any more about what is missing.
words' :: IO [String]
words' = concat <$> forM [plain'', plain'' { sceneObjects = V.map (\o -> o { objectSkin = 0 }) (sceneObjects plain''), sceneMeshes = V.map hung (sceneMeshes plain'')
                                       , sceneSkins = V.singleton (Skin (V.singleton "Tentacle") (V.singleton identity) (V.singleton identity)) }] (\scene -> do
  let file  = planFor scene
      about = [ f | f <- checkScene scene, findingKind f == NoLowerLevels ]
  new <- withOwnLevels AsItLooks (pure ()) file
  pure ([ "words: the check says nothing about missing levels" | null about ]
     ++ [ "words: as long as nothing is made, the finding stays: " ++ show (map findingKind (aboutLevels file about)) | map findingKind (aboutLevels file about) /= [NoLowerLevels] ]
     ++ [ "words: then: " ++ show (map (\f -> (findingKind f, findingLevel f)) (aboutLevels new about)) | map (\f -> (findingKind f, findingLevel f)) (aboutLevels new about) /= [(LevelsMade, GoodToKnow)] ]))
  where
    plain'' = sceneWith [(Mesh "" (globe 64), identity)]
    -- On a bone that Second Life does not know. So it goes up as an ordinary object.
    hung m  = m { meshParts = [ p { partJoints = VS.replicate (4 * vertexCount p) 0, partWeights = VS.generate (4 * vertexCount p) (\i -> if i `rem` 4 == 0 then 1 else 0) } | p <- meshParts m ] }

-- | Each square has four points of its own, also where it touches another one.
squares :: [[[Double]]] -> Part
squares these = partOf 0 (concat these) [] [] (concat [ map (4 * k +) [0, 1, 2, 0, 2, 3] | k <- [0 .. length these - 1] ])

-- | So many leaves that do not touch each other.
cards :: Int -> Part
cards many = squares [ [ [x + u, y + v, z] | (u, v) <- [(0, 0), (0.01, 0), (0.01, 0.01), (0, 0.01)] ]
                     | k <- [0 .. many - 1], let { (row, column) = k `quotRem` 100; x = fromIntegral column / 50; y = fromIntegral row / 50; z = fromIntegral (k `rem` 7) / 50 } ]

-- | 20 storeys of four walls. Their points are split because each wall looks another way, but the house is one piece. Each wall begins with
-- a corner that no wall before it has: only its other corners say that it belongs to them.
house :: Part
house = squares [ [ [x, y, fromIntegral (storey + up)] | (side, up) <- [(wall + 1, 1), (wall, 1), (wall, 0), (wall + 1, 0)], let (x, y) = corner side ] | storey <- [0 .. 19 :: Int], wall <- [0 .. 3 :: Int] ]
  where corner side = case side `rem` 4 of { 0 -> (0, 0); 1 -> (1, 0); 2 -> (1, 1); _ -> (0, 1) }

-- | When the window speaks of loose leaves. The lowest level is put in by hand: what the engine makes of a leaf is not asked here, only
-- whose level it is.
leaves :: IO [String]
leaves = do
  let plans things = planFor (sceneWith [ (Mesh "" parts, identity) | parts <- things ])
      -- The first so many objects get a lowest level: one of ours, or one that the file has brought.
      ready ours many plan = plan { planAssets = [ if k < many then lowest ours p else p | (k, p) <- zip [0 :: Int ..] (planAssets plan) ] }
      lowest ours p = let s = plannedSource p in p { plannedMade = [ LowestBlock | ours ], plannedSource = s { sourceLevels = (sourceLevels s) { levelLowest = Just (Mesh "" [boxPart 0 [0, 0, 0] [1, 1, 1]]) } } }
      tree = ready True 1 (plans [[cards 200]])
      -- The first object stands there so many times.
      times many plan = plan { planPlacements = concat [ replicate (if placementAsset p == 0 then many else 1) p | p <- planPlacements plan ] }
      rows =
        [ ("200 leaves", True, tree), ("50 leaves", True, ready True 1 (plans [[cards 50]])), ("49 leaves", False, ready True 1 (plans [[cards 49]]))
        , ("a house whose walls have points of their own", False, ready True 1 (plans [[house]]))
        , ("200 leaves on a ball of 5,040 triangles", False, ready True 1 (plans [cards 200 : globe 72])), ("the same as two objects", False, ready True 2 (plans [[cards 200], globe 72]))
        , ("200 leaves whose lowest level is from the file", False, ready False 1 (plans [[cards 200]]))
        , ("200 leaves beside something without a lowest level", False, ready True 1 (plans [[cards 200], [ball 64]]))
        , ("200 leaves that get no lowest level", True, plans [[cards 200]])
        , ("200 leaves beside a ball with 60 leaves that gets no lowest level", False, ready True 1 (plans [[cards 200], [cards 60, ball 200]]))
        , ("30 leaves that stand there twice", True, times 2 (ready True 1 (plans [[cards 30]])))
        , ("200 leaves that stand there 20 times, beside a ball of 5,040 triangles", True, times 20 (ready True 2 (plans [[cards 200], globe 72]))) ]
      forest = cards 100000
      woods  = tree { planAssets = [ p { plannedSource = s { sourceLevels = (sourceLevels s) { levelHigh = Mesh "" [forest] } } } | p <- planAssets tree, let s = plannedSource p ] }
  _    <- evaluate (VS.length (partPositions forest) + VS.length (partIndices forest))
  t0   <- getMonotonicTimeNSec
  many <- evaluate (manyLeaves woods)
  t1   <- getMonotonicTimeNSec
  let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
  putStrLn ("  100,000 leaves are counted in " ++ showFFloat (Just 0) ms " ms")
  pure ([ "leaves: " ++ name ++ ": the window " ++ (if wanted then "says nothing" else "speaks of them") | (name, wanted, plan) <- rows ++ [("100,000 leaves", True, woods)], manyLeaves plan /= wanted ]
     ++ [ "leaves: 100,000 of them take " ++ showFFloat (Just 0) ms " ms" | many, ms > 500 ])

-- ------------------------------------------------------------------------------------------------ lighter by hand

-- | The triangles that people see where the medium, the low and the lowest level begin. Where one is missing that is the next lower one, and
-- when there is none the next better one.
fromAfar :: Planned -> [Int]
fromAfar planned = [ case filter ((<= block) . fst) counts of { (_, n) : _ -> n; [] -> snd (last counts) } | block <- [MediumBlock, LowBlock, LowestBlock] ]
  where counts = [ (block, trianglesIn mesh) | (block, mesh) <- levelList (sourceLevels (plannedSource planned)) ]

-- | The three buttons, one after the other: each has fewer triangles than the one before it, at every distance. On a ball it has to be much
-- less. A soup of a few triangles can end one or two higher, because the engine looks for its way anew when it may go further. That is counted.
buttons :: IO [String]
buttons = do
  let threeOf file = mapM (\light -> withOwnLevels light (pure ()) file) [minBound .. maxBound]
  round' <- threeOf (planFor (sceneWith [(Mesh "" (globe 96), identity)]))
  let sums = map (sum . concatMap fromAfar . planAssets) round'
  putStrLn ("  the three buttons on a ball: " ++ show (map (map fromAfar . planAssets) round') ++ " triangles")
  found <- forM [1 .. 200 :: Int] $ \n -> do
    let file = planFor (unGen genScene (mkQCGen n) 30)
    plans <- threeOf file
    let steps = [ (before, after) | (one, two) <- zip plans (drop 1 plans), (a, b) <- zip (planAssets one) (planAssets two), (before, after) <- zip (fromAfar a) (fromAfar b) ]
    pure ( (length steps, length (filter (uncurry (<)) steps))
         , map (("model " ++ show n ++ ": ") ++) ([ "lighter: " ++ show after ++ " triangles and not " ++ show before ++ " or fewer" | (before, after) <- steps, after > before + 2 ]
             ++ concatMap (rules file) (drop 1 plans)) )
  let (all', more) = (sum (map (fst . fst) found), sum (map (snd . fst) found))
  putStrLn ("  the three buttons on 200 random models: " ++ show more ++ " of " ++ show all' ++ " levels have more triangles than with the button before")
  pure (map ("buttons: " ++) ([ "lighter: the three have " ++ show sums ++ " triangles" | case sums of { [a, b, c] -> 4 * b > 3 * a || 4 * c > 3 * b; _ -> True } ]
    ++ [ "lighter: " ++ show more ++ " of " ++ show all' ++ " levels have more triangles than with the button before" | 20 * more > all' ] ++ concatMap snd found))

-- | So many loose leaves of 30 cm around a trunk, each turned in another way. Number 7 is a long blade, and number 100 is ten times as large.
-- Every sixth one has two layers: its front has one material and its back another. A corner says in its UV which leaf it belongs to and which
-- corner it is.
leafTree :: Int -> [Part]
leafTree count = [ layer 0 [0 .. count - 1] 0 [0, 1, 2, 0, 2, 3], layer 1 [5, 11 .. count - 1] 4 [0, 2, 1, 0, 3, 2], boxPart 2 [0, 0, 1.5] [0.3, 0.3, 3] ]
  where
    layer material these start corners = partOf material (concatMap leaf these) [ [sin (fromIntegral k), cos (fromIntegral k), 0] | k <- these, _ <- [0 .. 3 :: Int] ]
      [ [fromIntegral k, fromIntegral (start + c)] | k <- these, c <- [0 .. 3 :: Int] ] [ 4 * n + c | n <- [0 .. length these - 1], c <- corners ]
    leaf k = [ zipWith3 (\m u v -> m + s * wide * u + t * high * v) middle one two | (s, t) <- [(-1, -1), (1, -1), (1, 1), (-1, 1)] ]
      where
        x      = fromIntegral k :: Double
        z      = 1 - (2 * x + 1) / fromIntegral count
        r      = sqrt (1 - z * z)
        far    = 1.2 + 0.8 * (0.618034 * x - fromIntegral (floor (0.618034 * x) :: Int))
        middle = [far * r * cos (2.399963 * x), far * r * sin (2.399963 * x), 4 + far * z]
        one    = [cos (1.7 * x) * cos (2.3 * x), sin (1.7 * x) * cos (2.3 * x), sin (2.3 * x)]
        two    = [- sin (1.7 * x), cos (1.7 * x), 0]
        (wide, high) = case k of { 7 -> (0.05, 0.75); 100 -> (1.5, 1.5); _ -> (0.15, 0.15) }

-- | The triangles of each leaf of that tree. A corner is told by its number and its normal, and where it lies in an object of this scale.
leavesIn :: Vec3 -> Mesh -> M.Map Int [[((Int, [Float]), Vec3)]]
leavesIn (Vec3 a b c) mesh = M.fromListWith (++)
  [ (number who `quot` 10, [[ ((number at', normal at'), place spot) | (spot, at') <- triangle ]])
  | triangle@((_, who) : _) <- cornersOf mesh { meshParts = filter ((< 2) . partMaterial) (meshParts mesh) } ]
  where
    number (p, i)   = round (10 * partUvs p VS.! (2 * i) + partUvs p VS.! (2 * i + 1)) :: Int
    normal (p, i)   = VS.toList (VS.slice (3 * i) 3 (partNormals p))
    place (x, y, z) = Vec3 (a * float2Double x) (b * float2Double y) (c * float2Double z)

-- | The surface of these leaves.
covers :: M.Map Int [[((Int, [Float]), Vec3)]] -> Double
covers found = sum [ sqrt (square (cross (zipVec (-) q p) (zipVec (-) r p))) / 2 | triangles <- M.elems found, [(_, p), (_, q), (_, r)] <- triangles ]

-- | A tree of loose leaves, as it is and drawn out by its object. With the true look every leaf keeps a triangle. With the two other buttons a
-- leaf goes whole or stays whole, with both of its layers; no corner goes further than 4 or 8 pixels (and what the points lose when they are
-- rounded); it keeps its shape, also at the edge of the tree; all together have the surface of before, unless that takes more triangles than
-- there may be; none comes back at a lower level; the largest one stays, and so does the trunk.
trees :: IO [String]
trees = concat <$> forM [ (name, shape, light) | (name, shape) <- [("a tree", Vec3 1 1 1), ("a tree that is drawn out", Vec3 1 1.5 0.7)], light <- [minBound .. maxBound] ] (\(name, shape, light) -> do
  let count = 300
      file  = planFor (sceneWith [(Mesh "" (leafTree count), stretched shape)])
  new <- withOwnLevels light (pure ()) file
  let counts = map fromAfar (planAssets new)
      one p planned =
        let its          = sourceLevels (plannedSource planned)
            old          = leavesIn shape (levelHigh its)
            spots        = M.fromList [ (who, place) | triangles <- M.elems old, triangle <- triangles, ((who, _), place) <- triangle ]
            theirs       = sum (map length (M.elems old))
            found        = [ (block, mesh, leavesIn shape mesh) | (block, mesh) <- drop 1 (levelList its) ]
        in [ "levels: made are " ++ show (plannedMade planned) | plannedMade planned /= [MediumBlock, LowBlock, LowestBlock] ]
           ++ [ "test: it has " ++ show (M.size old, theirs) ++ " leaves and triangles" | (M.size old, theirs) /= (300, 700) ]
           ++ concat [ map (("the level " ++ show block ++ ": ") ++) (level old spots theirs above (share, metres) mesh here)
                     | ((block, mesh, here), above, share, metres) <- zip4 found (old : [ h | (_, _, h) <- found ]) [3, 9, 27] (switches (radiusOf p planned)) ]
      level old spots theirs above (share, metres) mesh here =
        let pixels    = if light == Lighter then 4 else 8 :: Double
            -- As many as there are layers: 250 leaves have one, and 50 have a front and a back.
            most      = if light == Lighter then 350 else min 350 (theirs `quot` share)
            triangles = sum (map length (M.elems here))
            moved     = maximum (0 : [ sqrt (square (zipVec (-) place (M.findWithDefault place who spots))) / pixelAt metres | ts <- M.elems here, t <- ts, ((who, _), place) <- t ])
            surface   = covers here / covers old
            -- How far the three sides of a triangle are from having grown by the same factor.
            squashed  = maximum (0 : [ abs (long - sum news / max 1.0e-9 (sum olds) * was) / pixelAt metres
                                     | ts <- M.elems here, t <- ts, let { news = sidesOf (map snd t); olds = sidesOf [ M.findWithDefault place who spots | ((who, _), place) <- t ] }, (long, was) <- zip news olds ])
        in [ "leaves: of number " ++ show k ++ " only a part is there, or it has other corners" | k <- take 1 [ k | (k, ts) <- M.toList here, sort (map (map fst) ts) /= maybe [] (sort . map (map fst)) (M.lookup k old) ] ]
           ++ [ "moved: a corner has gone " ++ showFFloat (Just 2) moved " pixels" | moved > pixels + 0.15 ]
           ++ [ "shape: a leaf is squashed by " ++ showFFloat (Just 2) squashed " pixels" | squashed > 0.5 ]
           ++ [ "surface: it is " ++ showFFloat (Just 2) surface " of the old one with " ++ show triangles ++ " triangles of " ++ show most
              | surface > 1.02 || surface < 0.9 && triangles + max 8 (most `quot` 20) < most ]
           ++ [ "many: there are " ++ show triangles ++ " triangles, and at most " ++ show most ++ " were allowed" | triangles > most ]
           ++ [ "again: a leaf is there that the level before did not have" | not (M.isSubmapOfBy (\_ _ -> True) here above) ]
           ++ [ "large: the largest leaf has gone" | M.notMember 100 here ]
           ++ [ "trunk: it has gone" | sum [ triangleCount q | q <- meshParts mesh, partMaterial q == 2 ] < 1 ]
  putStrLn ("  " ++ name ++ ", " ++ show light ++ ": " ++ show counts ++ " triangles")
  pure (map ((name ++ ", " ++ show light ++ ": ") ++) (rules file new
    ++ (if light == AsItLooks then [ "true: with the true look leaves have gone: " ++ show counts | any (any (< count)) counts ] else concat (zipWith one (planPlacements new) (planAssets new))))))
  where sidesOf corners = [ sqrt (square (zipVec (-) p q)) | (p, q) <- zip corners (drop 1 corners ++ take 1 corners) ]

-- | A tuft of 200 blades of grass, half a metre long and 3 mm wide. Four pixels are little against their length, so nearly all of them would have
-- to stay, each with two triangles, while for the true look the engine takes the half of every blade. So without a limit for the triangles
-- of the leaves "Lighter" would cost nearly twice as much here.
grass :: IO [String]
grass = do
  let blade k = [ [ far * cos turn + aside * cos (1.7 * x) + up * 0.1 * cos (2.3 * x), far * sin turn + aside * sin (1.7 * x) + up * 0.1 * sin (2.3 * x), up * (0.5 + 0.1 * part) ]
                | (aside, up) <- [(-0.0015, 0), (0.0015, 0), (0.0015, 1), (-0.0015, 1)] ]
        where { x = fromIntegral (k :: Int) :: Double; turn = 2.399963 * x; far = 0.5 * sqrt ((x + 0.5) / 200); part = 0.618034 * x - fromIntegral (floor (0.618034 * x) :: Int) }
      file = planFor (sceneWith [(Mesh "" [squares (map blade [0 .. 199])], identity)])
  plans <- mapM (\light -> withOwnLevels light (pure ()) file) [minBound .. maxBound]
  let counts = map (concatMap fromAfar . planAssets) plans
  putStrLn ("  the three buttons on 200 blades of grass: " ++ show counts ++ " triangles")
  pure ([ "grass: the three buttons give " ++ show counts ++ " triangles" | map length counts /= [3, 3, 3] || or [ after > before | (one, two) <- zip counts (drop 1 counts), (before, after) <- zip one two ] ]
     ++ map ("grass: " ++) (concatMap (rules file) plans))

-- | From how many on leaves go whole: at least 50 in all objects together, and they have more than half of the triangles of theirs. Otherwise each keeps
-- a triangle, whatever the button says. (Beside the ball a few go because they are too small to be seen.)
fewOrMany :: IO [String]
fewOrMany = concat <$> forM
  [ ("50 leaves", True, 50, sceneWith [(Mesh "" [cards 50], identity)]), ("49 leaves", False, 49, sceneWith [(Mesh "" [cards 49], identity)])
  , ("30 leaves that stand there twice", True, 30, twice (sceneWith [(Mesh "" [cards 30], identity), (Mesh "" [cards 30], identity)]))
  , ("30 leaves, and 31 on another twig", True, 30, sceneWith [(Mesh "" [cards 30], identity), (Mesh "" [cards 31], identity)])
  , ("60 leaves beside a small ball of 528 triangles", False, 60, sceneWith [(Mesh "" (cards 60 : [ p { partPositions = VS.map (* 0.1) (partPositions p) } | p <- globe 24 ]), identity)]) ] (\(name, whole, many, scene) -> do
    new <- withOwnLevels Lighter (pure ()) (planFor scene)
    let left = [ triangleCount p | planned <- take 1 (planAssets new), p <- take 1 (meshParts (snd (last (levelList (sourceLevels (plannedSource planned)))))) ]
    pure [ "few or many: " ++ name ++ ": the lowest level has " ++ show left ++ " triangles of them" | case left of { [n] -> if whole then 2 * n > many else 2 * n < many; _ -> True } ])
  where twice scene = scene { sceneObjects = V.map (\o -> o { objectMeshId = 0 }) (sceneObjects scene) }

-- | A wood of 100,000 leaves: which ones stay at three levels, and the points of those.
wood :: IO [String]
wood = do
  let forest = cards 100000
  _      <- evaluate (VS.length (partPositions forest) + VS.length (partIndices forest))
  t0     <- getMonotonicTimeNSec
  counts <- forM (drop 1 (scanl (\left far -> fewerLeaves far 100000 left) (leavesOf (Vec3 1 1 1) [forest]) [0.02, 0.07, 0.15])) (\left -> evaluate (sum (map triangleCount (leavesLeft 0.003 [] left))))
  t1     <- getMonotonicTimeNSec
  let ms = fromIntegral (t1 - t0) / 1.0e6 :: Double
  putStrLn ("  three levels of 100,000 leaves take " ++ showFFloat (Just 0) ms (" ms: " ++ show counts ++ " triangles"))
  pure ([ "wood: 100,000 leaves take " ++ showFFloat (Just 0) ms " ms" | ms > 1000 ]
     ++ [ "wood: the levels have " ++ show counts ++ " triangles" | case counts of { [a, b, c] -> a > 30000 || b > 3000 || c > 1000 || a <= b || b <= c || c < 100; _ -> True } ])

large :: IO (Double, [String])
large = do
  let file = planFor (sceneWith [(hills, identity)])
  _   <- evaluate (length (show (map (trianglesIn . levelHigh . sourceLevels . plannedSource) (planAssets file))))
  t0  <- getMonotonicTimeNSec
  new <- withOwnLevels AsItLooks (pure ()) file
  _   <- evaluate (length (show (map plannedMade (planAssets new))))
  t1  <- getMonotonicTimeNSec
  let ms = fromIntegral (t1 - t0) / 1.0e6
  putStrLn ("  204,800 triangles: " ++ showFFloat (Just 0) ms " ms, " ++ show [ trianglesIn m | p <- planAssets new, (_, m) <- levelList (sourceLevels (plannedSource p)) ])
  pure (ms, map ("large: " ++) (rules file new ++ [ "made: only " ++ show (plannedMade p) | p <- planAssets new, plannedMade p /= [MediumBlock, LowBlock, LowestBlock] ]))

-- ------------------------------------------------------------------------------------------------ the run

main :: IO ()
main = run `catch` \e -> case fromException e of
  Just code -> throwIO (code :: ExitCode)
  Nothing   -> putStrLn ("UPLOAD_LEVELS_SELFTEST CRASH " ++ take 400 (show (e :: SomeException))) >> exitWith (ExitFailure 3)

run :: IO ()
run = do
  hSetEncoding stdout utf8
  args <- getArgs
  let how     = case [ b | (a, b, _) <- bends, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      strange = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` [ s | (s, _, _) <- bends ] ]
      models  = 300
  unless (null strange) (putStrLn ("UPLOAD_LEVELS_SELFTEST unknown switch " ++ unwords strange) >> exitWith (ExitFailure 3))
  if how /= NoBend then mistakes how >>= \wrong -> finish wrong "" else do
    (round', all') <- balls NoBend
    own           <- owns NoBend
    (made, soups) <- randomModels NoBend models
    same          <- concat <$> sequence [untouched, wraps, knobs, beads, boxes, lostBefore, twoShapes, leaves]
    lighter       <- concat <$> sequence [buttons, trees, grass, fewOrMany, wood]
    (count, stop) <- stops
    told          <- words'
    (ms, big)     <- large
    missed        <- concat <$> forM bends (\(switch, b, rule) -> do
      noticed <- mistakes b
      pure [ switch ++ " is not noticed by the rule for " ++ rule ++ ", but: " ++ show (take 1 noticed) | not (any ((": " ++ rule ++ ": ") `isInfixOf`) (take 1 noticed)) ])
    finish (round' ++ all' ++ own ++ soups ++ same ++ lighter ++ stop ++ told ++ big ++ map ("bent: " ++) missed
             ++ [ "few: only " ++ show made ++ " random assets got a level" | made < 60 ] ++ [ "speed: 204,800 triangles take " ++ showFFloat (Just 1) (ms / 1000) " s" | ms > 15000 ])
           ("balls=3 own=2 models=" ++ show models ++ " stops=" ++ show count ++ " bent=" ++ show (length bends))
  where
    mistakes how
      | how == OwnLost                = owns how
      | how `elem` [Outside, AllThree] = snd <$> balls how
      | otherwise                     = fst <$> balls how

-- | One line at the end. A bad run lists what is wrong first, and the last line names the first of it.
finish :: [String] -> String -> IO ()
finish wrong told = case wrong of
  []        -> putStrLn ("UPLOAD_LEVELS_SELFTEST PASS " ++ told)
  first : _ -> do
    forM_ (take 20 wrong) (putStrLn . ("  WRONG " ++) . take 300)
    putStrLn ("UPLOAD_LEVELS_SELFTEST FAIL " ++ take 300 first)
    exitWith (ExitFailure 1)
