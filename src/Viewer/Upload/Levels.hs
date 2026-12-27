-- | Lower levels of detail for what brings none: the engine makes them (engine/upload_levels.h).
--
-- A level that the file brings always stays. What people wear is never made simpler: a knee needs all its points to bend.
-- What is made should have no more triangles than the levels that the Second Life Viewer makes, but it stops earlier when it would
-- look broken: more than four pixels wrong from where the level takes over. And it gets still fewer as long as it stays under one,
-- the lowest level under two: that is what a small thing pays most of its land impact for, and only far away one sees it.
--
-- A creator can ask for lighter levels: then all these numbers of pixels are twice or four times as large. And a model that is mostly
-- made of loose leaves shows fewer and larger ones ("Viewer.Upload.Leaves").
module Viewer.Upload.Levels
  ( withOwnLevels, aboutLevels, manyLeaves
    -- * For the test
  , withOwnLevelsIn, Rule(..), usualRule, pixelAt
  ) where

import Control.DeepSeq (rnf)
import Control.Exception (bracket, evaluate)
import Control.Monad (foldM)
import Data.Int (Int32)
import qualified Data.IntMap.Strict as IM
import Data.List (mapAccumL, partition, unzip4)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word32, Word64)
import Foreign.C.Types (CDouble(..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (double2Float, float2Double)

import Viewer.Upload.Asset
import Viewer.Upload.Check (fewTriangles, levelsHeavy, levelsMade, missingLevels)
import Viewer.Upload.Encode (encode)
import Viewer.Upload.Leaves
import Viewer.Upload.Model
import Viewer.Upload.Plan
import Viewer.Upload.Shape
import Viewer.Upload.Shown (Lightness(..))
import Viewer.Upload.Solid (isWorn, radiusOf, switches, trianglesIn)
import Viewer.Upload.Words (withFewerNames)

-- | How one level is made.
data Rule = Rule
  { ruleBlock :: !Block
  , ruleShare :: !Int      -- ^ it should have at most this part of the triangles of the high level (the Second Life Viewer takes the same three)
  , ruleTurn  :: !Int32    -- ^ normals in so many parts of 1
  , ruleStop  :: !Double   -- ^ it gets still fewer triangles as long as it is less than so many pixels off
  } deriving (Show, Eq)

usualRule :: [Rule]
usualRule = [Rule MediumBlock 3 16 1, Rule LowBlock 9 8 1, Rule LowestBlock 27 8 2]

-- | Every number of pixels in the rules counts so many times.
timesPixels :: Lightness -> Double
timesPixels light = case light of { AsItLooks -> 1; Lighter -> 2; Lightest -> 4 }

-- | The size of a pixel at so many metres: 1080 lines, 60 degrees from top to bottom.
pixelAt :: Double -> Double
pixelAt metres = 2 * metres * tan (pi / 6) / 1080

-- | So long it may take for all objects of a file, in nanoseconds. What is not ready then stays without lower levels, and the
-- window says so.
patience :: Word64
patience = 20000000000

-- | The plan with the levels that are missing. It asks again and again whether anybody still wants them: the question may throw.
withOwnLevels :: Lightness -> IO () -> Plan -> IO Plan
withOwnLevels = withOwnLevelsIn patience

-- | With another limit, in nanoseconds.
withOwnLevelsIn :: Word64 -> Lightness -> IO () -> Plan -> IO Plan
withOwnLevelsIn limit' light wanted plan = do
  end    <- (+ limit') <$> getMonotonicTimeNSec
  assets <- mapM (\(n, planned) -> maybe (pure planned) (\(_, radius, world) -> made light wanted end planned (many, radius, world)) (IM.lookup n seen)) (zip [0 ..] (planAssets plan))
  -- The wraps have got more points as long as they cost nothing. The new levels make the model cheaper, so that is worked out again.
  pure (if any (not . null . plannedMade) assets then roomier (const True) plan { planAssets = assets } else plan)
  where
    -- How many objects show an asset, the largest radius of them, and how long 1 of its mesh is there in each direction. They can be stretched
    -- in different ways. So the longest counts, each beside the size of its object: none gets a level that is coarser than its own pixels.
    seen = IM.map together (IM.fromListWith (++)
      [ (placementAsset p, [(radiusOf p planned, inWorld p planned)]) | p <- planPlacements plan, Just planned <- [IM.lookup (placementAsset p) assetsByNumber] ])
    together sizes = let largest = maximum (map fst sizes) in (length sizes, largest, foldr1 (zipVec max) [ mapVec (* (largest / max 1.0e-9 radius)) world | (radius, world) <- sizes ])
    -- Are there 50 loose cards, all objects together? The window counts like that too ('manyLeaves'), so it promises nothing that does not happen:
    -- three flowers with twenty leaves each have as many as one with sixty.
    many = sum [ times * fst (looseCards (visibleParts (levelHigh (sourceLevels (plannedSource planned)))))
               | (n, planned) <- zip [0 ..] (planAssets plan), lacksLowest planned, Just (times, _, _) <- [IM.lookup n seen] ] >= 50
    inWorld p planned = zipVec (\whole one -> if one > 0 && whole > 0 then whole / one else 0) (placementScale p) (assetSize (plannedAsset planned))
    assetsByNumber = IM.fromList (zip [0 ..] (planAssets plan))

-- | An object with the levels it has no own ones for, or as it was.
made :: Lightness -> IO () -> Word64 -> Planned -> (Bool, Double, Vec3) -> IO Planned
made light wanted end planned (many, radius, world)
  | isWorn planned || trianglesIn high <= fewTriangles || null missing = pure planned
  | otherwise = do
    inTime <- goesOn
    if not inTime then pure planned else do
      levels <- if leafy then withFewerLeaves else fromEngine high
      -- Worked out here and now: whoever asks for levels can catch what goes wrong.
      evaluate (let whole = fromMaybe planned (withThem (worthIt (map (fmap withStandIns) levels))) in rnf (plannedSource whole, plannedAsset whole) `seq` whole)
  where
    source  = plannedSource planned
    own     = levelList (sourceLevels source)
    high    = levelHigh (sourceLevels source)
    missing = [ (rule, pixelAt metres) | (rule, metres) <- zip usualRule (switches radius), ruleBlock rule `notElem` map fst own ]
    -- An object can be stretched where it stands. Then a millimetre of its mesh is not the same length in every direction.
    -- 1 for the longest one: most objects are not stretched, and their points stay as they are, to the last digit.
    most          = let Vec3 a b c = world in maximum [a, b, c]
    stretch       = let Vec3 a b c = world in Vec3 (part a) (part b) (part c)
    part x        = if most > 0 && x > 0 then x / most else 1
    inMesh metres = if most > 0 then metres / most else metres

    goesOn = wanted >> (<= end) <$> getMonotonicTimeNSec

    -- A level of ours has fewer triangles than the level of the file above it, when that is a very light one.
    fewest rule = minimum [ trianglesIn mesh | (block, mesh) <- own, block > ruleBlock rule ] - 1

    -- The levels that the engine makes of a mesh, the last one first.
    fromEngine mesh = fromMaybe [] <$> withModel stretch mesh (\model -> foldM (next model) [] missing)

    -- The levels that are ready, the last one first. After a trouble there is none any more.
    next model before (rule, pixel) = do
      let goal = max 1 (min (trianglesIn (modelMesh model) `quot` ruleShare rule) (fewest rule))
          size = inMesh pixel
          far  = timesPixels light * size
      -- What nobody can see goes first. Otherwise a hundred screws use up the triangles, and what they sit on is ruined.
      begun <- goesOn
      ready <- if begun then (== 0) <$> c_drop (modelHandle model) (CDouble far) else pure False
      fine  <- if ready then workOn goal (4 * far) else pure False
      -- The level could stay like this. So it does when the time ends now.
      _     <- if fine then workOn 1 (ruleStop rule * far) else pure False
      mesh  <- if fine then taken model (size / 6) (ruleTurn rule) else pure Nothing
      pure (maybe before (\m -> (ruleBlock rule, m) : before) mesh)
      where
        workOn :: Int -> Double -> IO Bool
        workOn goal err = do
          more <- goesOn
          if not more then pure False else do
            left <- c_work (modelHandle model) (fromIntegral goal) (CDouble err) 30
            case left of { 1 -> workOn goal err; 0 -> pure True; _ -> pure False }

    -- An object that is mostly loose cards, in a model that has enough of them. Whoever asks for the true look gets all of its leaves.
    leafy  = light /= AsItLooks && many && 2 * theirs > trianglesIn high
    leaves = leavesOf stretch shown
    (_, theirs, layers) = leavesSum leaves

    -- Its cards go whole or stay whole, and the engine gets everything else, when there is anything. No corner of a card goes further than
    -- 4 pixels, or 8 for the lightest levels. With the true look every card keeps one triangle at least, and one of its back if it has one. So
    -- there are never more triangles than layers here: long blades of grass, of which the engine takes the half, would cost more than before.
    -- And the lightest levels keep to the share that any other model has, also when large leaves then cover less than they did.
    withFewerLeaves = do
      let bare = withoutLeaves leaves
          rest = high { meshParts = filter ((> 0) . triangleCount) bare }
      ready <- if null (meshParts rest) then pure [ (ruleBlock rule, rest) | (rule, _) <- missing ] else fromEngine rest
      pure (reverse (concat (snd (mapAccumL (leavesAt bare ready) leaves missing))))
    leavesAt bare ready before (rule, pixel) = case lookup (ruleBlock rule) ready of
      Nothing   -> (before, [])
      Just rest ->
        let size  = inMesh pixel
            room  = minimum [layers, if light == Lightest then theirs `quot` ruleShare rule else layers, fewest rule - trianglesIn rest]
            after = fewerLeaves (2 * timesPixels light * size) room before
            kept  = inPlace bare (meshParts rest)
        in (after, [(ruleBlock rule, high { meshParts = zipWith beside kept (leavesLeft (size / 6) kept after) })])
    -- What the engine has left of each part. It never got those that were nothing but cards.
    inPlace (p : more) (left : others) | triangleCount p > 0 = left : inPlace more others
    inPlace (p : more) others                                = p : inPlace more others
    inPlace [] _                                             = []

    -- A material that is too small to be seen goes, and its place stays empty. But parts with one name are told apart by nothing but
    -- their order ("Viewer.Upload.Encode" looks for the name), so of those each one keeps a triangle.
    withStandIns m = m { meshParts = zipWith3 standIn names shown (meshParts m) }
    standIn name whole left
      | triangleCount left == 0 && length (filter (== name) names) > 1 = firstTriangle whole
      | otherwise                                                      = left
    shown = visibleParts high
    names = map (nameIn (sourceNames source) . partMaterial) shown

    -- A level that is not smaller than the one above it says nothing new. When a smaller one comes below it, it stays: without
    -- it Second Life would show that one. A level of the file that is larger than ours comes first anyway.
    worthIt levels = [ (block, mesh) | (block, mesh, _) <- reverse (dropWhile (\(_, mesh, larger) -> trianglesIn mesh >= larger) counted) ]
      where counted = [ (block, mesh, above block) | (block, mesh) <- levels, trianglesIn mesh > below block ]
            above block = minimum [ trianglesIn mesh | (other, mesh) <- own ++ levels, other > block ]
            below block = maximum (0 : [ trianglesIn mesh | (other, mesh) <- own, other < block ])

    withThem [] = Nothing
    withThem levels =
      let get block      = lookup block (own ++ levels)
          changed        = source { sourceLevels  = Levels high (get MediumBlock) (get LowBlock) (get LowestBlock)
                                  , sourcePhysics = case sourcePhysics source of { OneHull _ -> OneHull usualWrap; other -> other } }
      in either (const Nothing) (\asset -> Just planned { plannedSource = changed, plannedAsset = asset, plannedMade = map fst levels }) (encode changed)

-- | The checks know only the file. What is missing there and we have made is no trouble any more; what we could not make stays
-- one. One name for each asset, as the checks do it.
aboutLevels :: Plan -> [Finding] -> [Finding]
aboutLevels plan = concatMap change
  where
    change f
      | findingKind f /= NoLowerLevels = [f]
      | otherwise = map withFewerNames ([ missingLevels (all ((== 1) . length . levelsIn . snd) still) (map fst still) | not (null still) ]
          ++ [ levelsHeavy (map fst heavy) | not (null heavy) ] ++ [ levelsMade (map fst light) | not (null light) ])
    levelsIn = levelList . sourceLevels . plannedSource
    names    = IM.fromListWith (\_ first -> first) [ (placementAsset p, placementName p) | p <- planPlacements plan ]
    things   = [ (name, planned) | (n, planned) <- zip [0 ..] (planAssets plan), Just name <- [IM.lookup n names] ]
    helped   = [ thing | thing@(_, planned) <- things, LowestBlock `elem` plannedMade planned ]
    (heavy, light) = partition (\(_, planned) -> trianglesIn (snd (last (levelsIn planned))) > max fewTriangles (trianglesIn (levelHigh (sourceLevels (plannedSource planned))) `quot` 8)) helped
    still    = [ thing | thing@(_, planned) <- things, lacksLowest planned ]

-- | Does it have no lowest level, and too many triangles to go without one?
lacksLowest :: Planned -> Bool
lacksLowest planned = not (isWorn planned) && LowestBlock `notElem` map fst its && trianglesIn (snd (last its)) > fewTriangles
  where its = levelList (sourceLevels (plannedSource planned))

-- | Is the model mostly loose cards, like a tree with its leaves? A card has hardly anything to give: of two triangles one is half of it. So
-- the levels that we make for cards stay heavy, and for large ones there are none at all. Then the window says that Lighter costs much less.
-- More than half of all triangles have to be such cards, and at least 50 cards: a few loose pieces are in every model. All objects
-- count together, as for the land impact. Cards with a lowest level from the file do not count, that one is as heavy as its creator wants.
-- And never while something that is not mostly cards has no lowest level: that costs more, and its creator can do something about it.
manyLeaves :: Plan -> Bool
manyLeaves plan = not (or missing) && sum cards >= 50 && 2 * sum theirs > sum whole
  where
    (missing, cards, theirs, whole) = unzip4
      [ (lacksLowest planned && 2 * triangles <= every, times * count, times * triangles, times * every)
      | (times, planned) <- used
      , let parts              = visibleParts (levelHigh (sourceLevels (plannedSource planned)))
            every              = sum (map triangleCount parts)
            (count, triangles) = if LowestBlock `elem` plannedMade planned || lacksLowest planned then looseCards parts else (0, 0) ]
    used  = [ (times, planned) | (n, planned) <- zip [0 ..] (planAssets plan), Just times <- [IM.lookup n users] ]
    -- How many objects show each asset.
    users = IM.fromListWith (+) [ (placementAsset p, 1 :: Int) | p <- planPlacements plan ]

-- ------------------------------------------------------------------------------------------------ the engine's side

data Model = Model
  { modelHandle  :: !(Ptr ())
  , modelMesh    :: !Mesh
  , modelStretch :: !Vec3
  }

-- | Nothing: the engine cannot read it.
withModel :: Vec3 -> Mesh -> (Model -> IO a) -> IO (Maybe a)
withModel stretch@(Vec3 sx sy sz) mesh act = bracket open (\handle -> if handle == nullPtr then pure () else c_close handle)
  (\handle -> if handle == nullPtr then pure Nothing else Just <$> act (Model handle mesh stretch))
  where
    parts     = visibleParts mesh
    counts    = map vertexCount parts
    positions = VS.concat [ perAxis (\k x -> x * axis k) (partPositions p) | p <- parts ]
    normals   = VS.concat [ if VS.null (partNormals p) then VS.generate (3 * n) (\i -> if i `rem` 3 == 2 then 1 else 0) else leaning (Vec3 (1 / sx) (1 / sy) (1 / sz)) (partNormals p) | (p, n) <- zip parts counts ]
    uvs       = VS.concat [ if VS.null (partUvs p) then VS.replicate (2 * n) 0 else partUvs p | (p, n) <- zip parts counts ]
    indices   = VS.concat [ VS.map (+ fromIntegral first) (partIndices p) | (p, first) <- zip parts (scanl (+) 0 counts) ]
    numbers   = VS.concat [ VS.replicate (triangleCount p) k | (p, k) <- zip parts [0 ..] ] :: VS.Vector Int32
    axis k    = double2Float (case k of { 0 -> sx; 1 -> sy; _ -> sz })
    open      = VS.unsafeWith positions $ \p -> VS.unsafeWith normals $ \n -> VS.unsafeWith uvs $ \t -> VS.unsafeWith indices $ \i -> VS.unsafeWith numbers $ \m ->
      c_open p n t (fromIntegral (sum counts)) i m (fromIntegral (VS.length numbers))

perAxis :: (Int -> Float -> Float) -> VS.Vector Float -> VS.Vector Float
perAxis f = VS.imap (\i x -> f (i `rem` 3) x)

-- | Normals after the points were stretched: they lean the other way, and have the length 1 again.
leaning :: Vec3 -> VS.Vector Float -> VS.Vector Float
leaning (Vec3 a b c) table
  | a == b && b == c = table
  | otherwise        = VS.generate (VS.length table) $ \i ->
      let row  = i - i `rem` 3
          x    = a * double row
          y    = b * double (row + 1)
          z    = c * double (row + 2)
          long = sqrt (x * x + y * y + z * z)
      in if long > 0 then double2Float ((case i - row of { 0 -> x; 1 -> y; _ -> z }) / long) else table VS.! i
  where double i = float2Double (table VS.! i)

-- | What is left of the model now, as a mesh in the space of the high level.
taken :: Model -> Double -> Int32 -> IO (Maybe Mesh)
taken model grid turn = allocaArray 2 $ \sizes -> do
  ok     <- c_take handle (CDouble grid) turn sizes
  counts <- peekArray 2 sizes
  case (ok, map fromIntegral counts) of
    (0, [points, triangles]) | points > 0 && triangles > 0 -> do
      p <- VSM.new (3 * points)
      n <- VSM.new (3 * points)
      t <- VSM.new (2 * points)
      i <- VSM.new (3 * triangles)
      m <- VSM.new triangles
      done <- VSM.unsafeWith p $ \p' -> VSM.unsafeWith n $ \n' -> VSM.unsafeWith t $ \t' -> VSM.unsafeWith i $ \i' -> VSM.unsafeWith m $ \m' ->
        c_copy handle p' n' t' (fromIntegral points) i' m' (fromIntegral triangles)
      if done /= 0 then pure Nothing else
        Just <$> (cut <$> VS.unsafeFreeze p <*> VS.unsafeFreeze n <*> VS.unsafeFreeze t <*> VS.unsafeFreeze i <*> VS.unsafeFreeze m)
    _ -> pure Nothing
  where
    handle = modelHandle model
    mesh   = modelMesh model
    stretch@(Vec3 sx sy sz) = modelStretch model
    parts  = visibleParts mesh
    bounds = boxAround (map partPositions parts)
    -- The points of a part lie side by side, and so do its triangles.
    cut :: VS.Vector Float -> VS.Vector Float -> VS.Vector Float -> VS.Vector Word32 -> VS.Vector Int32 -> Mesh
    cut positions normals uvs indices numbers = mesh { meshParts =
      [ if many == 0 then without p else p
          { partPositions = back (VS.slice (3 * from) (3 * count) positions)
          , partNormals   = if VS.null (partNormals p) then VS.empty else leaning stretch (VS.slice (3 * from) (3 * count) normals)
          , partUvs       = if VS.null (partUvs p) then VS.empty else VS.slice (2 * from) (2 * count) uvs
          , partJoints    = VS.empty
          , partWeights   = VS.empty
          , partIndices   = VS.map (subtract (fromIntegral from)) mine }
      | (k, p) <- zip [0 ..] parts
      , let first = VS.length (VS.takeWhile (< k) numbers)
            many  = VS.length (VS.takeWhile (== k) (VS.drop first numbers))
            mine  = VS.slice (3 * first) (3 * many) indices
            from  = fromIntegral (VS.minimum mine)
            count = fromIntegral (VS.maximum mine) + 1 - from ] }
    -- No point leaves the box of the high level. So the box stays, and with it the place and the size of every object.
    back = perAxis (\k x -> inside k (if axis k == 1 then x else double2Float (float2Double x / axis k)))
    axis k = case k of { 0 -> sx; 1 -> sy; _ -> sz } :: Double
    inside k x = case bounds of
      Just (Box low high) -> min (double2Float (along k high)) (max (double2Float (along k low)) x)
      Nothing             -> x
    along k (Vec3 x y z) = case k of { 0 -> x; 1 -> y; _ -> z } :: Double

-- | Two halves of one part.
beside :: Part -> Part -> Part
beside a b = (without a)
  { partPositions = partPositions a <> partPositions b, partNormals = partNormals a <> partNormals b, partUvs = partUvs a <> partUvs b
  , partIndices   = partIndices a <> VS.map (+ fromIntegral (vertexCount a)) (partIndices b) }

-- | A part that has nothing left keeps its place among the others.
without :: Part -> Part
without p = p { partPositions = VS.empty, partNormals = VS.empty, partUvs = VS.empty, partJoints = VS.empty, partWeights = VS.empty, partIndices = VS.empty }

firstTriangle :: Part -> Part
firstTriangle p = (without p) { partPositions = corners 3 (partPositions p), partNormals = corners 3 (partNormals p), partUvs = corners 2 (partUvs p), partIndices = VS.fromList [0, 1, 2] }
  where corners n table | VS.null table = table
                        | otherwise     = VS.concat [ VS.slice (n * fromIntegral i) n table | i <- VS.toList (VS.take 3 (partIndices p)) ]

foreign import ccall safe "upload_levels_open"
  c_open :: Ptr Float -> Ptr Float -> Ptr Float -> Int32 -> Ptr Word32 -> Ptr Int32 -> Int32 -> IO (Ptr ())

foreign import ccall safe "upload_levels_drop"
  c_drop :: Ptr () -> CDouble -> IO Int32

foreign import ccall safe "upload_levels_work"
  c_work :: Ptr () -> Int32 -> CDouble -> Int32 -> IO Int32

foreign import ccall safe "upload_levels_take"
  c_take :: Ptr () -> CDouble -> Int32 -> Ptr Int32 -> IO Int32

foreign import ccall safe "upload_levels_copy"
  c_copy :: Ptr () -> Ptr Float -> Ptr Float -> Ptr Float -> Int32 -> Ptr Word32 -> Ptr Int32 -> Int32 -> IO Int32

foreign import ccall safe "upload_levels_close"
  c_close :: Ptr () -> IO ()
