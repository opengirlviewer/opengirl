{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | Fewer leaves for the lower levels of a tree, or of anything else that is mostly made of loose cards.
--
-- The engine takes corners away ("Viewer.Upload.Levels"). A card of two triangles has none to give: one triangle of it is half a leaf, and
-- then nothing can go any more. So here a card goes whole or stays whole, and those that stay grow until all of them together have the
-- surface of before. No corner goes further than the level may be wrong. This limit says how many have to stay. The model must not become
-- larger. So a card at its edge moves inwards when it grows, and grows less.
--
-- Which ones? All cards stand in a row, so that neighbours in the row are neighbours on the tree. The row is cut into pieces with the same
-- surface, and of each piece the largest card stays. So the crown gets no holes, the answer is the same every time, and small cards go
-- before large ones: from far away nobody sees them, and when they grow they give little. The next level chooses only among those that have
-- stayed, so nothing comes back while somebody walks away.
module Viewer.Upload.Leaves
  ( Leaves, leavesOf, leavesSum, withoutLeaves, fewerLeaves, leavesLeft
  ) where

import Data.Bits (testBit)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32)

import Viewer.Upload.Model
import Viewer.Upload.Shape

-- | The cards of a model, and which of them are still there. Each has a number.
data Leaves = Leaves
  { leafParts   :: ![Part]                                -- ^ the parts of the model that show something
  , leafWorld   :: !Vec3                                  -- ^ how long 1 of the mesh is where the object stands, in each direction
  , leafBox     :: !Box                                   -- ^ around all parts
  , leafPoints  :: !(VS.Vector Float)                     -- ^ the points of all parts together
  , leafCorners :: !(VS.Vector Word32)                    -- ^ and their triangles
  , leafCard    :: !(VU.Vector Int)                       -- ^ for each point the number of its card; -1 = it belongs to something else
  , leafFaces   :: !(VU.Vector (Int, Int))                -- ^ the triangles of all cards, each with the number of its card
  , leafSize    :: !(VU.Vector Int)                       -- ^ how many triangles each card has
  , leafLayers  :: !Int                                   -- ^ how many layers all cards have together: a front and a back are two
  , leafMiddle  :: !(VU.Vector (Double, Double, Double))
  , leafSides   :: !(VU.Vector ((Double, Double, Double), (Double, Double, Double)))
                                                          -- ^ how far it reaches from there, to the lowest and to the highest number in each direction
  , leafReach   :: !(VU.Vector Double)                    -- ^ from the middle to the farthest corner, in the world
  , leafOwn     :: !(VU.Vector Double)                    -- ^ the surface of each card in the file, in the world
  , leafStay    :: !(VU.Vector (Int, Double))             -- ^ the cards that are still there, in the order of the row, and the surface that each stands for
  , leafGrown   :: !(VU.Vector Double)                    -- ^ so far the farthest corner of each card has gone out from its middle, in the world
  }

-- | The cards among these parts: pieces of at most four triangles that touch nothing else, as 'looseCards' counts them. Points at the same
-- place count as one. So a leaf of two layers, its front and its back, is one card, whatever materials they have. The first argument says
-- how long 1 of the mesh is where the object stands.
leavesOf :: Vec3 -> [Part] -> Leaves
leavesOf world parts = found { leafOwn = own, leafStay = VU.map (\card -> (card, own VU.! card)) row }
  where
    found = Leaves
      { leafParts = parts, leafWorld = world, leafBox = box, leafPoints = points, leafCorners = corners, leafCard = cards
      , leafFaces = VU.filter ((>= 0) . snd) (VU.generate triangles (\t -> (t, cards VU.! cornerAt corners (3 * t))))
      , leafSize = faces, leafLayers = layers, leafMiddle = middles, leafSides = sides, leafReach = reach
      , leafOwn = VU.empty, leafStay = VU.empty, leafGrown = VU.replicate count 0 }
    own = surfaces found (\_ i -> rowAt points i)
    (points, corners) = joined parts
    triangles = VS.length corners `quot` 3
    box       = fromMaybe (Box (Vec3 0 0 0) (Vec3 0 0 0)) (boxAround (map partPositions parts))
    places    = samePlaces points
    firsts    = firstInPiece places corners
    -- The triangles of each piece, at the number of its first point.
    sizes     = VU.accumulate (+) (VU.replicate (VU.length firsts) 0) (VU.generate triangles (\t -> (firsts VU.! cornerAt corners (3 * t), 1))) :: VU.Vector Int
    isCard n  = n > 0 && n <= 4
    faces     = VU.filter isCard sizes
    count     = VU.length faces
    numbers   = VU.prescanl' (\k n -> if isCard n then k + 1 else k) 0 sizes :: VU.Vector Int
    cards     = VU.map (\first -> if isCard (sizes VU.! first) then numbers VU.! first else -1) firsts
    theirs    = VU.filter (\i -> cards VU.! i >= 0) (VU.enumFromN 0 (VU.length cards))
    -- A piece that lies open, flat or bent, has two triangles fewer than it has places. With a back on the same places it has twice as many.
    spots     = VU.accumulate (+) (VU.replicate count 0) (VU.map (\i -> (cards VU.! i, if places VU.! i == i then 1 else 0)) theirs) :: VU.Vector Int
    layers    = VU.sum (VU.zipWith (\n k -> max 1 (n `quot` max 1 (k - 2))) faces spots)
    middles   = VU.map (\(x, y, z, n) -> (x / n, y / n, z / n))
                  (VU.accumulate add (VU.replicate count (0, 0, 0, 0)) (VU.map (\i -> let Vec3 x y z = rowAt points i in (cards VU.! i, (x, y, z))) theirs))
    add (a, b, c, n) (x, y, z) = (a + x, b + y, c + z, n + 1)
    middleOf card = let (x, y, z) = middles VU.! card in Vec3 x y z
    fromMiddle i = zipVec (-) (rowAt points i) (middleOf (cards VU.! i))
    sides     = VU.accumulate wider (VU.replicate count ((0, 0, 0), (0, 0, 0))) (VU.map (\i -> let Vec3 x y z = fromMiddle i in (cards VU.! i, (x, y, z))) theirs)
    wider ((a, b, c), (d, e, f)) (x, y, z) = ((min a x, min b y, min c z), (max d x, max e y, max f z))
    -- Never 0, because something is divided by it.
    reach     = VU.accumulate max (VU.replicate count 1.0e-12)
                  (VU.map (\i -> (cards VU.! i, sqrt (square (zipVec (*) world (fromMiddle i))))) theirs)
    -- The row. Each direction is cut into 1,024 slices. The bits of the three numbers of a card take turns in its key, the highest ones first:
    -- so the keys lead through one half of the space before the other, through one half of that before the other, and so on (Morton 1966).
    -- Cards with the same key stay in the order of the file.
    row       = VU.fromList (concat (IM.elems (IM.fromListWith (++) [ (key card, [card]) | card <- [count - 1, count - 2 .. 0] ])))
    key card  =
      let Box low _    = box
          Vec3 x y z   = zipVec (*) world (zipVec (-) (middleOf card) low)
          bit way k    = fromEnum (testBit (truncate (way / slice) :: Int) k)
      in foldl' (\code k -> 8 * code + 4 * bit x k + 2 * bit y k + bit z k) 0 [9, 8 .. 0]
    slice     = let Vec3 a b c = zipVec (*) world (boxSides box) in max 1.0e-12 (maximum [a, b, c]) / 1023
{-# INLINABLE leavesOf #-}

-- | How many cards the model has, how many triangles they have together, and how many layers.
leavesSum :: Leaves -> (Int, Int, Int)
leavesSum leaves = (VU.length (leafSize leaves), VU.length (leafFaces leaves), leafLayers leaves)
{-# INLINABLE leavesSum #-}

-- | The parts of the model without their cards. One that was nothing but cards is empty and keeps its place.
withoutLeaves :: Leaves -> [Part]
withoutLeaves leaves = zipWith other (firstPoints leaves) (leafParts leaves)
  where other first p = cleanPart p { partIndices = keepTriangles (\i -> leafCard leaves VU.! (first + cornerAt (partIndices p) i) < 0) (partIndices p) }
{-# INLINABLE withoutLeaves #-}

-- | For each part the number of its first point among those of all parts.
firstPoints :: Leaves -> [Int]
firstPoints = scanl (+) 0 . map vertexCount . leafParts

-- | The surface of each card in the world when its points lie there.
surfaces :: Leaves -> (Int -> Int -> Vec3) -> VU.Vector Double
surfaces leaves place = VU.accumulate (+) (VU.replicate (VU.length (leafSize leaves)) 0) (VU.map face (leafFaces leaves))
  where
    face (t, card) =
      let corner c = place card (cornerAt (leafCorners leaves) (3 * t + c))
          start    = corner 0
          side c   = zipVec (*) (leafWorld leaves) (zipVec (-) (corner c) start)
      in (card, sqrt (square (cross (side 1) (side 2))) / 2)
{-# INLINE surfaces #-}

-- | How a card has to move so that it lies in the box of the model again when its farthest corner has gone so far out from its middle. If the
-- model became larger than it is in the file, people would load it from further away, and the object would get another size.
backInside :: Leaves -> Double -> Int -> Vec3
backInside leaves way card = zipVec (-) (outside (zipVec (-) low (reaches (Vec3 a b c)))) (outside (zipVec (-) (reaches (Vec3 d e f)) high))
  where
    ((a, b, c), (d, e, f)) = leafSides leaves VU.! card
    (x, y, z)    = leafMiddle leaves VU.! card
    reaches      = zipVec (\m r -> m + (1 + way / leafReach leaves VU.! card) * r) (Vec3 x y z)
    outside      = mapVec (max 0)
    Box low high = leafBox leaves
{-# INLINE backInside #-}

-- | Where a point of a card lies when the farthest corner of the card has gone so far out from its middle, all others in proportion, and then
-- the card has moved back into the model. One that is as large as the model itself is cut off at its sides.
grownTo :: Leaves -> VU.Vector Double -> Int -> Int -> Vec3
grownTo leaves ways card i = zipVec max low (zipVec min high (zipVec (+) (backInside leaves way card) grown))
  where
    way          = ways VU.! card
    (x, y, z)    = leafMiddle leaves VU.! card
    grown        = zipVec (\m p -> m + (1 + way / leafReach leaves VU.! card) * (p - m)) (Vec3 x y z) (rowAt (leafPoints leaves) i)
    Box low high = leafBox leaves
{-# INLINE grownTo #-}

-- | The next level: as few cards as can have the surface of before when no corner goes further out than this (in the world, and seen from its
-- place in the file). But never more than so many triangles: then the surface becomes smaller. One card stays in any case.
fewerLeaves :: Double -> Int -> Leaves -> Leaves
fewerLeaves limit most leaves = leaves { leafStay = VU.fromList left, leafGrown = VU.map (* part) farthest }
  where
    row    = leafStay leaves
    count  = VU.length row
    loads  = VU.map snd row
    before = VU.prescanl' (+) 0 loads
    whole  = VU.sum loads
    -- So far each card can grow. What moves a corner inwards adds to what its growing does. If the card grew up to the limit it would have to
    -- move by this much; if it grows less, it moves less in the same proportion at most. So both together stay within the limit.
    farthest = VU.generate (VU.length (leafSize leaves)) (\card ->
      let move = sqrt (square (zipVec (*) (leafWorld leaves) (backInside leaves limit card))) in limit * (limit / (limit + move)))
    -- And that much surface it has then, without what is cut off when it is larger than the model itself.
    room   = VU.imap (\card a -> let times = 1 + farthest VU.! card / leafReach leaves VU.! card in a * times * times * inside card times) (leafOwn leaves)
    inside card times =
      let ((a, b, c), (d, e, f)) = leafSides leaves VU.! card
          Vec3 p q r             = zipVec (\side long -> if times * long > side then side / (times * long) else 1) (boxSides (leafBox leaves)) (Vec3 (d - a) (e - b) (f - c))
      in p * q * r

    -- The row in so many pieces: of each piece its largest card, and the surface of all of it. A card that has more than a piece should have
    -- fills several of them, so there can be fewer.
    pieces :: Int -> [(Int, Double)]
    pieces many = from 0
      where
        from !j
          | j >= count = []
          | otherwise  = go (pieceOf j) (j + 1) (fst (row VU.! j)) (loads VU.! j)
        go :: Int -> Int -> Int -> Double -> [(Int, Double)]
        go !piece !j !best !load
          | j < count && pieceOf j == piece =
              let card = fst (row VU.! j) in go piece (j + 1) (if leafOwn leaves VU.! card > leafOwn leaves VU.! best then card else best) (load + loads VU.! j)
          | otherwise = (best, load) : from j
        pieceOf j = min (many - 1) (truncate ((before VU.! j + loads VU.! j / 2) / whole * fromIntegral many)) :: Int

    roomIn chosen      = sum [ room VU.! card | (card, _) <- chosen ]
    trianglesOf chosen = sum [ leafSize leaves VU.! card | (card, _) <- chosen ]

    -- The first number of pieces that is enough, or too much. With four times as many pieces as cards nearly every card has its own.
    left = let chosen = pieces found in if found > 1 && trianglesOf chosen > most then pieces (found - 1) else chosen
    found = search 0 (4 * count)
    search low high
      | high - low <= 1 = high
      | full (pieces middle) = search low middle
      | otherwise            = search middle high
      where middle = (low + high) `quot` 2
    full chosen = roomIn chosen >= whole || trianglesOf chosen > most

    -- All go the same part of their way, just as much as it takes. A card with the surface a that could grow by a share x of its size has
    -- a * (1 + part * x)^2 then, so all of them have flat + once * part + twice * part^2. What the sides of the model cut off is not in that, so
    -- the goal is made larger in the same proportion.
    total f = sum [ f (leafOwn leaves VU.! card) (farthest VU.! card / leafReach leaves VU.! card) | (card, _) <- left ]
    flat    = total (\a _ -> a)
    once    = total (\a x -> 2 * a * x)
    twice   = total (\a x -> a * x * x)
    goal    = (flat + once + twice) * min 1 (whole / roomIn left)
    part    = if twice > 0 then max 0 (min 1 ((sqrt (max 0 (once * once + 4 * twice * (goal - flat))) - once) / (2 * twice))) else 0
{-# INLINABLE fewerLeaves #-}

-- | The cards that are still there, as large as they are now, for each part of the model. Only their points have moved.
--
-- The points go to places that take fewer bytes, by half of this length at most (in the world), as the engine does it for what it makes
-- ('roundLevel' in mesh_simplify_seams.cpp). An asset has 65,536 places in each direction between the ends of a level, and numbers that end
-- in zeros are packed better. For the ends it takes everything else that is in this level. A card that is too thin for it stays exact.
leavesLeft :: Double -> [Part] -> Leaves -> [Part]
leavesLeft grid others leaves = zipWith part (firstPoints leaves) (leafParts leaves)
  where
    part first p = cleanPart p
      { partPositions = eachNumbered (\k old -> let i = first + k in if stays i then place (leafCard leaves VU.! i) i else old) (partPositions p)
      , partIndices   = keepTriangles (\c -> stays (first + cornerAt (partIndices p) c)) (partIndices p)
      , partJoints    = VS.empty
      , partWeights   = VS.empty }
    here    = VU.accumulate (\_ yes -> yes) (VU.replicate (VU.length (leafSize leaves)) False) (VU.map (\(card, _) -> (card, True)) (leafStay leaves))
    stays i = let card = leafCard leaves VU.! i in card >= 0 && here VU.! card
    exact   = grownTo leaves (leafGrown leaves)
    place card i = if thick VU.! card then onGrid (exact card i) else exact card i

    -- Does the card have the same surface there, up to a tenth?
    thick   = VU.zipWith (\a b -> abs (a - b) <= a / 10) (surfacesBy exact) (surfacesBy (\card i -> onGrid (exact card i)))
    surfacesBy at' = surfaces leaves (\card i -> if here VU.! card then at' card i else Vec3 0 0 0)

    theirs  = VU.filter stays (VU.enumFromN 0 (VU.length (leafCard leaves)))
    grown   = eachNumbered (\k _ -> let i = theirs VU.! k in exact (leafCard leaves VU.! i) i) (VS.replicate (3 * VU.length theirs) 0)
    ends    = fromMaybe (leafBox leaves) (boxAround (grown : map partPositions others))
    -- How far it is from one place to the next, in each direction: at least 64 places are left.
    step    = zipVec (\side one -> last (side / 65535 : takeWhile (<= grid / one) [ side / 65535 * 2 ^ k | k <- [1 .. 10 :: Int] ])) (boxSides ends) (leafWorld leaves)
    onGrid (Vec3 x y z) =
      let Box (Vec3 a b c) (Vec3 d e f) = ends
          Vec3 p q r                    = step
      in Vec3 (nearest p a d x) (nearest q b e y) (nearest r c f z)
    -- The two ends stay.
    nearest size low high x
      | size > 0 && x > low && x < high = min high (low + size * fromIntegral (round ((x - low) / size) :: Int))
      | otherwise                       = x
{-# INLINABLE leavesLeft #-}
