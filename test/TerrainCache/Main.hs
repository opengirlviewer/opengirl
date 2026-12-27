-- | terrain-cache: Viewer.TerrainCache unit tests (lane-GLASS 2026-11-08, TERRAIN STEP 2, Envy [9583df] R2).
--
-- Store / restore / evict / overwrite on the LRU; restoreCells over a real 257x257 buffer (fresh patch cells
-- win, everything else and the shared edge come from the cache, a wrong-length vector writes nothing); and a
-- QuickCheck op-sequence prop against an MRU list model. NEG control: the same prop against a model whose hits
-- do NOT refresh recency must FAIL, so the prop can tell the two apart. Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM_)
import Data.IORef
import qualified Data.IntSet as IntSet
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.TerrainCache

-- | A heightfield whose every cell is @x@.
flat :: Float -> VS.Vector Float
flat x = VS.replicate heightfieldLen x

-- | A distinct heightfield per handle, so a mixed-up restore shows.
field :: Word64 -> VS.Vector Float
field h = VS.generate heightfieldLen (\i -> fromIntegral h * 1000 + fromIntegral (i `mod` 997))

-- | Store each (handle, heightfield) in order; the evictions, in order.
storeAll :: [(Word64, VS.Vector Float)] -> TerrainCache -> (TerrainCache, [Maybe Word64])
storeAll kvs c0 = foldl step (c0, []) kvs
  where step (c, evs) (h, v) = let (c', ev) = cacheStore h v c in (c', evs ++ [ev])

restored :: Word64 -> TerrainCache -> Maybe (VS.Vector Float)
restored h = fst . cacheRestore h

-- | restoreCells over a 257x257 buffer that starts as @start@: (cells written, the buffer after).
withBuffer :: VS.Vector Float -> IntSet.IntSet -> VS.Vector Float -> IO (Int, VS.Vector Float)
withBuffer start covered cached =
  allocaArray heightfieldLen $ \p -> do
    pokeArray p (VS.toList start)
    n <- restoreCells covered cached p
    after <- peekArray heightfieldLen p
    pure (n, VS.fromList after)

cellAt :: VS.Vector Float -> Int -> Int -> Float
cellAt v y x = v VS.! (y * 257 + x)

-- | QuickCheck ops over 6 handles (more than the 4 kept, so evictions happen).
data Op = Store Word64 Float | Restore Word64
  deriving Show

genOp :: Gen Op
genOp = frequency
  [ (3, Store <$> (fromIntegral <$> choose (1 :: Int, 6)) <*> (fromIntegral <$> choose (0 :: Int, 100)))
  , (2, Restore <$> (fromIntegral <$> choose (1 :: Int, 6))) ]

-- | Every op agrees with a list model (most recent first, capacity 4): the restore result, the evicted handle
-- and the recency order. @refreshOnHit = False@ is the NEG model: a hit leaves the order alone.
propModel :: Bool -> [Op] -> Bool
propModel refreshOnHit = go (emptyTerrainCache terrainCacheRegions) []
  where
    go _ _ [] = True
    go c m (op : rest) = case op of
      Store h x ->
        let (c', ev)  = cacheStore h (VS.singleton x) c
            (m', evM) = mStore h x m
        in ev == evM && cacheHandles c' == map fst m' && go c' m' rest
      Restore h ->
        let (r, c')  = cacheRestore h c
            (rM, m') = mRestore h m
        in fmap VS.head r == rM && cacheHandles c' == map fst m' && go c' m' rest
    mStore h x m =
      let m1 = (h, x) : filter ((/= h) . fst) m
      in if length m1 > terrainCacheRegions then (init m1, Just (fst (last m1))) else (m1, Nothing)
    mRestore h m = case lookup h m of
      Nothing -> (Nothing, m)
      Just x  -> (Just x, if refreshOnHit then (h, x) : filter ((/= h) . fst) m else m)

-- [SL-GROUND] What the engine gets, in order, for a row of messages from the program's start on.
type GroundRule = GroundNews Char -> GroundKnown Char -> (GroundKnown Char, Maybe (Char, Word64))

groundSent :: GroundRule -> [GroundNews Char] -> [(Char, Word64)]
groundSent rule = go groundUnknown
  where
    go _ [] = []
    go k (n : ns) = let (k', out) = rule n k in maybe id (:) out (go k' ns)

-- The rule before 2026-12-24: a place is taken once per clear. It must be told apart (NEG).
groundOldRule :: GroundRule
groundOldRule (GroundPlace _) k@(GroundKnown _ h) | h /= 0 = (k, Nothing)
groundOldRule n k = groundStep n k

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  results <- newIORef []
  let record name ok = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
        modifyIORef' results (ok :)
      oneField = heightfieldLen * 4
      c0 = emptyTerrainCache terrainCacheRegions

  -- Empty.
  record "empty: 0 regions, 0 bytes, every restore misses"
    (cacheSize c0 == 0 && cacheBytes c0 == 0 && restored 1 c0 == Nothing)

  -- Store / restore.
  let (c1, ev1) = cacheStore 1 (field 1) c0
  record "store: 1 region, 264196 bytes, no eviction"
    (cacheSize c1 == 1 && cacheBytes c1 == oneField && oneField == 264196 && ev1 == Nothing)
  record "restore: the stored heightfield comes back; another handle misses"
    (restored 1 c1 == Just (field 1) && restored 2 c1 == Nothing)

  -- Overwrite.
  let (c2, evs2) = storeAll [(1, field 1), (1, flat 5)] c0
  record "overwrite: same handle twice = 1 region holding the newer heightfield"
    (cacheSize c2 == 1 && restored 1 c2 == Just (flat 5) && evs2 == [Nothing, Nothing])

  -- Evict: 5 distinct regions, the oldest goes (prereg bar 5).
  let (c3, evs3) = storeAll [ (h, field h) | h <- [1 .. 5] ] c0
  record "evict: 5 regions -> region 1 (oldest) evicted at the 5th store, 4 kept"
    (evs3 == [Nothing, Nothing, Nothing, Nothing, Just 1] && cacheSize c3 == 4
     && cacheHandles c3 == [5, 4, 3, 2] && restored 1 c3 == Nothing)
  record "evict: the 4 kept regions restore their own heightfields"
    (and [ restored h c3 == Just (field h) | h <- [2 .. 5] ])
  record "bounded: 4 regions = 1056784 bytes"
    (cacheBytes c3 == 4 * oneField && 4 * oneField == 1056784)

  -- A hit refreshes recency: A B C D, return to A, then E evicts B (not A).
  let (c4a, _) = storeAll [ (h, field h) | h <- [1 .. 4] ] c0
      (_, c4b) = cacheRestore 1 c4a
      (c4, ev4) = cacheStore 5 (field 5) c4b
  record "LRU: a restore refreshes; the next new region evicts the least recent (2)"
    (ev4 == Just 2 && cacheHandles c4 == [5, 1, 4, 3] && restored 1 c4 == Just (field 1))

  -- An overwrite refreshes too (the 256 latch on a return re-stores the region).
  let (c5a, _) = storeAll [ (h, field h) | h <- [1 .. 4] ] c0
      (c5, evs5) = storeAll [(1, flat 9), (5, field 5)] c5a
  record "LRU: an overwrite refreshes; region 2 is evicted, region 1 holds the new data"
    (evs5 == [Nothing, Just 2] && restored 1 c5 == Just (flat 9))

  -- Bounded over a long leg.
  let sizes = scanl (\c h -> fst (cacheStore h (field h) c)) c0 [1 .. 10]
      c6 = last sizes
  record "bounded: 10 distinct regions, never more than 4 held, the 4 newest kept"
    (all ((<= 4) . cacheSize) sizes && cacheHandles c6 == [10, 9, 8, 7] && cacheBytes c6 == 4 * oneField)

  -- Capacity floor.
  let (c7, evs7) = storeAll [(1, flat 1), (2, flat 2)] (emptyTerrainCache 0)
  record "capacity 0 is floored to 1"
    (cacheSize c7 == 1 && evs7 == [Nothing, Just 1] && restored 2 c7 == Just (flat 2))

  -- restoreCells: fresh wins. Covered patches: key 1 (patchY 0, patchX 1 = rows 0-15, cols 16-31; the
  -- asymmetric one, so a transposed key shows), 17 (rows/cols 16-31) and 255 (rows/cols 240-255).
  let cov = IntSet.fromList [1, 17, 255]
  (n8, b8) <- withBuffer (flat 7) cov (flat 3)
  record "restoreCells: cells written = 66049 - 3 fresh patches x 256 - the 33 border cells of the corner patch"
    (n8 == heightfieldLen - 3 * 256 - 33)
  record "restoreCells: exactly the 3 fresh patches and the corner patch's border keep their LAND values"
    (VS.length (VS.filter (== 7) b8) == 3 * 256 + 33 && VS.length (VS.filter (== 3) b8) == heightfieldLen - 3 * 256 - 33)
  record "restoreCells: patch key = patchY * 16 + patchX (row 0 col 16 fresh, row 16 col 0 cached)"
    (cellAt b8 0 16 == 7 && cellAt b8 15 31 == 7 && cellAt b8 16 0 == 3 && cellAt b8 0 0 == 3
     && cellAt b8 0 15 == 3 && cellAt b8 0 32 == 3)
  record "restoreCells: patches 17 and 255 fresh, their neighbours cached"
    (cellAt b8 16 16 == 7 && cellAt b8 31 31 == 7 && cellAt b8 32 32 == 3
     && cellAt b8 240 240 == 7 && cellAt b8 255 255 == 7 && cellAt b8 239 255 == 3)
  record "restoreCells: the shared edge (row 256, col 256) comes from the cache, but beside a fresh patch"
    (all (\i -> let v = if i >= 240 then 7 else 3 in cellAt b8 256 i == v && cellAt b8 i 256 == v) [0 .. 256])

  (n9, b9) <- withBuffer (flat 7) IntSet.empty (field 4)
  record "restoreCells: no fresh patch = the whole cached heightfield, cell for cell"
    (n9 == heightfieldLen && b9 == field 4)

  (n10, b10) <- withBuffer (flat 7) IntSet.empty (VS.replicate 100 1)
  record "restoreCells: a wrong-length cached vector writes nothing"
    (n10 == 0 && b10 == flat 7)

  (n11, b11) <- withBuffer (flat 7) (IntSet.fromList [0 .. 255]) (flat 3)
  record "restoreCells: all 256 patches fresh = nothing comes from the cache"
    (n11 == 0 && b11 == flat 7)

  -- [SL-GROUND] The ground pictures: settings 'a' / 'b' / 'c', places 1 / 2 (the region handles).
  let login = [GroundSettings 'a', GroundPlace 1]
      liveTp = login ++ [GroundCleared, GroundSettings 'b', GroundPlace 2]
      replayTp = login ++ [GroundSettings 'b', GroundPlace 2, GroundCleared]
  record "ground: settings and place in either order go out once, together"
    (groundSent groundStep login == [('a', 1)] && groundSent groundStep (reverse login) == [('a', 1)])
  record "ground: a live teleport (clear first) never sends one region's settings with the other's place"
    (groundSent groundStep liveTp == [('a', 1), ('b', 2)])
  record "ground: a replayed teleport (arrival ahead of the clear) ends on the new region's settings and place"
    (last (groundSent groundStep replayTp) == ('b', 2))
  record "ground NEG: a place taken once per clear ends on the old region's place there (must be told apart)"
    (last (groundSent groundOldRule replayTp) == ('b', 1))
  record "ground: the same place again sends nothing; changed settings go out at once; place 0 is ignored"
    (groundSent groundStep (login ++ [GroundPlace 1, GroundPlace 0, GroundSettings 'c']) == [('a', 1), ('c', 1)])

  -- QuickCheck against the model, with its NEG control.
  let qargs = stdArgs { maxSuccess = 2000, chatty = False }
      genOps = resize 60 (listOf genOp)
  rPos <- quickCheckWithResult qargs (forAll genOps (propModel True))
  record "QC POS: 2000 op sequences agree with the MRU model (restore, eviction, order)" (isSuccess rPos)
  rNeg <- quickCheckWithResult qargs (forAll genOps (propModel False))
  record "QC NEG: a model whose hits do not refresh recency is told apart (must fail)" (not (isSuccess rNeg))

  -- The border: the 257th row and column repeat the last ones of the region's own ground.
  let height x y = fromIntegral (y * 300 + x) :: Float
      patches n = [(px, py) | py <- [0 .. 256 `div` n - 1], px <- [0 .. 256 `div` n - 1]]
      ground :: (Ptr Float -> Int -> Int -> Int -> IO ()) -> Int -> [(Int, Int)] -> IO (VS.Vector Float)
      ground border n order = allocaArray heightfieldLen $ \p -> do
        pokeArray p (replicate heightfieldLen 20)
        forM_ order $ \(px, py) -> do
          forM_ [(x, y) | y <- [py * n .. py * n + n - 1], x <- [px * n .. px * n + n - 1]] $ \(x, y) ->
            pokeElemOff p (y * 257 + x) (height x y)
          border p n (px * n) (py * n)
        VS.fromList <$> peekArray heightfieldLen p
      want = VS.generate heightfieldLen (\i -> let (y, x) = i `divMod` 257 in height (min 255 x) (min 255 y))
  grounds <- sequence [ground borderCells n o | n <- [16, 32], o <- [patches n, reverse (patches n)]]
  record "border: the last row and column repeat the region's own last ones (patches of 16 and 32, both orders)" (all (== want) grounds)
  bare <- ground (\_ _ _ _ -> pure ()) 16 (patches 16)
  record "border NEG: without it the border stays at the base height (must be told apart)" (bare /= want && bare VS.! 256 == 20)

  back <- allocaArray heightfieldLen $ \p -> do      -- a region seen before, its ground changed in the meantime
    pokeArray p (replicate heightfieldLen 20)
    forM_ [(x, y) | y <- [48 .. 63], x <- [240 .. 255]] $ \(x, y) -> pokeElemOff p (y * 257 + x) 7
    borderCells p 16 240 48
    _ <- restoreCells (IntSet.singleton (3 * 16 + 15)) (flat 3) p
    VS.fromList <$> peekArray heightfieldLen p
  record "border: beside a fresh patch it keeps the fresh heights through a restore with other ones"
    (and [cellAt back y 256 == (if y >= 48 && y <= 63 then 7 else 3) | y <- [0 .. 256]])

  oks <- readIORef results
  let nFail = length (filter not oks)
  putStrLn ("terrain-cache: " ++ show (length oks - nFail) ++ "/" ++ show (length oks) ++ " PASS")
  if nFail == 0 then exitSuccess else exitFailure
