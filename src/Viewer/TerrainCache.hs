{-# LANGUAGE BangPatterns #-}
-- | Per-region terrain heightfield cache: a small LRU keyed by region handle (lane-GLASS 2026-11-08, TERRAIN
-- STEP 2; design Envy [9583df] + R1, TERRAIN_STEP2_PREREG_2026-11-08.md).
--
-- WHY: a return to a region the agent left shortly before can get NO LAND patches from the sim for the whole
-- visit (a test account's JB return: LAND packets 26/47/0/32 over JB -> AV -> JB -> BMB; Yeuph's FSI return: LAND=0
-- for ~7 min). The TP-clear flat placeholder then stays on the GPU under the water. The region's ground did
-- not change, and we held its full heightfield from the earlier visit. This module keeps it: stored only from
-- a 256/256 fill (never a partial one), restored when the region is entered again, and fresh LAND patches
-- still overwrite it cell for cell.
--
-- Pure apart from 'restoreCells' (a poke loop over the caller's buffer): no IORef, no FFI, so the store /
-- restore / evict / overwrite rules are unit-tested on their own (test-suite terrain-cache). "Viewer.Terrain"
-- owns the IORef and the region buffer.
module Viewer.TerrainCache
  ( TerrainCache
  , terrainCacheRegions
  , heightfieldLen
  , emptyTerrainCache
  , cacheStore
  , cacheRestore
  , cacheSize
  , cacheHandles
  , cacheBytes
  , restoreCells
  ) where

import qualified Data.IntSet as IntSet
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(..), comparing)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff, sizeOf)

-- | Regions kept: 4 x 257x257 floats = about 1 MB, bounded.
terrainCacheRegions :: Int
terrainCacheRegions = 4

-- | Grid edge, as "Viewer.Terrain" lays a region out: 256 cells + the edge shared with the neighbour.
gridEdge :: Int
gridEdge = 257

-- | Cells per patch edge and patches per region edge, matching "Viewer.Terrain"'s patch-set key
-- (@patchY * 16 + patchX@, one key per 16x16 block of cells).
cellsPerPatch, patchesPerEdge :: Int
cellsPerPatch = 16
patchesPerEdge = 16

-- | Floats in one region heightfield (257 * 257).
heightfieldLen :: Int
heightfieldLen = gridEdge * gridEdge

-- | Capacity, use clock (bumped on every store and every hit), and region handle -> (last use, heightfield).
data TerrainCache = TerrainCache !Int !Int !(Map.Map Word64 (Int, VS.Vector Float))

-- | An empty cache holding at most @cap@ regions (at least 1).
emptyTerrainCache :: Int -> TerrainCache
emptyTerrainCache cap = TerrainCache (max 1 cap) 0 Map.empty

-- | Store (or overwrite) a region's heightfield as the most recently used. If the cache then holds more than
-- its capacity, the least recently used OTHER region is evicted and returned.
cacheStore :: Word64 -> VS.Vector Float -> TerrainCache -> (TerrainCache, Maybe Word64)
cacheStore h v (TerrainCache cap clk m) =
  let !clk' = clk + 1
      !m1   = Map.insert h (clk', v) m
  in case leastRecentOther h m1 of
       Just victim | Map.size m1 > cap -> (TerrainCache cap clk' (Map.delete victim m1), Just victim)
       _                               -> (TerrainCache cap clk' m1, Nothing)

-- | The least recently used handle other than @h@.
leastRecentOther :: Word64 -> Map.Map Word64 (Int, a) -> Maybe Word64
leastRecentOther h m = case Map.toList (Map.delete h m) of
  []       -> Nothing
  (e : es) -> Just (fst (foldr older e es))
  where older a b = if fst (snd a) <= fst (snd b) then a else b

-- | Look a region up. A hit is in use again, so it becomes the most recently used.
cacheRestore :: Word64 -> TerrainCache -> (Maybe (VS.Vector Float), TerrainCache)
cacheRestore h c@(TerrainCache cap clk m) =
  case Map.lookup h m of
    Nothing     -> (Nothing, c)
    Just (_, v) -> let !clk' = clk + 1
                   in (Just v, TerrainCache cap clk' (Map.insert h (clk', v) m))

-- | Regions held.
cacheSize :: TerrainCache -> Int
cacheSize (TerrainCache _ _ m) = Map.size m

-- | Cached handles, most recently used first.
cacheHandles :: TerrainCache -> [Word64]
cacheHandles (TerrainCache _ _ m) = map fst (sortBy (comparing (Down . fst . snd)) (Map.toList m))

-- | Bytes held by the cached heightfields.
cacheBytes :: TerrainCache -> Int
cacheBytes (TerrainCache _ _ m) =
  sum [ VS.length v * sizeOf (undefined :: Float) | (_, v) <- Map.elems m ]

-- | Copy a cached heightfield into a region buffer for every cell that no fresh LAND patch has written: fresh
-- wins, cell for cell. @covered@ is "Viewer.Terrain"'s patch set. Row and column 256 are the shared edge, which
-- patches never write, so they always come from the cache. A cached vector of the wrong length writes nothing.
-- Returns the number of cells written.
restoreCells :: IntSet.IntSet -> VS.Vector Float -> Ptr Float -> IO Int
restoreCells covered cached buf
  | VS.length cached /= heightfieldLen = pure 0
  | otherwise = go 0 0 0
  where
    area = gridEdge - 1
    fresh y x = y < area && x < area
             && IntSet.member ((y `div` cellsPerPatch) * patchesPerEdge + (x `div` cellsPerPatch)) covered
    go !y !x !n
      | y >= gridEdge = pure n
      | x >= gridEdge = go (y + 1) 0 n
      | fresh y x     = go y (x + 1) n
      | otherwise     = do
          let !i = y * gridEdge + x
          pokeElemOff buf i (VS.unsafeIndex cached i)
          go y (x + 1) (n + 1)
