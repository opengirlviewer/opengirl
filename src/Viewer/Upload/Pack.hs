{-# LANGUAGE BangPatterns #-}
-- | Numbers the way a mesh asset stores them: 16 bits each, lowest byte first (llmodel.cpp:935-1073 of the Second Life
-- Viewer).
--
-- We round to the nearest number. Linden's own writer cuts the rest off; no reader can tell the difference, but what we
-- write comes back twice as exact.
module Viewer.Upload.Pack
  ( Reach(..), reachOf, readBack
  , packColumns, packDirections, packCorners, packTies
  ) where

import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BI
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word16, Word32, Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import GHC.Float (double2Int, float2Double, float2Int)

import Viewer.Upload.Asset (faintest)
import Viewer.Upload.Model (Vec3(..))
import Viewer.Upload.Shape (at, columnReach, cornerAt)

-- | The smallest and the largest number of each column of a table. A stored number says where between the two it lies.
data Reach = Reach { reachLow, reachHigh :: !(VU.Vector Float) }
  deriving (Show, Eq)

-- | Over some tables with so many numbers in a row.
reachOf :: Int -> [VS.Vector Float] -> Reach
reachOf width tables = Reach (VU.fromList (map fst columns')) (VU.fromList (map snd columns'))
  where columns' = map (columnReach width tables) [0 .. width - 1]
{-# INLINABLE reachOf #-}

-- | Column number c: its smallest number, and how far it reaches from there.
column :: Reach -> Int -> (Float, Float)
column (Reach lows highs) c = (low, fromMaybe 0 (highs VU.!? c) - low)
  where low = fromMaybe 0 (lows VU.!? c)
{-# INLINE column #-}

-- | 0 to 65535. What is no number at all becomes 0.
nearest :: Float -> Int
nearest x = max 0 (min 65535 (float2Int (x + 0.5)))
{-# INLINE nearest #-}

-- | Where in its column a number lies. In a column that reaches nowhere (a flat shape) everything lies at 0.
share :: (Float, Float) -> Float -> Int
share (low, range) x = if range > 0 then nearest ((x - low) / range * 65535) else 0
{-# INLINE share #-}

-- | Row number k of a table of points the way a reader will see it.
readBack :: Reach -> VS.Vector Float -> Int -> Vec3
readBack reach table k = Vec3 (seen 0) (seen 1) (seen 2)
  where seen c = let col@(low, range) = column reach c
                 in float2Double (fromIntegral (share col (table `at` (3 * k + c))) / 65535 * range + low)
{-# INLINABLE readBack #-}

-- ------------------------------------------------------------------------------------------------ writing

-- | So many steps, numbered from 0.
steps :: Int -> (Int -> IO ()) -> IO ()
steps n act = go 0
  where go !i | i >= n    = pure ()
              | otherwise = act i >> go (i + 1)
{-# INLINE steps #-}

-- | 16 bits at a byte offset.
putShort :: Ptr Word8 -> Int -> Int -> IO ()
putShort p to x = pokeByteOff p to (fromIntegral x :: Word8) >> pokeByteOff p (to + 1) (fromIntegral (x `shiftR` 8) :: Word8)
{-# INLINE putShort #-}

-- | Points or UVs, each number as its place in its column.
packColumns :: Reach -> VS.Vector Float -> BS.ByteString
packColumns reach table = BI.unsafeCreate (2 * n) $ \p -> steps n $ \i ->
  putShort p (2 * i) (share (column reach (i `rem` width)) (table `at` i))
  where
    n     = VS.length table
    width = max 1 (VU.length (reachLow reach))
{-# INLINABLE packColumns #-}

-- | Directions: every number between -1 and 1.
packDirections :: VS.Vector Float -> BS.ByteString
packDirections table = BI.unsafeCreate (2 * n) $ \p -> steps n $ \i ->
  putShort p (2 * i) (nearest ((table `at` i + 1) * 0.5 * 65535))
  where n = VS.length table
{-# INLINABLE packDirections #-}

-- | Triangles: the numbers of their points.
packCorners :: VS.Vector Word32 -> BS.ByteString
packCorners corners = BI.unsafeCreate (2 * n) $ \p -> steps n $ \i -> putShort p (2 * i) (cornerAt corners i)
  where n = VS.length corners
{-# INLINABLE packCorners #-}

-- | Four joints of one point with their weights, strongest first. Weight 0 = no joint.
data Four = Four !Int !Float !Int !Float !Int !Float !Int !Float

fourAt :: VS.Vector Word16 -> VS.Vector Float -> Int -> Four
fourAt joints weights i = inOrder (Four (joint 0) (weight 0) (joint 1) (weight 1) (joint 2) (weight 2) (joint 3) (weight 3))
  where
    joint k  = maybe 0 fromIntegral (joints VS.!? (4 * i + k))
    weight k = let w = weights `at` (4 * i + k) in if w > 0 then w else 0

-- | Neighbours change places until every one is at least as strong as the next.
inOrder :: Four -> Four
inOrder all4@(Four a u b v c w d x)
  | u < v     = inOrder (Four b v a u c w d x)
  | v < w     = inOrder (Four a u c w b v d x)
  | w < x     = inOrder (Four a u b v d x c w)
  | otherwise = all4

-- | For each point its joints: number and weight, strongest first, and an end mark when there are fewer than four.
packTies :: VS.Vector Word16 -> VS.Vector Float -> BS.ByteString
packTies joints weights = BI.unsafeCreateUptoN (12 * n) (\p -> go p 0 0)
  where
    n = min (VS.length joints) (VS.length weights) `quot` 4
    go :: Ptr Word8 -> Int -> Int -> IO Int
    go !p !i !to
      | i >= n    = pure to
      | otherwise = putFour p to (fourAt joints weights i) >>= go p (i + 1)
{-# INLINABLE packTies #-}

-- | One point; the answer is where the next one starts. Joints that are too faint are left out ('faintest'). The weights
-- of the others add up to exactly 65535, and none is further than 1 from the true one: all are rounded down, and what
-- is missing goes to the strongest, one each.
putFour :: Ptr Word8 -> Int -> Four -> IO Int
putFour p to (Four a u b v c w d x) = do
  to2 <- tie to (if u > 0 then a else 0) (whole u' + (if left > 0 then 1 else left))
  to3 <- tie to2 b (second + fromEnum (left > 1))
  to4 <- tie to3 c (third + fromEnum (left > 2))
  end <- tie to4 d fourth
  if fourth > 0 then pure end else end + 1 <$ pokeByteOff p end (0xFF :: Word8)
  where
    -- A point always follows something: joint 0 if all its weights are 0.
    u'       = if u > 0 then float2Double u else 1
    kept y   = if nearest (y * 65535) >= faintest then float2Double y else 0
    total    = u' + kept v + kept w + kept x
    whole y  = double2Int (y / total * 65535)
    weaker y = if kept y > 0 then max faintest (whole (kept y)) else 0
    (second, third, fourth) = (weaker v, weaker w, weaker x)
    left     = 65535 - whole u' - second - third - fourth
    tie at' joint n
      | n <= 0    = pure at'
      | otherwise = pokeByteOff p at' (fromIntegral joint :: Word8) >> putShort p (at' + 1) n >> pure (at' + 3)
