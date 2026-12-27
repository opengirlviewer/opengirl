{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | The number tables of a glTF file ("accessors"): which bytes they are, checked once against the end of their buffer,
-- then read. A table that fails a check cannot be opened, so nothing is ever allocated for it.
module Viewer.Upload.Accessor
  ( Tables(..), Table, tableCount, Size(..), openTable, statedCount, isSparse, viewBytes
  , Rows, readFloats, readWholes, Cells, floatCells, wholeCells
  ) where

import Control.Monad (forM_, guard, join)
import Data.Aeson (Object, Value)
import Data.Aeson.Key (Key)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import Data.Int (Int16, Int8)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)

import Viewer.Upload.SafeJson

-- | Where the tables of one file live. A buffer that could not be had is Nothing.
data Tables = Tables
  { allAccessors :: V.Vector Value
  , allViews     :: V.Vector Value
  , allBuffers   :: V.Vector (Maybe BS.ByteString)
  }

-- | How many elements; how many numbers in each (3 for a position); how they are stored; whether whole numbers stand for
-- 0..1 or -1..1; where they lie (Nothing = all zeros); and elements that have other values.
data Table = Table !Int !Int !Cell !Bool !(Maybe Run) !(Maybe Edits)

tableCount :: Table -> Int
tableCount (Table n _ _ _ _ _) = n
{-# INLINE tableCount #-}

-- | How one number is stored.
data Cell = I8 | U8 | I16 | U16 | U32 | F32
  deriving (Eq)

-- | The bytes of one buffer view, where the first element starts in them, and how far it is to the next one.
data Run = Run !BS.ByteString !Int !Int

-- | "Sparse" tables: so many elements, given by number, have other values.
data Edits = Edits !Int !Cell !Run !Run

cellBytes :: Cell -> Int
cellBytes c = case c of
  I8  -> 1
  U8  -> 1
  I16 -> 2
  U16 -> 2
  U32 -> 4
  F32 -> 4
{-# INLINE cellBytes #-}

cellOf :: Int -> Maybe Cell
cellOf n = lookup n [(5120, I8), (5121, U8), (5122, I16), (5123, U16), (5125, U32), (5126, F32)]

-- | How many elements a table says it has, before anything else about it is known to be true.
statedCount :: Tables -> Int -> Int
statedCount t i = maybe 0 id (allAccessors t V.!? i >>= asObject >>= need asIndex "count")
{-# INLINABLE statedCount #-}

-- | Has this table other values for some of its rows?
isSparse :: Tables -> Int -> Bool
isSparse t i = case field Just "sparse" <$> (allAccessors t V.!? i >>= asObject) of
  Just (Found _) -> True
  _              -> False
{-# INLINABLE isSparse #-}

need :: (Value -> Maybe a) -> Key -> Object -> Maybe a
need as key o = case field as key o of
  Found x -> Just x
  _       -> Nothing

-- | How many elements a table has to have.
data Size
  = AnySize
  | Exactly !Int
  | First !Int     -- ^ at least so many, and only those are read

-- | Open a table whose elements have one of these shapes, for example @[("VEC3", 3)]@. Its size is checked before the rows
-- of a sparse table are looked through one by one, because ten thousand parts can name the same table.
openTable :: Tables -> [(Value, Int)] -> Size -> Int -> Maybe Table
openTable t shapes size i = do
  o     <- asObject =<< allAccessors t V.!? i
  width <- (`lookup` shapes) =<< need Just "type" o
  cell  <- cellOf =<< need asIndex "componentType" o
  count <- need asIndex "count" o
  used  <- case size of
    AnySize                -> Just count
    Exactly n | count == n -> Just n
    First n   | count >= n -> Just n
    _                      -> Nothing
  unit  <- orElse False (field asBool "normalized" o)
  from  <- orElse 0 (field asIndex "byteOffset" o)
  run   <- case field asIndex "bufferView" o of
    Absent     -> Just Nothing
    Broken     -> Nothing
    Found view -> Just <$> openRun t view from count (width * cellBytes cell)
  edits <- case field asObject "sparse" o of
    Absent  -> Just Nothing
    Broken  -> Nothing
    Found s -> Just <$> openEdits t s used (width * cellBytes cell)
  Just (Table used width cell unit run edits)
{-# INLINABLE openTable #-}

-- | @openRun tables view offset count bytesPerElement@. Every number here is below 2^32, so no sum can wrap.
openRun :: Tables -> Int -> Int -> Int -> Int -> Maybe Run
openRun t view from count bytes = do
  o      <- asObject =<< allViews t V.!? view
  buffer <- join . (allBuffers t V.!?) =<< need asIndex "buffer" o
  start  <- orElse 0 (field asIndex "byteOffset" o)
  len    <- need asIndex "byteLength" o
  stated <- orElse 0 (field asIndex "byteStride" o)
  let stride = if stated == 0 then bytes else stated
  guard (stride >= bytes && (stated <= 252))
  guard (start + len <= BS.length buffer)
  guard (count == 0 || from + (count - 1) * stride + bytes <= len)
  Just (Run (BS.take len (BS.drop start buffer)) from stride)

-- | @openEdits tables sparse count bytesPerElement@. Never more of them than elements.
openEdits :: Tables -> Object -> Int -> Int -> Maybe Edits
openEdits t s count bytes = do
  n         <- need asIndex "count" s
  places    <- need asObject "indices" s
  values    <- need asObject "values" s
  cell      <- cellOf =<< need asIndex "componentType" places
  placeRun  <- open places n (cellBytes cell)
  valueRun  <- open values n bytes
  guard (n <= count && isWhole cell)     -- before the look at each of them
  guard (all (\k -> wholeAt cell placeRun k < count) [0 .. n - 1])
  Just (Edits n cell placeRun valueRun)
  where
    open o n size = do
      view <- need asIndex "bufferView" o
      from <- orElse 0 (field asIndex "byteOffset" o)
      openRun t view from n size

-- | All bytes of one buffer view (a picture inside the file).
viewBytes :: Tables -> Int -> Maybe BS.ByteString
viewBytes t view = do
  len <- need asIndex "byteLength" =<< asObject =<< allViews t V.!? view
  Run bytes _ _ <- openRun t view 0 len 1
  Just bytes
{-# INLINABLE viewBytes #-}

isWhole :: Cell -> Bool
isWhole c = c `elem` [U8, U16, U32]

-- | Which elements to read, and in which order; all of them must be in the table. Nothing = the whole table as it is.
type Rows = Maybe (VS.Vector Word32)

-- | The numbers of a table, element after element.
readFloats :: Rows -> Table -> VS.Vector Float
readFloats rows t@(Table _ width cell unit _ _) = case rows of
  Nothing    -> readWith (floatCell cell unit) t
  Just these -> let one = floatCells rows t in VS.generate (VS.length these * width) (\i -> let (k, c) = i `quotRem` width in one k c)
{-# INLINABLE readFloats #-}

-- | A whole table of whole numbers (the corners of triangles). Nothing = it holds something else.
readWholes :: Table -> Maybe (VS.Vector Word32)
readWholes t@(Table _ _ cell _ _ _)
  | isWhole cell = Just (readWith (wholeCell cell) t)
  | otherwise    = Nothing
{-# INLINABLE readWholes #-}

-- | One number at a time: which element, and which of its numbers. For big tables that nobody needs as a whole.
type Cells a = Int -> Int -> a

floatCells :: Rows -> Table -> Cells Float
floatCells rows t@(Table _ _ cell unit _ _) = ofRows rows (cellsWith (floatCell cell unit) t)
{-# INLINABLE floatCells #-}

-- | Nothing = the table holds something else than whole numbers.
wholeCells :: Rows -> Table -> Maybe (Cells Word32)
wholeCells rows t@(Table _ _ cell _ _ _)
  | isWhole cell = Just (ofRows rows (cellsWith (wholeCell cell) t))
  | otherwise    = Nothing
{-# INLINABLE wholeCells #-}

ofRows :: Rows -> Cells a -> Cells a
ofRows rows cells = case rows of
  Nothing    -> cells
  Just these -> \k c -> cells (fromIntegral (these VS.! k)) c
{-# INLINE ofRows #-}

cellsWith :: (VS.Storable a, Num a) => (BS.ByteString -> Int -> a) -> Table -> Cells a
cellsWith cellAt t@(Table _ width cell _ run edits) = case (edits, run) of
  (Just _, _)        -> let whole = readWith cellAt t in \k c -> whole VS.! (k * width + c)   -- sparse: put together once
  (Nothing, Nothing) -> \_ _ -> 0
  (Nothing, Just r)  -> numberIn cellAt cell r
{-# INLINE cellsWith #-}

numberIn :: (BS.ByteString -> Int -> a) -> Cell -> Run -> Cells a
numberIn cellAt cell (Run bytes from stride) k c = cellAt bytes (from + k * stride + c * cellBytes cell)
{-# INLINE numberIn #-}

readWith :: (VS.Storable a, Num a) => (BS.ByteString -> Int -> a) -> Table -> VS.Vector a
readWith cellAt (Table count width cell _ run edits) = case edits of
  Nothing                      -> base
  Just (Edits n places at new) -> VS.modify (\m ->
    forM_ [0 .. n - 1] $ \k -> do
      let to = wholeAt places at k
      forM_ [0 .. width - 1] $ \c ->
        if to < count then VSM.write m (to * width + c) (numberIn cellAt cell new k c) else pure ()) base
  where
    base = case run of
      Nothing -> VS.replicate (count * width) 0
      Just r  -> VS.generate (count * width) (\i -> let (k, c) = i `quotRem` width in numberIn cellAt cell r k c)
{-# INLINE readWith #-}

wholeAt :: Cell -> Run -> Int -> Int
wholeAt cell (Run bytes from stride) k = fromIntegral (wholeCell cell bytes (from + k * stride))

wholeCell :: Cell -> BS.ByteString -> Int -> Word32
wholeCell cell b at = case cell of
  U8  -> byteAt b at
  U16 -> shortAt b at
  _   -> longAt b at
{-# INLINE wholeCell #-}

floatCell :: Cell -> Bool -> BS.ByteString -> Int -> Float
floatCell cell unit b at = case cell of
  F32 -> castWord32ToFloat (longAt b at)
  U8  -> over 255 (fromIntegral (byteAt b at))
  U16 -> over 65535 (fromIntegral (shortAt b at))
  U32 -> fromIntegral (longAt b at)
  I8  -> max least (over 127 (fromIntegral (fromIntegral (byteAt b at) :: Int8)))
  I16 -> max least (over 32767 (fromIntegral (fromIntegral (shortAt b at) :: Int16)))
  where
    over most x = if unit then x / most else x
    least       = if unit then -1 else -32768     -- -128 stands for -1 too, not for less
{-# INLINE floatCell #-}

-- | Little-endian numbers at any offset. A byte beyond the end is 0: 'openRun' has ruled that out, and a mistake there
-- must not become a read outside the file.
byteAt, shortAt, longAt :: BS.ByteString -> Int -> Word32
byteAt b i
  | i >= 0 && i < BS.length b = fromIntegral (BU.unsafeIndex b i)
  | otherwise                 = 0
shortAt b i = byteAt b i .|. (byteAt b (i + 1) `shiftL` 8)
longAt b i  = shortAt b i .|. (shortAt b (i + 2) `shiftL` 16)
{-# INLINE byteAt #-}
{-# INLINE shortAt #-}
{-# INLINE longAt #-}
