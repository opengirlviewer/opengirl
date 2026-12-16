{-# LANGUAGE BangPatterns #-}
-- | Patch DCT constants, header types, and inverse-DCT decompression.
-- Replaces patch_dct.h + the decode half of patch_idct.cpp.
--
-- Reference: /c/firestorm-oracle/indra/llmessage/patch_idct.cpp
--   build_patch_dequantize_table, setup_patch_icosines, build_decopy_matrix,
--   idct_column, idct_line, idct_patch, decompress_patch, plus the
--   idct_*_large_slow variants used by AURORA_LAND_LAYER (0x4d) Aurora grids.
module LLMessage.PatchDCT
  ( -- * Code values
    pattern ZERO_CODE
  , pattern ZERO_EOB
  , pattern POSITIVE_VALUE
  , pattern NEGATIVE_VALUE
    -- * Patch sizes
  , pattern DCT_NORMAL_PATCH_SIZE
  , pattern DCT_LARGE_PATCH_SIZE
  , pattern END_OF_PATCHES
    -- * Header types
  , LLGroupHeader(..)
  , defaultGroupHeader
  , LLPatchHeader(..)
  , defaultPatchHeader
    -- * Tables (size-16 normal path)
  , dequantizeTable16
  , decopyMatrix16
  , icosines16
    -- * Tables (size-32 Aurora large path)
  , dequantizeTable32
  , decopyMatrix32
  , icosines32
    -- * Inverse DCT
  , idctPatch16
  , idctPatch32
    -- * End-to-end patch decompression
  , decompressPatch16
  , decompressPatch32
    -- * Generic size-parameterized helpers (for QC)
  , mkDequantizeTable
  , mkIcosines
  , mkDecopyMatrix
  ) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int32)
import Data.Word (Word8, Word16, Word32)
import qualified Data.Vector.Unboxed as V

import qualified LLMessage.PatchCode as PC

-- Code values
pattern ZERO_CODE :: Word8
pattern ZERO_CODE = 0x0
pattern ZERO_EOB :: Word8
pattern ZERO_EOB = 0x2
pattern POSITIVE_VALUE :: Word8
pattern POSITIVE_VALUE = 0x6
pattern NEGATIVE_VALUE :: Word8
pattern NEGATIVE_VALUE = 0x7

pattern DCT_NORMAL_PATCH_SIZE :: Word8
pattern DCT_NORMAL_PATCH_SIZE = 16
pattern DCT_LARGE_PATCH_SIZE :: Word8
pattern DCT_LARGE_PATCH_SIZE = 32

pattern END_OF_PATCHES :: Word8
pattern END_OF_PATCHES = 97

-- | Group header for a group of patch headers.
data LLGroupHeader = LLGroupHeader
  { ghStride    :: !Word16
  , ghPatchSize :: !Word8
  , ghLayerType :: !Word8
  } deriving (Show, Eq)

defaultGroupHeader :: LLGroupHeader
defaultGroupHeader = LLGroupHeader
  { ghStride = 0, ghPatchSize = 0, ghLayerType = 0 }

-- | Individual patch header.
data LLPatchHeader = LLPatchHeader
  { phDcOffset  :: !Float
  , phRange     :: !Word16
  , phQuantWBits :: !Word8
  , phPatchIDs  :: !Word32  -- Firestorm uses U32 (Aurora Sim compat)
  } deriving (Show, Eq)

defaultPatchHeader :: LLPatchHeader
defaultPatchHeader = LLPatchHeader
  { phDcOffset = 0.0, phRange = 0, phQuantWBits = 0, phPatchIDs = 0 }

-- ============================================================
-- Tables — size-parameterized helpers + size-16/32 specializations
-- ============================================================

patchSize :: Int
patchSize = 16

largePatchSize :: Int
largePatchSize = 32

-- | patch_idct.cpp: build_patch_dequantize_table at arbitrary size.
-- dequantize[j*n + i] = 1 + 2*(i+j).
mkDequantizeTable :: Int -> V.Vector Float
mkDequantizeTable n = V.generate (n * n) $ \ix ->
  let j = ix `div` n
      i = ix `mod` n
  in  1.0 + 2.0 * fromIntegral (i + j)

-- | patch_idct.cpp: setup_patch_icosines at arbitrary size.
-- icosines[u*n + k] = cos((2k+1) * u * pi * 0.5 / n).
mkIcosines :: Int -> V.Vector Float
mkIcosines n = V.generate (n * n) $ \ix ->
  let u = ix `div` n
      k = ix `mod` n
      oosob = pi * 0.5 / fromIntegral n
  in  cos ((2 * fromIntegral k + 1) * fromIntegral u * oosob)

-- | patch_idct.cpp: build_decopy_matrix at arbitrary size.
-- Inverse-zigzag permutation: decopy[j*n+i] = index in input array for
-- position (i,j) in output. When dequantizing, we read
-- block[i] = cpatch[decopy[i]] * dequantize[i].
mkDecopyMatrix :: Int -> V.Vector Int
mkDecopyMatrix n = V.fromListN (n * n) (build 0 0 False True [])
  where
    -- Faithful port of build_decopy_matrix's two-state (b_diag, b_right)
    -- walk. Emits (row,col,count) tuples; we write count to position
    -- row*n+col in the flat vector.
    build :: Int -> Int -> Bool -> Bool -> [(Int, Int)] -> [Int]
    build i j bDiag bRight acc
      | i >= n || j >= n = renderAcc (reverse acc)
      | otherwise =
          let entry = (j, i)
              (i', j', bDiag', bRight') = step i j bDiag bRight
          in build i' j' bDiag' bRight' (entry : acc)

    -- step: compute next (i, j, b_diag, b_right) per the FS algorithm.
    step i j False bRight
      | bRight =
          if i < n - 1 then (i + 1, j, True, False)
                       else (i, j + 1, True, False)
      | otherwise =
          if j < n - 1 then (i, j + 1, True, True)
                       else (i + 1, j, True, True)
    step i j True bRight
      | bRight =
          let i' = i + 1; j' = j - 1
              stop = i' == n - 1 || j' == 0
          in (i', j', not stop, bRight)
      | otherwise =
          let i' = i - 1; j' = j + 1
              stop = i' == 0 || j' == n - 1
          in (i', j', not stop, bRight)

    renderAcc :: [(Int, Int)] -> [Int]
    renderAcc entries =
      -- entries are in order of count=0,1,2,...; each is (row=j,col=i).
      -- Build a length-n*n list indexed by row*n+col, stored as 'count'.
      let positioned = zip [0..] entries
          targetSize = n * n
          withIdx = [ (j * n + i, c) | (c, (j, i)) <- positioned ]
      in  V.toList (V.update (V.replicate targetSize 0) (V.fromList [(p, c) | (p, c) <- withIdx]))

-- Size-16 specializations (stock SL regions).
dequantizeTable16 :: V.Vector Float
dequantizeTable16 = mkDequantizeTable patchSize

icosines16 :: V.Vector Float
icosines16 = mkIcosines patchSize

decopyMatrix16 :: V.Vector Int
decopyMatrix16 = mkDecopyMatrix patchSize

-- Size-32 specializations (Aurora Sim large patches, AURORA_LAND_LAYER).
dequantizeTable32 :: V.Vector Float
dequantizeTable32 = mkDequantizeTable largePatchSize

icosines32 :: V.Vector Float
icosines32 = mkIcosines largePatchSize

decopyMatrix32 :: V.Vector Int
decopyMatrix32 = mkDecopyMatrix largePatchSize

-- ============================================================
-- Inverse DCT — size-parameterized + size-16 / size-32 specializations
-- ============================================================

-- | In-memory layout matches C: row-major [j*n + i] float values.
-- Returns a new flat n*n element vector (Float). `icos` must be
-- `mkIcosines n` (or matching cached table).
idctPatchN :: Int -> V.Vector Float -> V.Vector Float -> V.Vector Float
idctPatchN n icos block =
  -- First pass: column-wise IDCT, writes temp row-major at [j*n+i].
  let temp = V.generate (n * n) $ \ix ->
        let i = ix `mod` n     -- column
            j = ix `div` n     -- row (0 = topmost in temp)
        in  idctColumnCellN n icos i j block
      -- Second pass: row-wise IDCT, output at [j*n+i] per line j.
      out = V.generate (n * n) $ \ix ->
        let i = ix `mod` n
            j = ix `div` n
        in  idctLineCellN n icos i j temp
  in  out

-- | Size-16 specialization for stock SL region patches.
idctPatch16 :: V.Vector Float -> V.Vector Float
idctPatch16 = idctPatchN patchSize icosines16

-- | Size-32 specialization for AURORA_LAND_LAYER patches.
idctPatch32 :: V.Vector Float -> V.Vector Float
idctPatch32 = idctPatchN largePatchSize icosines32

-- | Column-IDCT for cell (col=i, row=j): applies IDCT across rows for
-- a single column, producing the DC-normalized sum per row.
-- Mirrors idct_column / idct_column_large_slow (unrolled loops in C,
-- single-cell formula here):
--   total = (1/sqrt 2) * block[0*n+col]
--         + sum over u in [1..n-1] of block[u*n+col] * icosines[u*n + j]
idctColumnCellN :: Int -> V.Vector Float -> Int -> Int -> V.Vector Float -> Float
idctColumnCellN n icos col j block =
  let ooSqrt2 = 1.0 / sqrt 2.0
      v0      = V.unsafeIndex block col
      headT   = ooSqrt2 * v0
      tailT   = sum [ V.unsafeIndex block (u * n + col)
                    * V.unsafeIndex icos   (u * n + j)
                    | u <- [1 .. n - 1] ]
  in  headT + tailT

-- | Row-IDCT for cell (col=i, row=j): reads temp from column pass and
-- produces the final block cell. Mirrors idct_line / idct_line_large_slow.
--   total  = (1/sqrt 2) * temp[j*n + 0]
--          + sum over u in [1..n-1] of temp[j*n + u] * icosines[u*n + i]
--   output = total * (2/n)
idctLineCellN :: Int -> V.Vector Float -> Int -> Int -> V.Vector Float -> Float
idctLineCellN n icos i j temp =
  let ooSqrt2 = 1.0 / sqrt 2.0
      oosob   = 2.0 / fromIntegral n
      base    = j * n
      v0      = V.unsafeIndex temp base
      headT   = ooSqrt2 * v0
      tailT   = sum [ V.unsafeIndex temp (base + u)
                    * V.unsafeIndex icos (u * n + i)
                    | u <- [1 .. n - 1] ]
  in  (headT + tailT) * oosob

-- ============================================================
-- End-to-end patch decompression
-- ============================================================

-- | Size-parameterized decompress_patch. Not exported directly; the
-- `decompressPatch16` / `decompressPatch32` wrappers bind the tables.
decompressPatchN
  :: Int                       -- ^ patch edge size (16 or 32)
  -> V.Vector Float            -- ^ dequantize table for this size
  -> V.Vector Int              -- ^ decopy (inverse-zigzag) matrix for this size
  -> (V.Vector Float -> V.Vector Float)  -- ^ IDCT for this size
  -> PC.PatchHeader
  -> V.Vector Int32
  -> V.Vector Float
decompressPatchN n dq dec idct ph cpatch =
  let !prequant = (fromIntegral (PC.phQuantWBits ph) `shiftR` 4) + 2 :: Int
      !quantize = 1 `shiftL` prequant :: Int
      !range    = fromIntegral (PC.phRange ph) :: Float
      !hmin     = PC.phDCOffset ph
      !ooq      = 1.0 / fromIntegral quantize :: Float
      !mult     = ooq * range
      !addval   = mult * fromIntegral ((1 :: Int) `shiftL` (prequant - 1)) + hmin
      -- De-zigzag + dequantize: block[i] = cpatch[decopyMatrix[i]] * dequantize[i]
      !block = V.generate (n * n) $ \i ->
        let !srcIdx = V.unsafeIndex dec i
            !coeff  = fromIntegral (V.unsafeIndex cpatch srcIdx) :: Float
            !dq_i   = V.unsafeIndex dq i
        in  coeff * dq_i
      -- 2D IDCT
      !spatial = idct block
      -- Scale + offset to get world heights
  in  V.map (\v -> v * mult + addval) spatial

-- | decompress_patch for the normal 16×16 size. Pass the decoded
-- coefficients (length 256) from LLMessage.PatchCode.decodePatch along
-- with the header; returns 256 Float height samples in row-major order
-- (y*16 + x), ready to blit into the region heightmap.
decompressPatch16 :: PC.PatchHeader -> V.Vector Int32 -> V.Vector Float
decompressPatch16 =
  decompressPatchN patchSize dequantizeTable16 decopyMatrix16 idctPatch16

-- | decompress_patch for the AURORA_LAND_LAYER 32×32 size. Takes 1024
-- decoded coefficients; produces 1024 Float height samples. Used for
-- Aurora grid variants that send size-32 patches; stock SL sends 16.
decompressPatch32 :: PC.PatchHeader -> V.Vector Int32 -> V.Vector Float
decompressPatch32 =
  decompressPatchN largePatchSize dequantizeTable32 decopyMatrix32 idctPatch32
