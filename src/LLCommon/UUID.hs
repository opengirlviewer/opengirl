{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- | LLUUID replacement — exact behavioral match of Firestorm's lluuid.h/cpp.
-- 16-byte UUID with generate, parse, compare, hash, combine.
module LLCommon.UUID
  ( -- * Type
    LLUUID(..)

    -- * Construction
  , nullUUID
  , uuidFromString
  , uuidFromBytes
  , generateUUID
  , generateDeterministic

    -- * Queries
  , isNull
  , notNull

    -- * String conversion
  , uuidToString
  , uuidToShortString

    -- * Hashing
  , getCRC16
  , getCRC32
  , getDigest64
  , uuidToMeshHash

    -- * Combining
  , uuidXor
  , uuidCombine

    -- * Well-known UUIDs (indra_constants)
  , uuidAllAgents
  , imgDefault, imgWhite, imgTransparent, imgInvisible
  , imgSmoke, imgSun, imgMoon, imgDefaultAvatar
  , imgAlphaGrad, imgAlphaGrad2D
  , terrainDirtDetail, terrainGrassDetail
  , terrainMountainDetail, terrainRockDetail
  , defaultWaterNormal
  , defaultObjectTexture, defaultObjectSpecular, defaultObjectNormal
  , blankObjectNormal, blankMaterialAssetId

    -- * Baked texture sentinel UUIDs
  , imgUseBakedHead, imgUseBakedUpper, imgUseBakedLower
  , imgUseBakedEyes, imgUseBakedSkirt, imgUseBakedHair
  , imgUseBakedLeftArm, imgUseBakedLeftLeg
  , imgUseBakedAux1, imgUseBakedAux2, imgUseBakedAux3
  , isBakedSentinel
  , sentinelToBakedTEIndex
  , sentinelToBakedTEIndexSlow
  , bakedTEIndices
  , selfBakedFromTextureIDs
  ) where

import Data.Word (Word8, Word16, Word32, Word64)
import Data.Bits (xor, shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString (ByteString)
import Data.Char (digitToInt, isHexDigit, intToDigit, toLower)
import Data.List (foldl')
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID4
import qualified Data.Digest.Pure.MD5 as MD5
import qualified Data.ByteString.Lazy as BL
import Data.Binary (encode)
import Control.DeepSeq (NFData(..))

-- | LLUUID: 16 raw bytes, ordered big-endian for comparison.
-- Stored as a strict ByteString of exactly 16 bytes.
newtype LLUUID = LLUUID { uuidBytes :: ByteString }
  deriving (Eq)

instance Ord LLUUID where
  -- Lexicographic unsigned byte comparison, matching C++ operator<
  compare (LLUUID a) (LLUUID b) = compare a b

instance Show LLUUID where
  show = uuidToString

instance NFData LLUUID where
  rnf (LLUUID bs) = rnf bs

-- ============================================================
-- Construction
-- ============================================================

-- | The null UUID: 00000000-0000-0000-0000-000000000000
nullUUID :: LLUUID
nullUUID = LLUUID (BS.replicate 16 0)

-- | Parse a UUID from a 36-char dashed hex string.
-- Also accepts the legacy 35-char "broken" format (missing last dash).
-- Returns Nothing on parse failure.
uuidFromString :: String -> Maybe LLUUID
uuidFromString "" = Just nullUUID
uuidFromString s
  | len == 36 = parseNormal s
  | len == 35 = parseBroken s
  | otherwise = Nothing
  where len = length s

-- | Construct from exactly 16 raw bytes.
uuidFromBytes :: ByteString -> Maybe LLUUID
uuidFromBytes bs
  | BS.length bs == 16 = Just (LLUUID bs)
  | otherwise = Nothing

-- | Generate a random UUID (V4). NOT deterministic.
-- Uses system RNG, not Firestorm's xxHash3 pipeline.
-- Random UUIDs don't need to match Firestorm's sequence — just be unique.
generateUUID :: IO LLUUID
generateUUID = do
  u <- UUID4.nextRandom
  let bs = BL.toStrict (UUID.toByteString u)
  pure (LLUUID bs)

-- | Deterministic UUID from a string hash.
-- NOTE: Firestorm uses xxHash3-128 for this. We use MD5 for now as a
-- placeholder. This MUST be replaced with xxHash3-128 for wire compatibility
-- before FFI integration. Marked with a TODO.
-- TODO: Replace with xxHash3-128 for exact Firestorm compatibility.
generateDeterministic :: ByteString -> LLUUID
generateDeterministic input =
  let digest = md5Bytes input
  in LLUUID digest

-- ============================================================
-- Queries
-- ============================================================

isNull :: LLUUID -> Bool
isNull (LLUUID bs) = bs == BS.replicate 16 0

notNull :: LLUUID -> Bool
notNull = not . isNull

-- ============================================================
-- String conversion
-- ============================================================

-- | Convert to standard 36-char lowercase dashed hex string.
-- Format: xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx
uuidToString :: LLUUID -> String
uuidToString (LLUUID bs) =
  let bytes = BS.unpack bs
      hex2 b = [intToDigit (fromIntegral (b `div` 16))
               ,intToDigit (fromIntegral (b `mod` 16))]
      hexBytes = concatMap hex2 bytes
      -- Insert dashes at positions: after byte 4(pos 8), 6(12), 8(16), 10(20)
      (a, rest1) = splitAt 8 hexBytes   -- bytes 0-3
      (b, rest2) = splitAt 4 rest1      -- bytes 4-5
      (c, rest3) = splitAt 4 rest2      -- bytes 6-7
      (d, e)     = splitAt 4 rest3      -- bytes 8-9, bytes 10-15
  in map toLower $ a ++ "-" ++ b ++ "-" ++ c ++ "-" ++ d ++ "-" ++ e

-- | Short string: last 2 bytes as 4 hex chars.
uuidToShortString :: LLUUID -> String
uuidToShortString (LLUUID bs) =
  let b14 = BS.index bs 14
      b15 = BS.index bs 15
      hex2 b = [intToDigit (fromIntegral (b `div` 16))
               ,intToDigit (fromIntegral (b `mod` 16))]
  in hex2 b14 ++ hex2 b15

-- ============================================================
-- Hashing
-- ============================================================

-- | CRC16: sum of 8 little-endian U16 values (wrapping).
getCRC16 :: LLUUID -> Word16
getCRC16 (LLUUID bs) =
  let bytes = BS.unpack bs
      readLE16 i = fromIntegral (bytes !! i)
                .|. (fromIntegral (bytes !! (i+1)) `shiftL` 8)
      vals = map readLE16 [0, 2, 4, 6, 8, 10, 12, 14] :: [Word16]
  in foldl' (+) 0 vals

-- | CRC32: sum of 4 little-endian U32 values (wrapping).
--
-- 2026-07-13 perf note (worker READY-stage falsifier arc): rewritten from
-- @BS.unpack + (!!)@ (which allocated a 16-cons list and re-traversed it per
-- indexed read) to direct 'BS.index' byte reads — BIT-IDENTICAL outputs, same
-- error-on-short-input behavior ('BS.index' is bounds-checked like '!!'),
-- measured 10.6× faster (1.15ms → 0.11ms per 6000 hashes, _ready_sig_bench).
-- This is the leaf under 'uuidToMeshHash', which the SDB worker's readiness
-- grouping + the render finalSig/readiness-sig folds call per mesh part / per TE.
getCRC32 :: LLUUID -> Word32
getCRC32 (LLUUID bs) =
  let b i = fromIntegral (BS.index bs i) :: Word32
      readLE32 i = b i
                .|. (b (i+1) `shiftL` 8)
                .|. (b (i+2) `shiftL` 16)
                .|. (b (i+3) `shiftL` 24)
  in readLE32 0 + readLE32 4 + readLE32 8 + readLE32 12

-- | v2 Phase 2A.2b: per-pixel mesh-pick hash. Word32 derived from the 16-byte
-- UUID via getCRC32 (wrapping sum of the 4 little-endian U32 chunks of the
-- UUID — same function Firestorm uses). Engine writes this value to MRT
-- slot 4 (R32_UINT) for the gbuffer pass; the hover-outline pass compares
-- against a hoverHash uniform to detect mesh-shape edges.
--
-- A return value of 0 is reserved as the "no mesh" sentinel (matches the
-- attachment clear value), so this function maps zero-folds to 1 to avoid
-- the boundary case. UUIDs that fold to 0 are vanishingly rare (~1/2^32
-- of all UUIDs), and shifting them to hash=1 only causes mis-identification
-- with whichever distinct UUID also folds to 1, which collides at the
-- same expected rate as any other hash collision in this scheme.
uuidToMeshHash :: LLUUID -> Word32
uuidToMeshHash u =
  let raw = getCRC32 u
  in if raw == 0 then 1 else raw

-- | Digest64: XOR of two little-endian U64 halves.
getDigest64 :: LLUUID -> Word64
getDigest64 (LLUUID bs) =
  let bytes = BS.unpack bs
      readLE64 i = foldl' (\acc j -> acc .|. (fromIntegral (bytes !! (i+j)) `shiftL` (j*8))) 0 [0..7]
      lo = readLE64 0 :: Word64
      hi = readLE64 8 :: Word64
  in lo `xor` hi

-- ============================================================
-- Combining
-- ============================================================

-- | Bitwise XOR of two UUIDs (operator^ in C++). Invertible.
uuidXor :: LLUUID -> LLUUID -> LLUUID
uuidXor (LLUUID a) (LLUUID b) = LLUUID (BS.pack (BS.zipWith xor a b))

-- | MD5 combine (non-invertible, order-dependent).
-- combine(a, b) = MD5(a.bytes ++ b.bytes)
-- This algorithm is protocol-critical: used for asset ID derivation.
uuidCombine :: LLUUID -> LLUUID -> LLUUID
uuidCombine (LLUUID a) (LLUUID b) =
  let combined = BS.append a b
      digest = md5Bytes combined
  in LLUUID digest

-- ============================================================
-- Internal helpers
-- ============================================================

-- | Compute MD5 digest, returning exactly 16 bytes.
md5Bytes :: ByteString -> ByteString
md5Bytes input =
  let digest = MD5.md5 (BL.fromStrict input)
  in BL.toStrict (encode digest)

-- | Parse a normal 36-char UUID string (8-4-4-4-12 hex with dashes).
parseNormal :: String -> Maybe LLUUID
parseNormal s = parseHexBytes s [0..15] dashPositions
  where dashPositions = [8, 13, 18, 23] -- character positions of dashes

-- | Parse a broken 35-char UUID string (missing the last dash).
parseBroken :: String -> Maybe LLUUID
parseBroken s = parseHexBytes s [0..15] dashPositions
  where dashPositions = [8, 13, 18] -- only 3 dashes, missing the one at position 23

-- | Core UUID hex parser. Reads 16 bytes from hex chars, skipping dash positions.
parseHexBytes :: String -> [Int] -> [Int] -> Maybe LLUUID
parseHexBytes str _byteIndices dashPos = go str 0 dashPos []
  where
    go _ 16 _ acc = Just $ LLUUID $ BS.pack (reverse acc)
    go [] _ _ _ = Nothing
    go (c:cs) byteCount dashes acc
      -- Skip dash character at known positions
      | not (null dashes) && charPos == head dashes =
          go cs byteCount (tail dashes) acc
      | otherwise = case parseHexByte (c:cs) of
          Just (b, rest) -> go rest (byteCount + 1) dashes (b : acc)
          Nothing -> Nothing
      where
        -- Character position = total chars consumed
        charPos = length str - length (c:cs)

-- | Parse two hex characters into a byte.
parseHexByte :: String -> Maybe (Word8, String)
parseHexByte (hi:lo:rest)
  | isHexDigit hi && isHexDigit lo =
      Just (fromIntegral (digitToInt hi * 16 + digitToInt lo), rest)
parseHexByte _ = Nothing

-- ============================================================
-- Well-known UUIDs (from indra_constants.cpp)
-- ============================================================

mkUUID :: String -> LLUUID
mkUUID s = case uuidFromString s of
  Just u  -> u
  Nothing -> error $ "Invalid hardcoded UUID: " ++ s

uuidAllAgents :: LLUUID
uuidAllAgents = mkUUID "44e87126-e794-4ded-05b3-7c42da3d5cdb"

imgDefault :: LLUUID
imgDefault = mkUUID "d2114404-dd59-4a4d-8e6c-49359e91bbf0"

imgWhite :: LLUUID
imgWhite = mkUUID "5748decc-f629-461c-9a36-a35a221fe21f"

imgTransparent :: LLUUID
imgTransparent = mkUUID "8dcd4a48-2d37-4909-9f78-f7a9eb4ef903"

imgInvisible :: LLUUID
imgInvisible = mkUUID "3a367d1c-bef1-6d43-7595-e88c1e3aadb3"

imgSmoke :: LLUUID
imgSmoke = mkUUID "b4ba225c-373f-446d-9f7e-6cb7b5cf9b3d"

imgSun :: LLUUID
imgSun = mkUUID "cce0f112-878f-4586-a2e2-a8f104bba271"

imgMoon :: LLUUID
imgMoon = mkUUID "d07f6eed-b96a-47cd-b51d-400ad4a1c428"

imgDefaultAvatar :: LLUUID
imgDefaultAvatar = mkUUID "c228d1cf-4b5d-4ba8-84f4-899a0796aa97"

imgAlphaGrad :: LLUUID
imgAlphaGrad = mkUUID "e97cf410-8e61-7005-ec06-629eba4cd1fb"

imgAlphaGrad2D :: LLUUID
imgAlphaGrad2D = mkUUID "38b86f85-2575-52a9-a531-23108d8da837"

terrainDirtDetail :: LLUUID
terrainDirtDetail = mkUUID "0bc58228-74a0-7e83-89bc-5c23464bcec5"

terrainGrassDetail :: LLUUID
terrainGrassDetail = mkUUID "63338ede-0037-c4fd-855b-015d77112fc8"

terrainMountainDetail :: LLUUID
terrainMountainDetail = mkUUID "303cd381-8560-7579-23f1-f0a880799740"

terrainRockDetail :: LLUUID
terrainRockDetail = mkUUID "53a2f406-4895-1d13-d541-d2e3b86bc19c"

defaultWaterNormal :: LLUUID
defaultWaterNormal = mkUUID "822ded49-9a6c-f61c-cb89-6df54f42cdf4"

defaultObjectTexture :: LLUUID
defaultObjectTexture = mkUUID "89556747-24cb-43ed-920b-47caed15465f"

defaultObjectSpecular :: LLUUID
defaultObjectSpecular = mkUUID "87e0e8f7-8729-1ea8-cfc9-8915773009db"

defaultObjectNormal :: LLUUID
defaultObjectNormal = mkUUID "85f28839-7a1c-b4e3-d71d-967792970a7b"

blankObjectNormal :: LLUUID
blankObjectNormal = mkUUID "5b53359e-59dd-d8a2-04c3-9e65134da47a"

blankMaterialAssetId :: LLUUID
blankMaterialAssetId = mkUUID "968cbad0-4dad-d64e-71b5-72bf13ad051a"

-- Baked texture sentinel UUIDs (from indra_constants.cpp).
-- These appear in mesh attachment TE faces to mean "use the avatar's baked texture."
imgUseBakedHead :: LLUUID
imgUseBakedHead = mkUUID "5a9f4a74-30f2-821c-b88d-70499d3e7183"

imgUseBakedUpper :: LLUUID
imgUseBakedUpper = mkUUID "ae2de45c-d252-50b8-5c6e-19f39ce79317"

imgUseBakedLower :: LLUUID
imgUseBakedLower = mkUUID "24daea5f-0539-cfcf-047f-fbc40b2786ba"

imgUseBakedEyes :: LLUUID
imgUseBakedEyes = mkUUID "52cc6bb6-2ee5-e632-d3ad-50197b1dcb8a"

imgUseBakedSkirt :: LLUUID
imgUseBakedSkirt = mkUUID "43529ce8-7faa-ad92-165a-bc4078371687"

imgUseBakedHair :: LLUUID
imgUseBakedHair = mkUUID "09aac1fb-6bce-0bee-7d44-caac6dbb6c63"

imgUseBakedLeftArm :: LLUUID
imgUseBakedLeftArm = mkUUID "ff62763f-d60a-9855-890b-0c96f8f8cd98"

imgUseBakedLeftLeg :: LLUUID
imgUseBakedLeftLeg = mkUUID "8e915e25-31d1-cc95-ae08-d58a47488251"

imgUseBakedAux1 :: LLUUID
imgUseBakedAux1 = mkUUID "9742065b-19b5-297c-858a-29711d539043"

imgUseBakedAux2 :: LLUUID
imgUseBakedAux2 = mkUUID "03642e83-2bd1-4eb9-34b4-4c47ed586d2d"

imgUseBakedAux3 :: LLUUID
imgUseBakedAux3 = mkUUID "edd51b77-fc10-ce7a-4b3d-011dfc349e4f"

-- | Check if a UUID is a baked texture sentinel.
isBakedSentinel :: LLUUID -> Bool
isBakedSentinel u =
  u == imgUseBakedHead || u == imgUseBakedUpper || u == imgUseBakedLower ||
  u == imgUseBakedEyes || u == imgUseBakedSkirt || u == imgUseBakedHair ||
  u == imgUseBakedLeftArm || u == imgUseBakedLeftLeg ||
  u == imgUseBakedAux1 || u == imgUseBakedAux2 || u == imgUseBakedAux3

-- | Map sentinel UUID to the TE face index on the avatar object where the
-- real baked texture UUID lives.
--
-- READY-DEDUP rung 1b (2026-09-06): first-byte dispatch. The 11 sentinels'
-- leading bytes are pairwise distinct (5a ae 24 52 43 09 ff 8e 97 03 ed), so
-- one byte switch selects the only sentinel a uuid can equal and a single full
-- compare confirms it — a plain (non-sentinel) id, the overwhelmingly common
-- input on the readiness walk and the skinned-draw resolve, now costs one byte
-- read instead of eleven 16-byte memcmps. Value-identical to the original guard
-- chain, kept below as 'sentinelToBakedTEIndexSlow' and pinned by QuickCheck
-- 'prop_uuid_sentinelIndex_fast_eq_slow' (sentinels, random ids, random ids that
-- SHARE a sentinel's first byte, null, and the degenerate empty byte string).
sentinelToBakedTEIndex :: LLUUID -> Maybe Int
sentinelToBakedTEIndex u@(LLUUID bs)
  | BS.null bs = Nothing
  | otherwise  = case BS.head bs of
      0x5a -> hit imgUseBakedHead    8    -- TEX_HEAD_BAKED
      0xae -> hit imgUseBakedUpper   9    -- TEX_UPPER_BAKED
      0x24 -> hit imgUseBakedLower   10   -- TEX_LOWER_BAKED
      0x52 -> hit imgUseBakedEyes    11   -- TEX_EYES_BAKED
      0x43 -> hit imgUseBakedSkirt   19   -- TEX_SKIRT_BAKED
      0x09 -> hit imgUseBakedHair    20   -- TEX_HAIR_BAKED
      0xff -> hit imgUseBakedLeftArm 40   -- TEX_LEFT_ARM_BAKED
      0x8e -> hit imgUseBakedLeftLeg 41   -- TEX_LEFT_LEG_BAKED
      0x97 -> hit imgUseBakedAux1    42   -- TEX_AUX1_BAKED
      0x03 -> hit imgUseBakedAux2    43   -- TEX_AUX2_BAKED
      0xed -> hit imgUseBakedAux3    44   -- TEX_AUX3_BAKED
      _    -> Nothing
  where
    hit sentinel idx = if u == sentinel then Just idx else Nothing

-- | The original 11-guard chain, retained as the reference for the QuickCheck
-- property that pins 'sentinelToBakedTEIndex' to it. Not for hot-path use.
sentinelToBakedTEIndexSlow :: LLUUID -> Maybe Int
sentinelToBakedTEIndexSlow u
  | u == imgUseBakedHead    = Just 8   -- TEX_HEAD_BAKED
  | u == imgUseBakedUpper   = Just 9   -- TEX_UPPER_BAKED
  | u == imgUseBakedLower   = Just 10  -- TEX_LOWER_BAKED
  | u == imgUseBakedEyes    = Just 11  -- TEX_EYES_BAKED
  | u == imgUseBakedSkirt   = Just 19  -- TEX_SKIRT_BAKED
  | u == imgUseBakedHair    = Just 20  -- TEX_HAIR_BAKED
  | u == imgUseBakedLeftArm = Just 40  -- TEX_LEFT_ARM_BAKED
  | u == imgUseBakedLeftLeg = Just 41  -- TEX_LEFT_LEG_BAKED
  | u == imgUseBakedAux1    = Just 42  -- TEX_AUX1_BAKED
  | u == imgUseBakedAux2    = Just 43  -- TEX_AUX2_BAKED
  | u == imgUseBakedAux3    = Just 44  -- TEX_AUX3_BAKED
  | otherwise               = Nothing

-- | The TE face indices that carry an avatar's BAKED textures (head, upper,
-- lower, eyes, skirt, hair, and the left-arm/leg + aux extended bakes). These are
-- the exact indices 'sentinelToBakedTEIndex' maps the baked sentinels onto.
bakedTEIndices :: [Int]
bakedTEIndices = [8, 9, 10, 11, 19, 20, 40, 41, 42, 43, 44]

-- | Given an avatar object's full 45-slot TE texture-ID list (as produced by
-- 'parseTextureIDs'), return the real baked-texture UUIDs sitting at the baked TE
-- indices (non-null only). For the SELF avatar this is the tiny, fixed, ~11-UUID
-- set the texture cache exempts from VRAM-pressure discard so the face/beard always
-- decodes + refines to full MIP. Indices beyond the list length are skipped.
selfBakedFromTextureIDs :: [LLUUID] -> [LLUUID]
selfBakedFromTextureIDs texIds =
  [ u
  | i <- bakedTEIndices
  , i < n
  , let u = texIds !! i
  , not (isNull u)
  ]
  where n = length texIds
