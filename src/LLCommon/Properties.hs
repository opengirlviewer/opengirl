{-# LANGUAGE ScopedTypeVariables #-}
-- | QuickCheck properties for all llcommon modules.
module LLCommon.Properties
  ( llcommonProperties
  ) where

import Test.QuickCheck hiding (mapSize)
import QCReplay (qcReplay)

import LLCommon.Types
import LLCommon.UUID
import LLCommon.LLSD
import LLCommon.LLSDSerialize
import LLCommon.StringUtil (trim, trimHead, trimTail, compareInsensitive,
                            replaceString, isHead)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Data.Char (isSpace, toLower)
import Data.Int (Int32)
import Data.Word (Word8)

-- ============================================================
-- Arbitrary instances
-- ============================================================

instance Arbitrary LLUUID where
  arbitrary = do
    bytes <- vectorOf 16 (arbitrary :: Gen Word8)
    pure $ case uuidFromBytes (BS.pack bytes) of
      Just u  -> u
      Nothing -> nullUUID

instance Arbitrary LLDate where
  arbitrary = LLDate <$> arbitrary

instance Arbitrary LLSD where
  arbitrary = sized arbLLSD

arbLLSD :: Int -> Gen LLSD
arbLLSD 0 = oneof
  [ pure LLSDUndefined
  , LLSDBool <$> arbitrary
  , LLSDInteger <$> arbitrary
  , LLSDReal <$> (arbitrary `suchThat` (not . isNaN))  -- avoid NaN comparison issues
  , LLSDString <$> genSafeString
  , LLSDUUID <$> arbitrary
  ]
arbLLSD n = oneof
  [ pure LLSDUndefined
  , LLSDBool <$> arbitrary
  , LLSDInteger <$> arbitrary
  , LLSDReal <$> (arbitrary `suchThat` (not . isNaN))
  , LLSDString <$> genSafeString
  , LLSDUUID <$> arbitrary
  , do
      sz <- choose (0, 3)
      entries <- vectorOf sz $ do
        k <- genSafeString
        v <- arbLLSD (n `div` 4)
        pure (k, v)
      pure (LLSDMap (Map.fromList entries))
  , do
      sz <- choose (0, 4)
      vals <- vectorOf sz (arbLLSD (n `div` 4))
      pure (LLSDArray (V.fromList vals))
  ]

-- Generate strings safe for serialization (ASCII printable, no special chars that break parsing)
genSafeString :: Gen String
genSafeString = listOf $ elements $ ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ " _-."

-- ============================================================
-- UUID Properties
-- ============================================================

-- | Parse-format round trip: formatting then parsing recovers the UUID.
prop_uuid_parseFormat_roundtrip :: LLUUID -> Bool
prop_uuid_parseFormat_roundtrip u =
  uuidFromString (uuidToString u) == Just u

-- | Format produces exactly 36 chars.
prop_uuid_format_length :: LLUUID -> Bool
prop_uuid_format_length u = length (uuidToString u) == 36

-- | Null UUID is all zeros.
prop_uuid_null_isNull :: Bool
prop_uuid_null_isNull = isNull nullUUID && not (notNull nullUUID)

-- | XOR with self gives null.
prop_uuid_xor_self :: LLUUID -> Bool
prop_uuid_xor_self u = isNull (uuidXor u u)

-- | XOR is invertible: (a ^ b) ^ b == a.
prop_uuid_xor_invertible :: LLUUID -> LLUUID -> Bool
prop_uuid_xor_invertible a b = uuidXor (uuidXor a b) b == a

-- | CRC16 of null UUID is 0.
prop_uuid_crc16_null :: Bool
prop_uuid_crc16_null = getCRC16 nullUUID == 0

-- | CRC32 of null UUID is 0.
prop_uuid_crc32_null :: Bool
prop_uuid_crc32_null = getCRC32 nullUUID == 0

-- | Digest64 of null UUID is 0.
prop_uuid_digest64_null :: Bool
prop_uuid_digest64_null = getDigest64 nullUUID == 0

-- | Combine is not commutative (in general).
-- We test that it produces a valid UUID.
prop_uuid_combine_produces_uuid :: LLUUID -> LLUUID -> Bool
prop_uuid_combine_produces_uuid a b =
  let c = uuidCombine a b
  in BS.length (uuidBytes c) == 16

-- | Short string is 4 chars.
prop_uuid_shortString_length :: LLUUID -> Bool
prop_uuid_shortString_length u = length (uuidToShortString u) == 4

-- | Well-known UUIDs are not null.
prop_uuid_wellknown_notNull :: Bool
prop_uuid_wellknown_notNull =
  all notNull [ uuidAllAgents, imgDefault, imgWhite, imgTransparent
              , imgSmoke, imgSun, imgMoon, imgDefaultAvatar
              , terrainDirtDetail, defaultObjectTexture ]

-- ============================================================
-- LLSD Properties
-- ============================================================

-- | Undefined coerces to zero/empty defaults.
prop_llsd_undef_defaults :: Bool
prop_llsd_undef_defaults =
  asBoolean llsdUndef == False
  && asInteger llsdUndef == 0
  && asReal llsdUndef == 0.0
  && asString llsdUndef == ""
  && asUUID llsdUndef == nullUUID
  && asBinary llsdUndef == BS.empty

-- | Bool true -> "true", Bool false -> "" (NOT "false").
prop_llsd_bool_string_roundtrip :: Bool
prop_llsd_bool_string_roundtrip =
  asString (llsdBool True) == "true"
  && asString (llsdBool False) == ""

-- | Integer -> Real -> Integer round trip (within Int32 range).
prop_llsd_int_real_roundtrip :: Int32 -> Bool
prop_llsd_int_real_roundtrip i =
  asInteger (llsdReal (fromIntegral i)) == i

-- | String -> Boolean: empty is false, non-empty is true.
prop_llsd_string_bool :: String -> Bool
prop_llsd_string_bool s =
  asBoolean (llsdString s) == not (null s)

-- | Map insert + get round trip.
prop_llsd_map_insert_get :: String -> LLSD -> Bool
prop_llsd_map_insert_get key val =
  let m = mapInsert key val llsdEmptyMap
  in mapGet key m == val && mapHas key m

-- | Map erase removes key.
prop_llsd_map_erase :: String -> LLSD -> Bool
prop_llsd_map_erase key val =
  let m = mapInsert key val llsdEmptyMap
      m' = mapErase key m
  in not (mapHas key m') && mapSize m' == 0

-- | Array append increases size.
prop_llsd_array_append :: LLSD -> Property
prop_llsd_array_append val =
  let a = arrayAppend val llsdEmptyArray
  in arraySize a === 1

-- | Array get round trip.
prop_llsd_array_get :: LLSD -> Bool
prop_llsd_array_get val =
  let a = arrayAppend val llsdEmptyArray
  in arrayGet 0 a == val

-- | Type tag matches constructor.
prop_llsd_type_tag :: LLSD -> Bool
prop_llsd_type_tag v = case v of
  LLSDUndefined -> llsdType v == TypeUndefined
  LLSDBool _    -> llsdType v == TypeBoolean
  LLSDInteger _ -> llsdType v == TypeInteger
  LLSDReal _    -> llsdType v == TypeReal
  LLSDString _  -> llsdType v == TypeString
  LLSDUUID _    -> llsdType v == TypeUUID
  LLSDDate _    -> llsdType v == TypeDate
  LLSDURI _     -> llsdType v == TypeURI
  LLSDBinary _  -> llsdType v == TypeBinary
  LLSDMap _     -> llsdType v == TypeMap
  LLSDArray _   -> llsdType v == TypeArray

-- ============================================================
-- LLSD Serialization Properties
-- ============================================================

-- | Binary serialize -> deserialize round trip.
prop_llsd_binary_roundtrip :: LLSD -> Bool
prop_llsd_binary_roundtrip val =
  case deserialize (serialize FormatBinary val) of
    Right val' -> val == val'
    Left _ -> False

-- | Notation serialize -> deserialize round trip.
prop_llsd_notation_roundtrip :: LLSD -> Bool
prop_llsd_notation_roundtrip val =
  case deserialize (serialize FormatNotation val) of
    Right val' -> val == val'
    Left _ -> False

-- | XML serialize -> deserialize round trip.
prop_llsd_xml_roundtrip :: LLSD -> Bool
prop_llsd_xml_roundtrip val =
  case deserialize (serialize FormatXML val) of
    Right val' -> val == val'
    Left _ -> False

-- ============================================================
-- StringUtil Properties
-- ============================================================

-- | Trim idempotent: trim (trim s) == trim s
prop_string_trim_idempotent :: String -> Bool
prop_string_trim_idempotent s = trim (trim s) == trim s

-- | trimHead removes leading whitespace only.
prop_string_trimHead :: String -> Bool
prop_string_trimHead s =
  let t = trimHead s
  in null t || not (isSpace (head t))

-- | trimTail removes trailing whitespace only.
prop_string_trimTail :: String -> Bool
prop_string_trimTail s =
  let t = trimTail s
  in null t || not (isSpace (last t))

-- | compareInsensitive is symmetric in sign.
prop_string_compare_symmetric :: String -> String -> Bool
prop_string_compare_symmetric a b =
  let ab = compareInsensitive a b
      ba = compareInsensitive b a
  in signum ab == negate (signum ba) || (ab == 0 && ba == 0)

-- | isHead: string starts with itself.
prop_string_isHead_self :: String -> Bool
prop_string_isHead_self s = isHead s s

-- | replaceString with empty target is identity.
prop_string_replace_empty :: String -> String -> Bool
prop_string_replace_empty replacement s =
  replaceString "" replacement s == s

-- ============================================================
-- Types Properties
-- ============================================================

-- | llclamp produces value in range.
prop_types_clamp_in_range :: Int -> Int -> Int -> Bool
prop_types_clamp_in_range val lo hi =
  let lo' = min lo hi
      hi' = max lo hi
      result = llclamp val lo' hi'
  in result >= lo' && result <= hi'

-- | llclampf produces value in [0,1].
prop_types_clampf_range :: Double -> Bool
prop_types_clampf_range val =
  let result = llclampf val
  in result >= 0 && result <= 1

-- ============================================================
-- Runner
-- ============================================================
-- READY-DEDUP rung 1b (2026-09-06): first-byte sentinel dispatch == the guard chain
-- ============================================================

-- | The 11 baked-texture sentinels, in 'sentinelToBakedTEIndex' order.
bakedSentinels :: [LLUUID]
bakedSentinels =
  [ imgUseBakedHead, imgUseBakedUpper, imgUseBakedLower, imgUseBakedEyes
  , imgUseBakedSkirt, imgUseBakedHair, imgUseBakedLeftArm, imgUseBakedLeftLeg
  , imgUseBakedAux1, imgUseBakedAux2, imgUseBakedAux3 ]

-- | Inputs that exercise every arm of the dispatch: the sentinels themselves,
-- random uuids, random uuids that SHARE a sentinel's first byte (the dispatch's
-- collision class — must fall through to Nothing on the full compare), the null
-- uuid, and the degenerate empty byte string (must not crash either way).
genSentinelish :: Gen LLUUID
genSentinelish = frequency
  [ (3, elements bakedSentinels)
  , (3, arbitrary)
  , (3, do s    <- elements bakedSentinels
           rest <- vectorOf 15 (arbitrary :: Gen Word8)
           pure (LLUUID (BS.cons (BS.head (uuidBytes s)) (BS.pack rest))))
  , (1, pure nullUUID)
  , (1, pure (LLUUID BS.empty))
  ]

-- | 'sentinelToBakedTEIndex' (first-byte dispatch) == 'sentinelToBakedTEIndexSlow'
-- (the original 11-guard chain) on every input class above.
prop_uuid_sentinelIndex_fast_eq_slow :: Property
prop_uuid_sentinelIndex_fast_eq_slow =
  forAll genSentinelish $ \u ->
    sentinelToBakedTEIndex u === sentinelToBakedTEIndexSlow u

-- | The dispatch's premise, pinned: the 11 sentinels' first bytes are pairwise
-- distinct (if a future sentinel broke this, the byte switch would silently
-- shadow one of them — this property is what would catch it).
prop_uuid_sentinelFirstBytes_distinct :: Bool
prop_uuid_sentinelFirstBytes_distinct =
  let firsts = map (BS.head . uuidBytes) bakedSentinels
  in length firsts == 11 && length (nubW8 firsts) == 11
  where nubW8 [] = []
        nubW8 (x:xs) = x : nubW8 (filter (/= x) xs)

llcommonProperties :: IO Bool
llcommonProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  putStrLn "=== LLCommon UUID Properties ==="
  results <- sequence
    [ qc "uuid_parseFormat_roundtrip" prop_uuid_parseFormat_roundtrip
    , qc "uuid_format_length" prop_uuid_format_length
    , qc "uuid_null_isNull" (property prop_uuid_null_isNull)
    , qc "uuid_xor_self" prop_uuid_xor_self
    , qc "uuid_xor_invertible" prop_uuid_xor_invertible
    , qc "uuid_crc16_null" (property prop_uuid_crc16_null)
    , qc "uuid_crc32_null" (property prop_uuid_crc32_null)
    , qc "uuid_digest64_null" (property prop_uuid_digest64_null)
    , qc "uuid_combine_produces_uuid" prop_uuid_combine_produces_uuid
    , qc "uuid_shortString_length" prop_uuid_shortString_length
    , qc "uuid_wellknown_notNull" (property prop_uuid_wellknown_notNull)
    -- READY-DEDUP rung 1b: first-byte sentinel dispatch == the original guard chain
    , qc "uuid_sentinelIndex_fast_eq_slow" prop_uuid_sentinelIndex_fast_eq_slow
    , qc "uuid_sentinelFirstBytes_distinct" (property prop_uuid_sentinelFirstBytes_distinct)
    ]
  putStrLn "=== LLCommon LLSD Properties ==="
  results2 <- sequence
    [ qc "llsd_undef_defaults" (property prop_llsd_undef_defaults)
    , qc "llsd_bool_string_roundtrip" (property prop_llsd_bool_string_roundtrip)
    , qc "llsd_int_real_roundtrip" prop_llsd_int_real_roundtrip
    , qc "llsd_string_bool" prop_llsd_string_bool
    , qc "llsd_map_insert_get" prop_llsd_map_insert_get
    , qc "llsd_map_erase" prop_llsd_map_erase
    , qc "llsd_array_append" prop_llsd_array_append
    , qc "llsd_array_get" prop_llsd_array_get
    , qc "llsd_type_tag" prop_llsd_type_tag
    ]
  putStrLn "=== LLCommon Serialization Properties ==="
  results3 <- sequence
    [ qc "llsd_binary_roundtrip" prop_llsd_binary_roundtrip
    , qc "llsd_notation_roundtrip" prop_llsd_notation_roundtrip
    , qc "llsd_xml_roundtrip" prop_llsd_xml_roundtrip
    ]
  putStrLn "=== LLCommon StringUtil Properties ==="
  results4 <- sequence
    [ qc "string_trim_idempotent" prop_string_trim_idempotent
    , qc "string_trimHead" prop_string_trimHead
    , qc "string_trimTail" prop_string_trimTail
    , qc "string_compare_symmetric" prop_string_compare_symmetric
    , qc "string_isHead_self" prop_string_isHead_self
    , qc "string_replace_empty" prop_string_replace_empty
    ]
  putStrLn "=== LLCommon Types Properties ==="
  results5 <- sequence
    [ qc "types_clamp_in_range" prop_types_clamp_in_range
    , qc "types_clampf_range" prop_types_clampf_range
    ]
  let allResults = results ++ results2 ++ results3 ++ results4 ++ results5
      passed = length (filter id allResults)
      totalCount = length allResults
  putStrLn $ "\n=== LLCommon: " ++ show passed ++ "/" ++ show totalCount ++ " passed ==="
  pure (and allResults)
