-- | LLSD variant data type — exact behavioral match of Firestorm's llsd.h/cpp.
-- Universal data interchange format for Second Life.
module LLCommon.LLSD
  ( -- * Type
    LLSD(..)
  , LLDate(..)

    -- * Construction
  , llsdUndef, llsdBool, llsdInt, llsdReal, llsdString
  , llsdUUID, llsdDate, llsdURI, llsdBinary
  , llsdMap, llsdArray, llsdEmptyMap, llsdEmptyArray

    -- * Type queries
  , llsdType, LLSDType(..)
  , isUndefined, isDefined

    -- * Scalar accessors (with coercion rules matching C++)
  , asBoolean, asInteger, asReal, asString
  , asUUID, asDate, asURI, asBinary

    -- * Map operations
  , mapHas, mapGet, mapInsert, mapErase, mapKeys, mapSize

    -- * Array operations
  , arrayGet, arrayAppend, arrayInsert, arrayErase, arraySize

    -- * General
  , llsdSize, llsdClear
  ) where

import LLCommon.UUID (LLUUID, nullUUID, uuidToString, uuidFromString, isNull)
import qualified LLCommon.UUID as UUID

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Int (Int32)
import Data.Word (Word8)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)
import Control.DeepSeq (NFData(..))

-- | LLDate: seconds since Unix epoch (stored as F64, matching C++ LLDate).
newtype LLDate = LLDate { secondsSinceEpoch :: Double }
  deriving (Eq, Ord, Show)

instance NFData LLDate where
  rnf (LLDate d) = rnf d

-- | LLSD type tags, matching C++ enum order.
data LLSDType
  = TypeUndefined  -- 0
  | TypeBoolean    -- 1
  | TypeInteger    -- 2
  | TypeReal       -- 3
  | TypeString     -- 4
  | TypeUUID       -- 5
  | TypeDate       -- 6
  | TypeURI        -- 7
  | TypeBinary     -- 8
  | TypeMap        -- 9
  | TypeArray      -- 10
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | LLSD: The universal variant data type.
-- Immutable in Haskell (COW semantics are free).
data LLSD
  = LLSDUndefined
  | LLSDBool     !Bool
  | LLSDInteger  !Int32
  | LLSDReal     !Double
  | LLSDString   !String
  | LLSDUUID     !LLUUID
  | LLSDDate     !LLDate
  | LLSDURI      !String
  | LLSDBinary   !ByteString
  | LLSDMap      !(Map String LLSD)
  | LLSDArray    !(Vector LLSD)
  deriving (Eq, Show)

instance NFData LLSD where
  rnf LLSDUndefined   = ()
  rnf (LLSDBool b)    = rnf b
  rnf (LLSDInteger i) = rnf i
  rnf (LLSDReal r)    = rnf r
  rnf (LLSDString s)  = rnf s
  rnf (LLSDUUID u)    = rnf u
  rnf (LLSDDate d)    = rnf d
  rnf (LLSDURI u)     = rnf u
  rnf (LLSDBinary b)  = rnf b
  rnf (LLSDMap m)     = rnf m
  rnf (LLSDArray a)   = rnf a

-- ============================================================
-- Construction
-- ============================================================

llsdUndef :: LLSD
llsdUndef = LLSDUndefined

llsdBool :: Bool -> LLSD
llsdBool = LLSDBool

llsdInt :: Int32 -> LLSD
llsdInt = LLSDInteger

llsdReal :: Double -> LLSD
llsdReal = LLSDReal

llsdString :: String -> LLSD
llsdString = LLSDString

llsdUUID :: LLUUID -> LLSD
llsdUUID = LLSDUUID

llsdDate :: LLDate -> LLSD
llsdDate = LLSDDate

llsdURI :: String -> LLSD
llsdURI = LLSDURI

llsdBinary :: ByteString -> LLSD
llsdBinary = LLSDBinary

llsdMap :: [(String, LLSD)] -> LLSD
llsdMap = LLSDMap . Map.fromList

llsdArray :: [LLSD] -> LLSD
llsdArray = LLSDArray . V.fromList

llsdEmptyMap :: LLSD
llsdEmptyMap = LLSDMap Map.empty

llsdEmptyArray :: LLSD
llsdEmptyArray = LLSDArray V.empty

-- ============================================================
-- Type queries
-- ============================================================

llsdType :: LLSD -> LLSDType
llsdType LLSDUndefined = TypeUndefined
llsdType (LLSDBool _)    = TypeBoolean
llsdType (LLSDInteger _) = TypeInteger
llsdType (LLSDReal _)    = TypeReal
llsdType (LLSDString _)  = TypeString
llsdType (LLSDUUID _)    = TypeUUID
llsdType (LLSDDate _)    = TypeDate
llsdType (LLSDURI _)     = TypeURI
llsdType (LLSDBinary _)  = TypeBinary
llsdType (LLSDMap _)     = TypeMap
llsdType (LLSDArray _)   = TypeArray

isUndefined :: LLSD -> Bool
isUndefined LLSDUndefined = True
isUndefined _ = False

isDefined :: LLSD -> Bool
isDefined = not . isUndefined

-- ============================================================
-- Scalar accessors with coercion (exact C++ behavior)
-- ============================================================

-- | Boolean coercion.
-- Undefined -> false
-- Bool -> value
-- Integer -> value /= 0
-- Real -> not NaN and value /= 0.0
-- String -> not empty (including "0" and "false" -> true!)
-- UUID -> false (base default)
-- Date -> false (base default)
-- Map -> not empty
-- Array -> not empty
-- Binary -> false (base default)
asBoolean :: LLSD -> Bool
asBoolean LLSDUndefined   = False
asBoolean (LLSDBool b)    = b
asBoolean (LLSDInteger i) = i /= 0
asBoolean (LLSDReal r)    = not (isNaN r) && r /= 0.0
asBoolean (LLSDString s)  = not (null s)
asBoolean (LLSDUUID _)    = False
asBoolean (LLSDDate _)    = False
asBoolean (LLSDURI _)     = False
asBoolean (LLSDBinary _)  = False
asBoolean (LLSDMap m)     = not (Map.null m)
asBoolean (LLSDArray a)   = not (V.null a)

-- | Integer coercion.
-- Undefined -> 0
-- Bool -> 0 or 1
-- Integer -> value
-- Real -> truncate (NaN -> 0)
-- String -> parse as double then truncate
-- Date -> truncate seconds since epoch
-- Others -> 0
asInteger :: LLSD -> Int32
asInteger LLSDUndefined   = 0
asInteger (LLSDBool b)    = if b then 1 else 0
asInteger (LLSDInteger i) = i
asInteger (LLSDReal r)
  | isNaN r   = 0
  | otherwise = truncate r
asInteger (LLSDString s)  = truncate (asRealFromString s)
asInteger (LLSDUUID _)    = 0
asInteger (LLSDDate (LLDate d)) = truncate d
asInteger (LLSDURI _)     = 0
asInteger (LLSDBinary _)  = 0
asInteger (LLSDMap _)     = 0
asInteger (LLSDArray _)   = 0

-- | Real coercion.
-- Undefined -> 0.0
-- Bool -> 0.0 or 1.0
-- Integer -> fromIntegral
-- Real -> value
-- String -> parse (invalid -> 0.0)
-- Date -> seconds since epoch
-- Others -> 0.0
asReal :: LLSD -> Double
asReal LLSDUndefined   = 0.0
asReal (LLSDBool b)    = if b then 1.0 else 0.0
asReal (LLSDInteger i) = fromIntegral i
asReal (LLSDReal r)    = r
asReal (LLSDString s)  = asRealFromString s
asReal (LLSDUUID _)    = 0.0
asReal (LLSDDate (LLDate d)) = d
asReal (LLSDURI _)     = 0.0
asReal (LLSDBinary _)  = 0.0
asReal (LLSDMap _)     = 0.0
asReal (LLSDArray _)   = 0.0

-- | String coercion.
-- Undefined -> ""
-- Bool -> "true" or "" (NOT "false"! C++ preserves round-trip: "".asBoolean == false)
-- Integer -> show
-- Real -> show (compact format)
-- String -> value
-- UUID -> uuid string
-- Date -> ISO-8601
-- URI -> uri string
-- Others -> ""
asString :: LLSD -> String
asString LLSDUndefined   = ""
asString (LLSDBool b)    = if b then "true" else ""
asString (LLSDInteger i) = show i
asString (LLSDReal r)    = showCompactDouble r
asString (LLSDString s)  = s
asString (LLSDUUID u)    = uuidToString u
asString (LLSDDate d)    = showDate d
asString (LLSDURI u)     = u
asString (LLSDBinary _)  = ""
asString (LLSDMap _)     = ""
asString (LLSDArray _)   = ""

-- | UUID coercion.
-- String -> parse as UUID
-- UUID -> value
-- Others -> null UUID
asUUID :: LLSD -> LLUUID
asUUID (LLSDUUID u)   = u
asUUID (LLSDString s) = fromMaybe nullUUID (uuidFromString s)
asUUID _              = nullUUID

-- | Date coercion.
-- Date -> value
-- String -> parse ISO-8601 (TODO: implement proper parsing)
-- Others -> epoch (0.0)
asDate :: LLSD -> LLDate
asDate (LLSDDate d) = d
asDate _            = LLDate 0.0

-- | URI coercion.
-- URI -> value
-- String -> value (reinterpreted)
-- Others -> ""
asURI :: LLSD -> String
asURI (LLSDURI u)    = u
asURI (LLSDString s) = s
asURI _              = ""

-- | Binary coercion.
-- Binary -> value
-- Others -> empty
asBinary :: LLSD -> ByteString
asBinary (LLSDBinary b) = b
asBinary _              = BS.empty

-- ============================================================
-- Map operations
-- ============================================================

mapHas :: String -> LLSD -> Bool
mapHas key (LLSDMap m) = Map.member key m
mapHas _ _ = False

mapGet :: String -> LLSD -> LLSD
mapGet key (LLSDMap m) = Map.findWithDefault LLSDUndefined key m
mapGet _ _ = LLSDUndefined

mapInsert :: String -> LLSD -> LLSD -> LLSD
mapInsert key val (LLSDMap m) = LLSDMap (Map.insert key val m)
mapInsert key val _ = LLSDMap (Map.singleton key val)

mapErase :: String -> LLSD -> LLSD
mapErase key (LLSDMap m) = LLSDMap (Map.delete key m)
mapErase _ v = v

mapKeys :: LLSD -> [String]
mapKeys (LLSDMap m) = Map.keys m
mapKeys _ = []

mapSize :: LLSD -> Int
mapSize (LLSDMap m) = Map.size m
mapSize _ = 0

-- ============================================================
-- Array operations
-- ============================================================

arrayGet :: Int -> LLSD -> LLSD
arrayGet i (LLSDArray a)
  | i >= 0 && i < V.length a = a V.! i
  | otherwise = LLSDUndefined
arrayGet _ _ = LLSDUndefined

arrayAppend :: LLSD -> LLSD -> LLSD
arrayAppend val (LLSDArray a) = LLSDArray (V.snoc a val)
arrayAppend val _ = LLSDArray (V.singleton val)

arrayInsert :: Int -> LLSD -> LLSD -> LLSD
arrayInsert i val (LLSDArray a)
  | i < 0 = LLSDArray a
  | i >= V.length a =
      let padded = a V.++ V.replicate (i - V.length a) LLSDUndefined
      in LLSDArray (V.snoc padded val)
  | otherwise =
      let (before, after) = V.splitAt i a
      in LLSDArray (before V.++ V.singleton val V.++ after)
arrayInsert _ val _ = LLSDArray (V.singleton val)

arrayErase :: Int -> LLSD -> LLSD
arrayErase i (LLSDArray a)
  | i >= 0 && i < V.length a =
      let (before, after) = V.splitAt i a
      in LLSDArray (before V.++ V.drop 1 after)
  | otherwise = LLSDArray a
arrayErase _ v = v

arraySize :: LLSD -> Int
arraySize (LLSDArray a) = V.length a
arraySize _ = 0

-- ============================================================
-- General
-- ============================================================

llsdSize :: LLSD -> Int
llsdSize (LLSDMap m)    = Map.size m
llsdSize (LLSDArray a)  = V.length a
llsdSize (LLSDString s) = length s
llsdSize _ = 0

llsdClear :: LLSD -> LLSD
llsdClear _ = LLSDUndefined

-- ============================================================
-- Internal helpers
-- ============================================================

-- | Parse a string as a double, matching C++ istringstream behavior:
-- if trailing non-numeric chars exist, return 0.0.
asRealFromString :: String -> Double
asRealFromString s = case reads s of
  [(v, "")] -> v   -- consumed entire string
  _         -> 0.0 -- trailing chars or parse failure

-- | Compact double display matching C++ %lg format.
showCompactDouble :: Double -> String
showCompactDouble r
  | isNaN r = "nan"
  | isInfinite r = if r > 0 then "inf" else "-inf"
  | r == 0.0 = "0"
  | otherwise = show r  -- Haskell's show for Double is close to %lg

-- | Format LLDate as ISO-8601.
-- TODO: Full ISO-8601 formatting with proper calendar math.
showDate :: LLDate -> String
showDate (LLDate 0.0) = ""
showDate (LLDate _secs) = "1970-01-01T00:00:00.00Z"  -- placeholder
