-- | LLNameValue replacement — SL name-value pair system.
-- Used for avatar first/last name, attachment points, sit positions.
-- Replaces llnamevalue.h.
module LLMessage.NameValue
  ( NameValueType(..)
  , NameValueClass(..)
  , NameValueSendto(..)
  , NameValue(..)
  , NameValueData(..)
  , parseNameValue
  , nameValueToString
  , nvTypeString
  , nvClassString
  , nvSendtoString
  , nvTypeFromString
  , nvClassFromString
  , nvSendtoFromString
  ) where

import Data.Word (Word32, Word64)
import Data.Char (isSpace)
import Data.List (intercalate)

-- | Name-value data types matching C++ ENameValueType.
data NameValueType
  = NVT_NULL
  | NVT_STRING
  | NVT_F32
  | NVT_S32
  | NVT_VEC3
  | NVT_U32
  | NVT_CAMERA    -- deprecated
  | NVT_ASSET
  | NVT_U64
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Name-value access class matching C++ ENameValueClass.
data NameValueClass
  = NVC_NULL
  | NVC_READ_ONLY
  | NVC_READ_WRITE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Name-value send target matching C++ ENameValueSendto.
data NameValueSendto
  = NVS_NULL
  | NVS_SIM
  | NVS_DATA_SIM
  | NVS_SIM_VIEWER
  | NVS_DATA_SIM_VIEWER
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Name-value data union.
data NameValueData
  = NVDNull
  | NVDString !String
  | NVDF32 !Float
  | NVDS32 !Int
  | NVDVec3 !Float !Float !Float
  | NVDU32 !Word32
  | NVDU64 !Word64
  | NVDAsset !String
  deriving (Show, Eq)

-- | A complete name-value pair.
data NameValue = NameValue
  { nvName    :: !String
  , nvType    :: !NameValueType
  , nvClass   :: !NameValueClass
  , nvSendto  :: !NameValueSendto
  , nvData    :: !NameValueData
  } deriving (Show, Eq)

-- | Type name strings matching C++ NameValueTypeStrings.
nvTypeString :: NameValueType -> String
nvTypeString NVT_NULL   = "NULL"
nvTypeString NVT_STRING = "STRING"
nvTypeString NVT_F32    = "F32"
nvTypeString NVT_S32    = "S32"
nvTypeString NVT_VEC3   = "VEC3"
nvTypeString NVT_U32    = "U32"
nvTypeString NVT_CAMERA = "CAMERA"
nvTypeString NVT_ASSET  = "ASSET"
nvTypeString NVT_U64    = "U64"

nvTypeFromString :: String -> NameValueType
nvTypeFromString "STRING" = NVT_STRING
nvTypeFromString "F32"    = NVT_F32
nvTypeFromString "S32"    = NVT_S32
nvTypeFromString "VEC3"   = NVT_VEC3
nvTypeFromString "U32"    = NVT_U32
nvTypeFromString "CAMERA" = NVT_CAMERA
nvTypeFromString "ASSET"  = NVT_ASSET
nvTypeFromString "U64"    = NVT_U64
nvTypeFromString _        = NVT_NULL

-- | Class name strings matching C++ NameValueClassStrings.
nvClassString :: NameValueClass -> String
nvClassString NVC_NULL       = "NULL"
nvClassString NVC_READ_ONLY  = "R"
nvClassString NVC_READ_WRITE = "RW"

nvClassFromString :: String -> NameValueClass
nvClassFromString "R"    = NVC_READ_ONLY
nvClassFromString "RW"   = NVC_READ_WRITE
nvClassFromString "READ_ONLY"  = NVC_READ_ONLY
nvClassFromString "READ_WRITE" = NVC_READ_WRITE
nvClassFromString _      = NVC_NULL

-- | Sendto name strings matching C++ NameValueSendtoStrings.
nvSendtoString :: NameValueSendto -> String
nvSendtoString NVS_NULL           = "NULL"
nvSendtoString NVS_SIM            = "S"
nvSendtoString NVS_DATA_SIM       = "DS"
nvSendtoString NVS_SIM_VIEWER     = "SV"
nvSendtoString NVS_DATA_SIM_VIEWER = "DSV"

nvSendtoFromString :: String -> NameValueSendto
nvSendtoFromString "S"   = NVS_SIM
nvSendtoFromString "SIM" = NVS_SIM
nvSendtoFromString "DS"  = NVS_DATA_SIM
nvSendtoFromString "SV"  = NVS_SIM_VIEWER
nvSendtoFromString "DSV" = NVS_DATA_SIM_VIEWER
nvSendtoFromString _     = NVS_NULL

-- | Parse a name-value string: "Name TYPE CLASS SENDTO = Value"
parseNameValue :: String -> Maybe NameValue
parseNameValue s = case words namePart of
  [n, t, c, st] -> Just NameValue
    { nvName = n
    , nvType = nvTypeFromString t
    , nvClass = nvClassFromString c
    , nvSendto = nvSendtoFromString st
    , nvData = parseData (nvTypeFromString t) valPart
    }
  [n, t, c] -> Just NameValue
    { nvName = n
    , nvType = nvTypeFromString t
    , nvClass = nvClassFromString c
    , nvSendto = NVS_NULL
    , nvData = parseData (nvTypeFromString t) valPart
    }
  _ -> Nothing
  where
    (namePart, rest) = break (== '=') s
    valPart = case rest of
      ('=':v) -> dropWhile isSpace v
      _       -> ""

parseData :: NameValueType -> String -> NameValueData
parseData NVT_STRING v = NVDString v
parseData NVT_ASSET  v = NVDAsset v
parseData NVT_F32    v = case reads v of
  ((f,_):_) -> NVDF32 f
  _         -> NVDF32 0
parseData NVT_S32    v = case reads v of
  ((i,_):_) -> NVDS32 i
  _         -> NVDS32 0
parseData NVT_U32    v = case reads v of
  ((i,_):_) -> NVDU32 i
  _         -> NVDU32 0
parseData NVT_U64    v = case reads v of
  ((i,_):_) -> NVDU64 i
  _         -> NVDU64 0
parseData NVT_VEC3   v = case words v of
  [x, y, z] -> case (reads x, reads y, reads z) of
    (((fx,_):_), ((fy,_):_), ((fz,_):_)) -> NVDVec3 fx fy fz
    _ -> NVDVec3 0 0 0
  _ -> NVDVec3 0 0 0
parseData _ _ = NVDNull

-- | Format a name-value as a string.
nameValueToString :: NameValue -> String
nameValueToString nv = unwords
  [ nvName nv
  , nvTypeString (nvType nv)
  , nvClassString (nvClass nv)
  , nvSendtoString (nvSendto nv)
  ] ++ " = " ++ dataToString (nvData nv)

dataToString :: NameValueData -> String
dataToString NVDNull           = ""
dataToString (NVDString s)     = s
dataToString (NVDAsset s)      = s
dataToString (NVDF32 f)        = show f
dataToString (NVDS32 i)        = show i
dataToString (NVDU32 w)        = show w
dataToString (NVDU64 w)        = show w
dataToString (NVDVec3 x y z)   = unwords [show x, show y, show z]
