{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Shared types for the llfilesystem replacement.
--
-- Provides ELLPath (abstract path enumeration), asset types,
-- file modes, and a placeholder UUID type pending llcommon.

module FSTypes
  ( -- * Abstract path types
    ELLPath(..)
  , allPaths

    -- * Asset types (from llassettype.h)
  , AssetType(..)
  , assetTypeToExt

    -- * File modes
  , FileMode(..)

    -- * UUID placeholder (pending llcommon)
  , UUID(..)
  , nullUUID
  , uuidToString
  , uuidFromString

    -- * Skin constraint
  , SkinConstraint(..)

    -- * Forbidden characters
  , forbiddenFileChars
  , scrubFileName
  ) where

import Data.Char (isHexDigit, toLower)
import Data.Word (Word8)
import qualified Data.ByteString as BS

------------------------------------------------------------------------
-- ELLPath — abstract path enumeration
------------------------------------------------------------------------

-- | Abstract path types used by getExpandedFilename.
-- Each maps to a configured base directory.
data ELLPath
  = LL_PATH_NONE
  | LL_PATH_USER_SETTINGS
  | LL_PATH_APP_SETTINGS
  | LL_PATH_PER_SL_ACCOUNT
  | LL_PATH_CACHE
  | LL_PATH_CHARACTER
  | LL_PATH_HELP
  | LL_PATH_LOGS
  | LL_PATH_TEMP
  | LL_PATH_SKINS
  | LL_PATH_TOP_SKIN
  | LL_PATH_CHAT_LOGS
  | LL_PATH_PER_ACCOUNT_CHAT_LOGS
  | LL_PATH_USER_SKIN
  | LL_PATH_LOCAL_ASSETS
  | LL_PATH_EXECUTABLE
  | LL_PATH_DEFAULT_SKIN
  | LL_PATH_FONTS
  | LL_PATH_DUMP
  | LL_PATH_TOP_SKINTHEME
  | LL_PATH_FS_RESOURCES
  | LL_PATH_FS_SOUND_CACHE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | All ELLPath values for iteration.
allPaths :: [ELLPath]
allPaths = [minBound .. maxBound]

------------------------------------------------------------------------
-- Asset types
------------------------------------------------------------------------

-- | SL asset types (subset used by llfilesystem).
data AssetType
  = AT_TEXTURE
  | AT_SOUND
  | AT_CALLINGCARD
  | AT_LANDMARK
  | AT_SCRIPT
  | AT_CLOTHING
  | AT_OBJECT
  | AT_NOTECARD
  | AT_CATEGORY
  | AT_LSL_TEXT
  | AT_LSL_BYTECODE
  | AT_TEXTURE_TGA
  | AT_BODYPART
  | AT_SOUND_WAV
  | AT_IMAGE_TGA
  | AT_IMAGE_JPEG
  | AT_ANIMATION
  | AT_GESTURE
  | AT_SIMSTATE
  | AT_MESH
  | AT_WIDGET
  | AT_PERSON
  | AT_SETTINGS
  | AT_MATERIAL
  | AT_GLTF
  | AT_GLTF_BIN
  | AT_UNKNOWN
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Map asset type to file extension used in the disk cache.
assetTypeToExt :: AssetType -> String
assetTypeToExt AT_TEXTURE       = ".j2c"
assetTypeToExt AT_SOUND         = ".ogg"
assetTypeToExt AT_CALLINGCARD   = ".callingcard"
assetTypeToExt AT_LANDMARK      = ".landmark"
assetTypeToExt AT_SCRIPT        = ".lso"
assetTypeToExt AT_CLOTHING      = ".clothing"
assetTypeToExt AT_OBJECT        = ".object"
assetTypeToExt AT_NOTECARD      = ".notecard"
assetTypeToExt AT_CATEGORY      = ".category"
assetTypeToExt AT_LSL_TEXT      = ".lsl"
assetTypeToExt AT_LSL_BYTECODE  = ".lso2"
assetTypeToExt AT_TEXTURE_TGA   = ".tga"
assetTypeToExt AT_BODYPART      = ".bodypart"
assetTypeToExt AT_SOUND_WAV     = ".wav"
assetTypeToExt AT_IMAGE_TGA     = ".tga"
assetTypeToExt AT_IMAGE_JPEG    = ".jpg"
assetTypeToExt AT_ANIMATION     = ".animatn"
assetTypeToExt AT_GESTURE       = ".gesture"
assetTypeToExt AT_SIMSTATE      = ".simstate"
assetTypeToExt AT_MESH          = ".mesh"
assetTypeToExt AT_WIDGET        = ".widget"
assetTypeToExt AT_PERSON        = ".person"
assetTypeToExt AT_SETTINGS      = ".settings"
assetTypeToExt AT_MATERIAL      = ".material"
assetTypeToExt AT_GLTF          = ".gltf"
assetTypeToExt AT_GLTF_BIN      = ".bin"
assetTypeToExt AT_UNKNOWN       = ".unknown"

------------------------------------------------------------------------
-- File modes
------------------------------------------------------------------------

-- | File access modes for LLFileSystem.
data FileMode
  = FM_READ
  | FM_WRITE
  | FM_READ_WRITE
  | FM_APPEND
  deriving (Show, Eq, Ord, Enum, Bounded)

------------------------------------------------------------------------
-- UUID placeholder
------------------------------------------------------------------------

-- | Placeholder UUID type — 16 bytes.
-- Will be replaced by llcommon's LLUUID when that library lands.
newtype UUID = UUID { uuidBytes :: BS.ByteString }
  deriving (Eq, Ord)

instance Show UUID where
  show = uuidToString

-- | The null UUID (all zeros).
nullUUID :: UUID
nullUUID = UUID (BS.replicate 16 0)

-- | Convert UUID to standard string form: 8-4-4-4-12 hex.
uuidToString :: UUID -> String
uuidToString (UUID bs)
  | BS.length bs /= 16 = "00000000-0000-0000-0000-000000000000"
  | otherwise =
      let hex = concatMap byteToHex (BS.unpack bs)
      in take 8 hex ++ "-"
         ++ take 4 (drop 8 hex) ++ "-"
         ++ take 4 (drop 12 hex) ++ "-"
         ++ take 4 (drop 16 hex) ++ "-"
         ++ drop 20 hex

byteToHex :: Word8 -> String
byteToHex b =
  let hi = b `div` 16
      lo = b `mod` 16
      toHexChar n
        | n < 10    = toEnum (fromIntegral n + fromEnum '0')
        | otherwise = toEnum (fromIntegral n - 10 + fromEnum 'a')
  in [toHexChar hi, toHexChar lo]

-- | Parse UUID from standard string form.
-- Returns nullUUID on parse failure.
uuidFromString :: String -> UUID
uuidFromString s =
  let hexOnly = filter isHexDigit (map toLower s)
  in if length hexOnly /= 32
     then nullUUID
     else UUID (BS.pack (parseHexPairs hexOnly))

parseHexPairs :: String -> [Word8]
parseHexPairs [] = []
parseHexPairs [_] = []
parseHexPairs (a:b:rest) = hexToByte a b : parseHexPairs rest

hexToByte :: Char -> Char -> Word8
hexToByte hi lo = hexVal hi * 16 + hexVal lo

hexVal :: Char -> Word8
hexVal c
  | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
  | c >= 'a' && c <= 'f' = fromIntegral (fromEnum c - fromEnum 'a' + 10)
  | c >= 'A' && c <= 'F' = fromIntegral (fromEnum c - fromEnum 'A' + 10)
  | otherwise             = 0

------------------------------------------------------------------------
-- Skin constraint
------------------------------------------------------------------------

-- | Constraint for skin file lookup.
data SkinConstraint
  = CURRENT_SKIN
  | ALL_SKINS
  deriving (Show, Eq, Ord, Enum, Bounded)

------------------------------------------------------------------------
-- Filename scrubbing
------------------------------------------------------------------------

-- | Characters forbidden in filenames (matching LL's list).
forbiddenFileChars :: String
forbiddenFileChars = "\\/:*?\"<>|"

-- | Remove forbidden characters from a filename.
scrubFileName :: String -> String
scrubFileName = filter (`notElem` forbiddenFileChars)
