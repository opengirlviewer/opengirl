{-# LANGUAGE PatternSynonyms #-}
-- | LLAssetType replacement (17 includers).
-- Asset type enumeration with exact numeric codes for FFI compatibility.
module LLCommon.AssetType
  ( -- * Asset type
    LLAssetType
  , pattern AT_TEXTURE, pattern AT_SOUND, pattern AT_CALLINGCARD
  , pattern AT_LANDMARK, pattern AT_SCRIPT, pattern AT_CLOTHING
  , pattern AT_OBJECT, pattern AT_NOTECARD, pattern AT_CATEGORY
  , pattern AT_LSL_TEXT, pattern AT_LSL_BYTECODE, pattern AT_TEXTURE_TGA
  , pattern AT_BODYPART, pattern AT_SOUND_WAV, pattern AT_IMAGE_TGA
  , pattern AT_IMAGE_JPEG, pattern AT_ANIMATION, pattern AT_GESTURE
  , pattern AT_SIMSTATE, pattern AT_LINK, pattern AT_LINK_FOLDER
  , pattern AT_MARKETPLACE_FOLDER, pattern AT_WIDGET, pattern AT_PERSON
  , pattern AT_MESH
  , pattern AT_RESERVED_1, pattern AT_RESERVED_2, pattern AT_RESERVED_3
  , pattern AT_RESERVED_4, pattern AT_RESERVED_5, pattern AT_RESERVED_6
  , pattern AT_SETTINGS, pattern AT_MATERIAL
  , pattern AT_GLTF, pattern AT_GLTF_BIN
  , pattern AT_COUNT, pattern AT_UNKNOWN, pattern AT_NONE

    -- * Lookup functions
  , assetTypeName, assetTypeFromName
  , assetTypeHumanReadable
  , canLink, isLinkType
  ) where

import Data.Int (Int8)

-- | Asset type enum — stored as Int8 to match C++ EType (which fits in S8).
-- Uses -1 for AT_NONE, 255 for AT_UNKNOWN.
type LLAssetType = Int8

-- Note: Using Int8. AT_UNKNOWN = 255 wraps to -1 in signed, but we store
-- it as the pattern value. For FFI we'll cast appropriately.

pattern AT_TEXTURE, AT_SOUND, AT_CALLINGCARD, AT_LANDMARK :: LLAssetType
pattern AT_TEXTURE     = 0
pattern AT_SOUND       = 1
pattern AT_CALLINGCARD = 2
pattern AT_LANDMARK    = 3

pattern AT_SCRIPT, AT_CLOTHING, AT_OBJECT, AT_NOTECARD :: LLAssetType
pattern AT_SCRIPT   = 4
pattern AT_CLOTHING = 5
pattern AT_OBJECT   = 6
pattern AT_NOTECARD = 7

pattern AT_CATEGORY :: LLAssetType
pattern AT_CATEGORY = 8

pattern AT_LSL_TEXT, AT_LSL_BYTECODE, AT_TEXTURE_TGA, AT_BODYPART :: LLAssetType
pattern AT_LSL_TEXT     = 10
pattern AT_LSL_BYTECODE = 11
pattern AT_TEXTURE_TGA  = 12
pattern AT_BODYPART     = 13

pattern AT_SOUND_WAV, AT_IMAGE_TGA, AT_IMAGE_JPEG :: LLAssetType
pattern AT_SOUND_WAV  = 17
pattern AT_IMAGE_TGA  = 18
pattern AT_IMAGE_JPEG = 19

pattern AT_ANIMATION, AT_GESTURE, AT_SIMSTATE :: LLAssetType
pattern AT_ANIMATION = 20
pattern AT_GESTURE   = 21
pattern AT_SIMSTATE  = 22

pattern AT_LINK, AT_LINK_FOLDER, AT_MARKETPLACE_FOLDER :: LLAssetType
pattern AT_LINK              = 24
pattern AT_LINK_FOLDER       = 25
pattern AT_MARKETPLACE_FOLDER = 26

pattern AT_WIDGET :: LLAssetType
pattern AT_WIDGET = 40

pattern AT_PERSON :: LLAssetType
pattern AT_PERSON = 45

pattern AT_MESH :: LLAssetType
pattern AT_MESH = 49

pattern AT_RESERVED_1, AT_RESERVED_2, AT_RESERVED_3 :: LLAssetType
pattern AT_RESERVED_1 = 50
pattern AT_RESERVED_2 = 51
pattern AT_RESERVED_3 = 52

pattern AT_RESERVED_4, AT_RESERVED_5, AT_RESERVED_6 :: LLAssetType
pattern AT_RESERVED_4 = 53
pattern AT_RESERVED_5 = 54
pattern AT_RESERVED_6 = 55

pattern AT_SETTINGS, AT_MATERIAL :: LLAssetType
pattern AT_SETTINGS = 56
pattern AT_MATERIAL = 57

pattern AT_GLTF, AT_GLTF_BIN :: LLAssetType
pattern AT_GLTF     = 58
pattern AT_GLTF_BIN = 59

pattern AT_COUNT :: LLAssetType
pattern AT_COUNT = 60

pattern AT_NONE :: LLAssetType
pattern AT_NONE = -1

-- AT_UNKNOWN is 255 in unsigned, but -1 would clash with AT_NONE in Int8.
-- In C++ it's stored as S8 value of -1 for AT_NONE and casted from 255 for AT_UNKNOWN.
-- We use a distinct pattern by using the wrapped value.
pattern AT_UNKNOWN :: LLAssetType
pattern AT_UNKNOWN = -127  -- placeholder; in FFI we use Word8(255)

-- | Machine-readable name for asset type.
assetTypeName :: LLAssetType -> String
assetTypeName AT_TEXTURE     = "texture"
assetTypeName AT_SOUND       = "sound"
assetTypeName AT_CALLINGCARD = "callingcard"
assetTypeName AT_LANDMARK    = "landmark"
assetTypeName AT_SCRIPT      = "script"
assetTypeName AT_CLOTHING    = "clothing"
assetTypeName AT_OBJECT      = "object"
assetTypeName AT_NOTECARD    = "notecard"
assetTypeName AT_CATEGORY    = "category"
assetTypeName AT_LSL_TEXT     = "lsltext"
assetTypeName AT_LSL_BYTECODE = "lslbyte"
assetTypeName AT_TEXTURE_TGA  = "txtr_tga"
assetTypeName AT_BODYPART     = "bodypart"
assetTypeName AT_SOUND_WAV    = "snd_wav"
assetTypeName AT_IMAGE_TGA    = "img_tga"
assetTypeName AT_IMAGE_JPEG   = "img_jpeg"
assetTypeName AT_ANIMATION    = "animatn"
assetTypeName AT_GESTURE      = "gesture"
assetTypeName AT_SIMSTATE     = "simstate"
assetTypeName AT_LINK         = "link"
assetTypeName AT_LINK_FOLDER  = "link_f"
assetTypeName AT_MARKETPLACE_FOLDER = "market_f"
assetTypeName AT_WIDGET       = "widget"
assetTypeName AT_PERSON       = "person"
assetTypeName AT_MESH         = "mesh"
assetTypeName AT_SETTINGS     = "settings"
assetTypeName AT_MATERIAL     = "material"
assetTypeName AT_GLTF         = "gltf"
assetTypeName AT_GLTF_BIN     = "gltf_bin"
assetTypeName _               = "unknown"

-- | Parse machine-readable name to asset type.
assetTypeFromName :: String -> LLAssetType
assetTypeFromName "texture"    = AT_TEXTURE
assetTypeFromName "sound"      = AT_SOUND
assetTypeFromName "callingcard" = AT_CALLINGCARD
assetTypeFromName "landmark"   = AT_LANDMARK
assetTypeFromName "script"     = AT_SCRIPT
assetTypeFromName "clothing"   = AT_CLOTHING
assetTypeFromName "object"     = AT_OBJECT
assetTypeFromName "notecard"   = AT_NOTECARD
assetTypeFromName "category"   = AT_CATEGORY
assetTypeFromName "lsltext"    = AT_LSL_TEXT
assetTypeFromName "lslbyte"    = AT_LSL_BYTECODE
assetTypeFromName "txtr_tga"   = AT_TEXTURE_TGA
assetTypeFromName "bodypart"   = AT_BODYPART
assetTypeFromName "snd_wav"    = AT_SOUND_WAV
assetTypeFromName "img_tga"    = AT_IMAGE_TGA
assetTypeFromName "img_jpeg"   = AT_IMAGE_JPEG
assetTypeFromName "animatn"    = AT_ANIMATION
assetTypeFromName "gesture"    = AT_GESTURE
assetTypeFromName "simstate"   = AT_SIMSTATE
assetTypeFromName "link"       = AT_LINK
assetTypeFromName "link_f"     = AT_LINK_FOLDER
assetTypeFromName "market_f"   = AT_MARKETPLACE_FOLDER
assetTypeFromName "widget"     = AT_WIDGET
assetTypeFromName "person"     = AT_PERSON
assetTypeFromName "mesh"       = AT_MESH
assetTypeFromName "settings"   = AT_SETTINGS
assetTypeFromName "material"   = AT_MATERIAL
assetTypeFromName "gltf"       = AT_GLTF
assetTypeFromName "gltf_bin"   = AT_GLTF_BIN
assetTypeFromName _            = AT_NONE

-- | Human-readable name.
assetTypeHumanReadable :: LLAssetType -> String
assetTypeHumanReadable AT_TEXTURE     = "texture"
assetTypeHumanReadable AT_SOUND       = "sound"
assetTypeHumanReadable AT_CALLINGCARD = "calling card"
assetTypeHumanReadable AT_LANDMARK    = "landmark"
assetTypeHumanReadable AT_CLOTHING    = "clothing"
assetTypeHumanReadable AT_OBJECT      = "object"
assetTypeHumanReadable AT_NOTECARD    = "note card"
assetTypeHumanReadable AT_BODYPART    = "body part"
assetTypeHumanReadable AT_ANIMATION   = "animation"
assetTypeHumanReadable AT_GESTURE     = "gesture"
assetTypeHumanReadable AT_MESH        = "mesh"
assetTypeHumanReadable AT_SETTINGS    = "settings"
assetTypeHumanReadable AT_MATERIAL    = "material"
assetTypeHumanReadable t              = assetTypeName t

-- | Can this asset type be linked?
canLink :: LLAssetType -> Bool
canLink AT_LINK        = False  -- can't link to a link
canLink AT_LINK_FOLDER = False
canLink AT_CATEGORY    = False
canLink AT_NONE        = False
canLink _              = True

-- | Is this a link type?
isLinkType :: LLAssetType -> Bool
isLinkType AT_LINK        = True
isLinkType AT_LINK_FOLDER = True
isLinkType _              = False
