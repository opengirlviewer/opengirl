-- | Media on prim surfaces.
-- Replaces llmediaentry.h.
module LLPrimitive.MediaEntry
  ( LLMediaEntry(..)
  , defaultMediaEntry
  , MediaControls(..)
  , pattern MEDIA_PERM_NONE
  , pattern MEDIA_PERM_OWNER
  , pattern MEDIA_PERM_GROUP
  , pattern MEDIA_PERM_ANYONE
  , pattern MEDIA_PERM_ALL
  , pattern MAX_URL_LENGTH
  , pattern MAX_WHITELIST_SIZE
  , pattern MAX_WHITELIST_COUNT
  , pattern MAX_WIDTH_PIXELS
  , pattern MAX_HEIGHT_PIXELS
  ) where

import Data.Word (Word8, Word16, Word32)

-- | Media control style.
data MediaControls
  = MEDIA_STANDARD
  | MEDIA_MINI
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Permission flags.
pattern MEDIA_PERM_NONE :: Word8
pattern MEDIA_PERM_NONE = 0x0
pattern MEDIA_PERM_OWNER :: Word8
pattern MEDIA_PERM_OWNER = 0x1
pattern MEDIA_PERM_GROUP :: Word8
pattern MEDIA_PERM_GROUP = 0x2
pattern MEDIA_PERM_ANYONE :: Word8
pattern MEDIA_PERM_ANYONE = 0x4
pattern MEDIA_PERM_ALL :: Word8
pattern MEDIA_PERM_ALL = 0x7

-- | Size limits.
pattern MAX_URL_LENGTH :: Word32
pattern MAX_URL_LENGTH = 1024
pattern MAX_WHITELIST_SIZE :: Word32
pattern MAX_WHITELIST_SIZE = 1024
pattern MAX_WHITELIST_COUNT :: Word32
pattern MAX_WHITELIST_COUNT = 64
pattern MAX_WIDTH_PIXELS :: Word16
pattern MAX_WIDTH_PIXELS = 2048
pattern MAX_HEIGHT_PIXELS :: Word16
pattern MAX_HEIGHT_PIXELS = 2048

-- | Media entry state for a single face.
data LLMediaEntry = LLMediaEntry
  { meAltImageEnable    :: !Bool
  , meAutoLoop          :: !Bool
  , meAutoPlay          :: !Bool
  , meAutoScale         :: !Bool
  , meAutoZoom          :: !Bool
  , meFirstClickInteract :: !Bool
  , meWhiteListEnable   :: !Bool
  , meControls          :: !MediaControls
  , meCurrentURL        :: !String
  , meHomeURL           :: !String
  , meWidthPixels       :: !Word16
  , meHeightPixels      :: !Word16
  , meWhiteList         :: ![String]
  , mePermsInteract     :: !Word8
  , mePermsControl      :: !Word8
  } deriving (Show, Eq)

-- | Default media entry.
defaultMediaEntry :: LLMediaEntry
defaultMediaEntry = LLMediaEntry
  { meAltImageEnable    = False
  , meAutoLoop          = False
  , meAutoPlay          = False
  , meAutoScale         = False
  , meAutoZoom          = False
  , meFirstClickInteract = False
  , meWhiteListEnable   = False
  , meControls          = MEDIA_STANDARD
  , meCurrentURL        = ""
  , meHomeURL           = ""
  , meWidthPixels       = 0
  , meHeightPixels      = 0
  , meWhiteList         = []
  , mePermsInteract     = MEDIA_PERM_ALL
  , mePermsControl      = MEDIA_PERM_ALL
  }
