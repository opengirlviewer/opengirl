{-# LANGUAGE PatternSynonyms #-}
-- | LLMessageTemplate replacement — message template definitions for the SL UDP protocol.
-- Replaces llmessagetemplate.h + llmsgvariabletype.h.
-- Defines message structure: templates contain blocks which contain variables.
module LLMessage.MessageTemplate
  ( -- * Variable types
    MsgVariableType(..)
    -- * Block types
  , MsgBlockType(..)
    -- * Message frequency
  , MsgFrequency(..)
  , msgFrequencyBytes
    -- * Trust level
  , MsgTrust(..)
    -- * Encoding
  , MsgEncoding(..)
    -- * Deprecation status
  , MsgDeprecation(..)
    -- * Template definitions
  , MessageVariable(..)
  , MessageBlock(..)
  , MessageTemplate(..)
    -- * Template construction
  , newMessageVariable
  , newMessageBlock
  , newMessageTemplate
  , addVariableToBlock
  , addBlockToTemplate
    -- * Template lookup
  , blockGetVariable
  , templateGetBlock
    -- * Constants
  , pattern NET_BUFFER_SIZE
  , pattern MTUBYTES
  , pattern MAX_MESSAGE_NUMBER_HIGH
  , pattern MAX_MESSAGE_NUMBER_MEDIUM
  , pattern MAX_MESSAGE_NUMBER_LOW
  ) where

import Data.Word (Word32)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map

-- ============================================================
-- Variable type enum (from llmsgvariabletype.h)
-- ============================================================

-- | Message variable types — determines encoding and size of each field.
data MsgVariableType
  = MVT_NULL
  | MVT_FIXED
  | MVT_VARIABLE
  | MVT_U8
  | MVT_U16
  | MVT_U32
  | MVT_U64
  | MVT_S8
  | MVT_S16
  | MVT_S32
  | MVT_S64
  | MVT_F32
  | MVT_F64
  | MVT_LLVector3
  | MVT_LLVector3d
  | MVT_LLVector4
  | MVT_LLQuaternion
  | MVT_LLUUID
  | MVT_BOOL
  | MVT_IP_ADDR
  | MVT_IP_PORT
  | MVT_U16Vec3
  | MVT_U16Quat
  | MVT_S16Array
  | MVT_EOL
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Block type enum
-- ============================================================

-- | How many instances of this block appear in a message.
data MsgBlockType
  = MBT_NULL
  | MBT_SINGLE      -- ^ Exactly one block
  | MBT_MULTIPLE    -- ^ Fixed N blocks (specified in template)
  | MBT_VARIABLE    -- ^ Variable count (prefixed by U8 count in packet)
  | MBT_EOF
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Message frequency enum
-- ============================================================

-- | Message frequency — determines message number encoding size.
data MsgFrequency
  = MFT_NULL     -- ^ Not set
  | MFT_HIGH     -- ^ 1 byte message number (0x01-0xFE)
  | MFT_MEDIUM   -- ^ 2 byte message number (0xFF01-0xFFFE)
  | MFT_LOW      -- ^ 4 byte message number (0xFFFF0001-0xFFFFFFFE)
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Number of bytes used to encode the message number at this frequency.
msgFrequencyBytes :: MsgFrequency -> Int
msgFrequencyBytes MFT_NULL   = 0
msgFrequencyBytes MFT_HIGH   = 1
msgFrequencyBytes MFT_MEDIUM = 2
msgFrequencyBytes MFT_LOW    = 4

-- ============================================================
-- Trust level
-- ============================================================

-- | Whether a message is trusted (from sim) or not (from viewer).
data MsgTrust
  = MT_TRUST
  | MT_NOTRUST
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Encoding
-- ============================================================

-- | Message encoding method.
data MsgEncoding
  = ME_UNENCODED
  | ME_ZEROCODED
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Deprecation status
-- ============================================================

-- | Deprecation level for a message template.
data MsgDeprecation
  = MD_NOTDEPRECATED
  | MD_UDPDEPRECATED
  | MD_UDPBLACKLISTED
  | MD_DEPRECATED
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Constants
-- ============================================================

pattern NET_BUFFER_SIZE :: Int
pattern NET_BUFFER_SIZE = 0x2000  -- 8192

pattern MTUBYTES :: Int
pattern MTUBYTES = 1200

pattern MAX_MESSAGE_NUMBER_HIGH :: Word32
pattern MAX_MESSAGE_NUMBER_HIGH = 0xFE

pattern MAX_MESSAGE_NUMBER_MEDIUM :: Word32
pattern MAX_MESSAGE_NUMBER_MEDIUM = 0xFFFE

pattern MAX_MESSAGE_NUMBER_LOW :: Word32
pattern MAX_MESSAGE_NUMBER_LOW = 0xFFFFFFFE

-- ============================================================
-- Template definitions (pure data)
-- ============================================================

-- | Variable definition within a block template.
data MessageVariable = MessageVariable
  { mvName :: !String
  , mvType :: !MsgVariableType
  , mvSize :: !Int32             -- ^ Size in bytes (-1 for variable)
  } deriving (Show, Eq)

-- | Block definition within a message template.
data MessageBlock = MessageBlock
  { mbName      :: !String
  , mbType      :: !MsgBlockType
  , mbNumber    :: !Int32        -- ^ Block count for MBT_MULTIPLE
  , mbVariables :: !(Map.Map String MessageVariable)
  , mbTotalSize :: !Int32        -- ^ Total fixed size of this block
  } deriving (Show, Eq)

-- | Message template — defines the structure of one message type.
data MessageTemplate = MessageTemplate
  { mtName          :: !String
  , mtMessageNumber :: !Word32
  , mtFrequency     :: !MsgFrequency
  , mtTrust         :: !MsgTrust
  , mtEncoding      :: !MsgEncoding
  , mtDeprecation   :: !MsgDeprecation
  , mtBlocks        :: !(Map.Map String MessageBlock)
  , mtTotalSize     :: !Int32
  , mtBanTrusted    :: !Bool
  , mtBanUntrusted  :: !Bool
  } deriving (Show, Eq)

-- ============================================================
-- Construction
-- ============================================================

-- | Create a new message variable definition.
newMessageVariable :: String -> MsgVariableType -> Int32 -> MessageVariable
newMessageVariable = MessageVariable

-- | Create a new block definition.
newMessageBlock :: String -> MsgBlockType -> Int32 -> MessageBlock
newMessageBlock name btype num = MessageBlock
  { mbName = name
  , mbType = btype
  , mbNumber = num
  , mbVariables = Map.empty
  , mbTotalSize = 0
  }

-- | Create a new message template.
newMessageTemplate :: String -> Word32 -> MsgFrequency -> MessageTemplate
newMessageTemplate name num freq = MessageTemplate
  { mtName = name
  , mtMessageNumber = num
  , mtFrequency = freq
  , mtTrust = MT_NOTRUST
  , mtEncoding = ME_UNENCODED
  , mtDeprecation = MD_NOTDEPRECATED
  , mtBlocks = Map.empty
  , mtTotalSize = 0
  , mtBanTrusted = False
  , mtBanUntrusted = False
  }

-- | Add a variable to a block definition.
addVariableToBlock :: MessageBlock -> MessageVariable -> MessageBlock
addVariableToBlock blk var = blk
  { mbVariables = Map.insert (mvName var) var (mbVariables blk)
  , mbTotalSize = mbTotalSize blk + mvSize var
  }

-- | Add a block to a message template.
addBlockToTemplate :: MessageTemplate -> MessageBlock -> MessageTemplate
addBlockToTemplate tpl blk = tpl
  { mtBlocks = Map.insert (mbName blk) blk (mtBlocks tpl)
  , mtTotalSize = mtTotalSize tpl + mbTotalSize blk
  }

-- ============================================================
-- Lookup
-- ============================================================

-- | Look up a variable in a block.
blockGetVariable :: MessageBlock -> String -> Maybe MessageVariable
blockGetVariable blk name = Map.lookup name (mbVariables blk)

-- | Look up a block in a template.
templateGetBlock :: MessageTemplate -> String -> Maybe MessageBlock
templateGetBlock tpl name = Map.lookup name (mtBlocks tpl)
