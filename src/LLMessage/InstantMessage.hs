{-# LANGUAGE PatternSynonyms #-}
-- | Instant message types and packing.
-- Replaces llinstantmessage.h. IM dialog types and constants.
module LLMessage.InstantMessage
  ( -- * IM dialog types
    EInstantMessage(..)
    -- * Online status
  , pattern IM_ONLINE
  , pattern IM_OFFLINE
    -- * Constants
  , pattern NO_TIMESTAMP
  , pattern IM_TTL
  , pattern EMPTY_BINARY_BUCKET_SIZE
  ) where

import Data.Word (Word8, Word32)
import Data.Int (Int32)

-- | Instant message dialog types.
data EInstantMessage
  = IM_NOTHING_SPECIAL            -- ^ 0
  | IM_MESSAGEBOX                 -- ^ 1
  | IM_GROUP_INVITATION           -- ^ 3
  | IM_INVENTORY_OFFERED          -- ^ 4
  | IM_INVENTORY_ACCEPTED         -- ^ 5
  | IM_INVENTORY_DECLINED         -- ^ 6
  | IM_GROUP_VOTE                 -- ^ 7
  | IM_GROUP_MESSAGE_DEPRECATED   -- ^ 8
  | IM_TASK_INVENTORY_OFFERED     -- ^ 9
  | IM_TASK_INVENTORY_ACCEPTED    -- ^ 10
  | IM_TASK_INVENTORY_DECLINED    -- ^ 11
  | IM_NEW_USER_DEFAULT           -- ^ 12
  | IM_SESSION_INVITE             -- ^ 13
  | IM_SESSION_P2P_INVITE         -- ^ 14
  | IM_SESSION_GROUP_START        -- ^ 15
  | IM_SESSION_CONFERENCE_START   -- ^ 16
  | IM_SESSION_SEND               -- ^ 17
  | IM_SESSION_LEAVE              -- ^ 18
  | IM_FROM_TASK                  -- ^ 19
  | IM_DO_NOT_DISTURB_AUTO_RESPONSE -- ^ 20
  | IM_CONSOLE_AND_CHAT_HISTORY   -- ^ 21
  | IM_LURE_USER                  -- ^ 22
  | IM_LURE_ACCEPTED              -- ^ 23
  | IM_LURE_DECLINED              -- ^ 24
  | IM_GODLIKE_LURE_USER          -- ^ 25
  | IM_TELEPORT_REQUEST           -- ^ 26
  | IM_GROUP_ELECTION_DEPRECATED  -- ^ 27
  | IM_GOTO_URL                   -- ^ 28
  | IM_FROM_TASK_AS_ALERT         -- ^ 31
  | IM_GROUP_NOTICE               -- ^ 32
  | IM_GROUP_NOTICE_INVENTORY_ACCEPTED  -- ^ 33
  | IM_GROUP_NOTICE_INVENTORY_DECLINED  -- ^ 34
  | IM_GROUP_INVITATION_ACCEPT    -- ^ 35
  | IM_GROUP_INVITATION_DECLINE   -- ^ 36
  | IM_GROUP_NOTICE_REQUESTED     -- ^ 37
  | IM_FRIENDSHIP_OFFERED         -- ^ 38
  | IM_FRIENDSHIP_ACCEPTED        -- ^ 39
  | IM_FRIENDSHIP_DECLINED_DEPRECATED -- ^ 40
  | IM_TYPING_START               -- ^ 41
  | IM_TYPING_STOP                -- ^ 42
  deriving (Show, Eq, Ord, Bounded)

-- Manual Enum instance for sparse enum with gaps
instance Enum EInstantMessage where
  fromEnum IM_NOTHING_SPECIAL = 0
  fromEnum IM_MESSAGEBOX = 1
  fromEnum IM_GROUP_INVITATION = 3
  fromEnum IM_INVENTORY_OFFERED = 4
  fromEnum IM_INVENTORY_ACCEPTED = 5
  fromEnum IM_INVENTORY_DECLINED = 6
  fromEnum IM_GROUP_VOTE = 7
  fromEnum IM_GROUP_MESSAGE_DEPRECATED = 8
  fromEnum IM_TASK_INVENTORY_OFFERED = 9
  fromEnum IM_TASK_INVENTORY_ACCEPTED = 10
  fromEnum IM_TASK_INVENTORY_DECLINED = 11
  fromEnum IM_NEW_USER_DEFAULT = 12
  fromEnum IM_SESSION_INVITE = 13
  fromEnum IM_SESSION_P2P_INVITE = 14
  fromEnum IM_SESSION_GROUP_START = 15
  fromEnum IM_SESSION_CONFERENCE_START = 16
  fromEnum IM_SESSION_SEND = 17
  fromEnum IM_SESSION_LEAVE = 18
  fromEnum IM_FROM_TASK = 19
  fromEnum IM_DO_NOT_DISTURB_AUTO_RESPONSE = 20
  fromEnum IM_CONSOLE_AND_CHAT_HISTORY = 21
  fromEnum IM_LURE_USER = 22
  fromEnum IM_LURE_ACCEPTED = 23
  fromEnum IM_LURE_DECLINED = 24
  fromEnum IM_GODLIKE_LURE_USER = 25
  fromEnum IM_TELEPORT_REQUEST = 26
  fromEnum IM_GROUP_ELECTION_DEPRECATED = 27
  fromEnum IM_GOTO_URL = 28
  fromEnum IM_FROM_TASK_AS_ALERT = 31
  fromEnum IM_GROUP_NOTICE = 32
  fromEnum IM_GROUP_NOTICE_INVENTORY_ACCEPTED = 33
  fromEnum IM_GROUP_NOTICE_INVENTORY_DECLINED = 34
  fromEnum IM_GROUP_INVITATION_ACCEPT = 35
  fromEnum IM_GROUP_INVITATION_DECLINE = 36
  fromEnum IM_GROUP_NOTICE_REQUESTED = 37
  fromEnum IM_FRIENDSHIP_OFFERED = 38
  fromEnum IM_FRIENDSHIP_ACCEPTED = 39
  fromEnum IM_FRIENDSHIP_DECLINED_DEPRECATED = 40
  fromEnum IM_TYPING_START = 41
  fromEnum IM_TYPING_STOP = 42

  toEnum 0  = IM_NOTHING_SPECIAL
  toEnum 1  = IM_MESSAGEBOX
  toEnum 3  = IM_GROUP_INVITATION
  toEnum 4  = IM_INVENTORY_OFFERED
  toEnum 5  = IM_INVENTORY_ACCEPTED
  toEnum 6  = IM_INVENTORY_DECLINED
  toEnum 7  = IM_GROUP_VOTE
  toEnum 8  = IM_GROUP_MESSAGE_DEPRECATED
  toEnum 9  = IM_TASK_INVENTORY_OFFERED
  toEnum 10 = IM_TASK_INVENTORY_ACCEPTED
  toEnum 11 = IM_TASK_INVENTORY_DECLINED
  toEnum 12 = IM_NEW_USER_DEFAULT
  toEnum 13 = IM_SESSION_INVITE
  toEnum 14 = IM_SESSION_P2P_INVITE
  toEnum 15 = IM_SESSION_GROUP_START
  toEnum 16 = IM_SESSION_CONFERENCE_START
  toEnum 17 = IM_SESSION_SEND
  toEnum 18 = IM_SESSION_LEAVE
  toEnum 19 = IM_FROM_TASK
  toEnum 20 = IM_DO_NOT_DISTURB_AUTO_RESPONSE
  toEnum 21 = IM_CONSOLE_AND_CHAT_HISTORY
  toEnum 22 = IM_LURE_USER
  toEnum 23 = IM_LURE_ACCEPTED
  toEnum 24 = IM_LURE_DECLINED
  toEnum 25 = IM_GODLIKE_LURE_USER
  toEnum 26 = IM_TELEPORT_REQUEST
  toEnum 27 = IM_GROUP_ELECTION_DEPRECATED
  toEnum 28 = IM_GOTO_URL
  toEnum 31 = IM_FROM_TASK_AS_ALERT
  toEnum 32 = IM_GROUP_NOTICE
  toEnum 33 = IM_GROUP_NOTICE_INVENTORY_ACCEPTED
  toEnum 34 = IM_GROUP_NOTICE_INVENTORY_DECLINED
  toEnum 35 = IM_GROUP_INVITATION_ACCEPT
  toEnum 36 = IM_GROUP_INVITATION_DECLINE
  toEnum 37 = IM_GROUP_NOTICE_REQUESTED
  toEnum 38 = IM_FRIENDSHIP_OFFERED
  toEnum 39 = IM_FRIENDSHIP_ACCEPTED
  toEnum 40 = IM_FRIENDSHIP_DECLINED_DEPRECATED
  toEnum 41 = IM_TYPING_START
  toEnum 42 = IM_TYPING_STOP
  toEnum n  = error $ "Invalid EInstantMessage: " ++ show n

-- Constants
pattern IM_ONLINE :: Word8
pattern IM_ONLINE = 0

pattern IM_OFFLINE :: Word8
pattern IM_OFFLINE = 1

pattern NO_TIMESTAMP :: Word32
pattern NO_TIMESTAMP = 0

pattern IM_TTL :: Int32
pattern IM_TTL = 5

pattern EMPTY_BINARY_BUCKET_SIZE :: Int32
pattern EMPTY_BINARY_BUCKET_SIZE = 1
