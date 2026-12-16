{-# LANGUAGE PatternSynonyms #-}
-- | Message configuration — live file handling for messaging.
-- Replaces llmessageconfig.h. Server message flavor negotiation.
module LLMessage.MessageConfig
  ( -- * Types
    MessageFlavor(..)
  , SenderTrust(..)
  , MessageConfig(..)
    -- * Construction
  , newMessageConfig
    -- * Operations
  , mcGetMessageFlavor
  , mcGetSenderTrust
  , mcIsValidMessage
  , mcSetMessageConfig
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

-- | Message encoding flavor.
data MessageFlavor
  = NO_FLAVOR        -- ^ 0: Not configured
  | LLSD_FLAVOR      -- ^ 1: LLSD-based encoding
  | TEMPLATE_FLAVOR  -- ^ 2: Template-based encoding
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Sender trust level.
data SenderTrust
  = TRUST_NOT_SET   -- ^ 0: Not configured
  | UNTRUSTED       -- ^ 1: Untrusted sender
  | TRUSTED         -- ^ 2: Trusted sender
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Per-message configuration entry.
data MsgConfigEntry = MsgConfigEntry
  { mceServerFlavor :: !MessageFlavor
  , mceTrust        :: !SenderTrust
  } deriving (Show, Eq)

-- | Message configuration state.
data MessageConfig = MessageConfig
  { mcServerDefault :: !(IORef MessageFlavor)
  , mcMessages      :: !(IORef (Map.Map String MsgConfigEntry))
  }

-- | Create a new message config with defaults.
newMessageConfig :: IO MessageConfig
newMessageConfig = MessageConfig
  <$> newIORef TEMPLATE_FLAVOR
  <*> newIORef Map.empty

-- | Get the configured flavor for a message.
mcGetMessageFlavor :: MessageConfig -> String -> IO MessageFlavor
mcGetMessageFlavor mc name = do
  msgs <- readIORef (mcMessages mc)
  case Map.lookup name msgs of
    Just entry -> pure (mceServerFlavor entry)
    Nothing -> readIORef (mcServerDefault mc)

-- | Get the trust level for a message.
mcGetSenderTrust :: MessageConfig -> String -> IO SenderTrust
mcGetSenderTrust mc name = do
  msgs <- readIORef (mcMessages mc)
  case Map.lookup name msgs of
    Just entry -> pure (mceTrust entry)
    Nothing -> pure TRUST_NOT_SET

-- | Check if a message name is configured.
mcIsValidMessage :: MessageConfig -> String -> IO Bool
mcIsValidMessage mc name = do
  msgs <- readIORef (mcMessages mc)
  pure (Map.member name msgs)

-- | Set configuration for a message.
mcSetMessageConfig :: MessageConfig -> String -> MessageFlavor -> SenderTrust -> IO ()
mcSetMessageConfig mc name flavor trust =
  modifyIORef' (mcMessages mc) (Map.insert name (MsgConfigEntry flavor trust))
