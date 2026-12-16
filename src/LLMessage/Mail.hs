-- | SMTP mail helper.
-- Replaces llmail.h. Email sending (stub — actual SMTP not implemented).
module LLMessage.Mail
  ( -- * Types
    MailConfig(..)
  , newMailConfig
    -- * Operations
  , mailInit
  , mailEnable
  , mailSend
    -- * Constants
  , llMaxKnownGoodMailSize
  ) where

import Data.IORef
import Data.Int (Int32)

-- | Mail configuration state.
data MailConfig = MailConfig
  { mcHostname :: !(IORef String)
  , mcEnabled  :: !(IORef Bool)
  }

-- | Create a new mail config.
newMailConfig :: IO MailConfig
newMailConfig = MailConfig
  <$> newIORef "mail"
  <*> newIORef False

-- | Initialize mail with hostname.
mailInit :: MailConfig -> String -> IO ()
mailInit mc hostname = writeIORef (mcHostname mc) hostname

-- | Enable or disable mail sending.
mailEnable :: MailConfig -> Bool -> IO ()
mailEnable mc enabled = writeIORef (mcEnabled mc) enabled

-- | Send an email (stub — returns False, no actual SMTP).
mailSend :: MailConfig -> String -> String -> String -> String -> String -> String -> IO Bool
mailSend mc _fromName _fromAddr _toName _toAddr _subject _message = do
  _enabled <- readIORef (mcEnabled mc)
  pure False  -- stub: no SMTP implementation

-- | Maximum known good mail size.
llMaxKnownGoodMailSize :: Int32
llMaxKnownGoodMailSize = 4096
