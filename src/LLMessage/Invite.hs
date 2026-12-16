{-# LANGUAGE PatternSynonyms #-}
-- | Group invite constants.
-- Replaces llinvite.h.
module LLMessage.Invite
  ( pattern INVITE_LIST_STR_LEN
  , pattern INVITE_LIST_BUF_SIZE
  ) where

import Data.Int (Int32)

pattern INVITE_LIST_STR_LEN :: Int32
pattern INVITE_LIST_STR_LEN = 324

pattern INVITE_LIST_BUF_SIZE :: Int32
pattern INVITE_LIST_BUF_SIZE = 325
