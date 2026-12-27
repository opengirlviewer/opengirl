{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The provider worker import boundary. This module intentionally imports
-- only capability-free Ellie data; it cannot reference registry CAFs, GUI
-- state, command runners, viewer actions, or network transport.
module Viewer.Ellie.Worker
  ( launchCompletionWorker
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
  ( TBQueue
  , atomically
  , writeTBQueue
  )
import Control.DeepSeq (force)
import Control.Exception
  ( AsyncException
  , SomeException
  , evaluate
  , fromException
  , throwIO
  , try
  )

import Viewer.Ellie.Types


launchCompletionWorker
  :: CompletionProvider
  -> Int
  -> TBQueue EllieIngress
  -> OutboundRequest
  -> IO ()
launchCompletionWorker provider generation queue request = do
  _ <- forkIO $ do
    completion <- (try $ do
      reply <- complete provider request
      evaluate (force reply))
      :: IO (Either SomeException (Either ProviderError CompletionReply))
    reply <- case completion of
      Right value -> pure value
      Left exception -> case fromException exception :: Maybe AsyncException of
        Just asynchronous -> throwIO asynchronous
        Nothing -> pure . Left . ProviderTransport $
          "completion provider threw an exception"
    !ingress <- evaluate . force $ EllieIngress
      { ingressGeneration = generation
      , ingressRequestId = completionRequestId (outboundRequest request)
      , ingressReply = reply
      }
    atomically (writeTBQueue queue ingress)
  pure ()
