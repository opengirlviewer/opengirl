{-# LANGUAGE DeriveDataTypeable #-}
module Viewer.ReplayEgressPolicy
  ( ReplayEgressMode(..)
  , ReplayEgressViolation(..)
  , configureReplayEgress
  , replayEgressMode
  , guardEgress
  , guardEndpoint
  , replayEgressViolation
  , abortIfReplayEgressViolation
  ) where

import Control.Exception (Exception, throwIO)
import Data.IORef
import Data.Typeable (Typeable)
import System.Environment (lookupEnv, setEnv)
import System.Exit (exitFailure)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

data ReplayEgressMode = LiveUnrestricted | ReplayDenyNonLocal
  deriving (Eq, Show)

data ReplayEgressViolation = ReplayEgressViolation String
  deriving (Show, Typeable)

instance Exception ReplayEgressViolation

{-# NOINLINE modeRef #-}
modeRef :: IORef (Maybe ReplayEgressMode)
modeRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE violationRef #-}
violationRef :: IORef (Maybe String)
violationRef = unsafePerformIO (newIORef Nothing)

configureReplayEgress :: [String] -> IO ReplayEgressMode
{-# INLINE configureReplayEgress #-}
configureReplayEgress args = do
  inherited <- lookupEnv "OPENGIRL_REPLAY_EGRESS_DENY"
  let replayRequested = "--replay-mode" `elem` args
                     || "--replay-test-mode" `elem` args
                     || inherited == Just "1"
      requested = if replayRequested then ReplayDenyNonLocal else LiveUnrestricted
  atomicModifyIORef' modeRef $ \old -> case old of
    Nothing -> (Just requested, ())
    Just existing
      | existing == requested -> (old, ())
      | otherwise -> (old, error "Replay egress mode is write-once")
  if requested == ReplayDenyNonLocal
    then setEnv "OPENGIRL_REPLAY_EGRESS_DENY" "1"
    else pure ()
  pure requested

replayEgressMode :: IO ReplayEgressMode
{-# INLINE replayEgressMode #-}
replayEgressMode = maybe LiveUnrestricted id <$> readIORef modeRef

replayEgressViolation :: IO (Maybe String)
{-# INLINE replayEgressViolation #-}
replayEgressViolation = readIORef violationRef

recordViolation :: String -> IO ()
recordViolation site = do
  first <- atomicModifyIORef' violationRef $ \old -> case old of
    Nothing -> (Just site, True)
    Just _  -> (old, False)
  if first
    then do
      putStrLn $ "[REPLAY-EGRESS-VIOLATION] leg=VOID seq=1 site=" ++ site
              ++ " action=BLOCKED"
      hFlush stdout
    else pure ()

guardEgress :: String -> IO a -> IO a
{-# INLINE guardEgress #-}
guardEgress site action = do
  mode <- replayEgressMode
  case mode of
    LiveUnrestricted -> action
    ReplayDenyNonLocal -> do
      recordViolation site
      throwIO (ReplayEgressViolation site)

-- Endpoint admission is deliberately predicate-driven: the transport wrapper,
-- which owns the parsed Request or SockAddr, must prove that the destination is
-- local.  An arbitrary URL/peer string is never enough to bypass replay deny.
guardEndpoint :: String -> Bool -> IO a -> IO a
{-# INLINE guardEndpoint #-}
guardEndpoint site endpointIsLocal action = do
  mode <- replayEgressMode
  case mode of
    LiveUnrestricted -> action
    ReplayDenyNonLocal
      | endpointIsLocal -> action
      | otherwise -> do
          recordViolation site
          throwIO (ReplayEgressViolation site)

abortIfReplayEgressViolation :: IO ()
{-# INLINE abortIfReplayEgressViolation #-}
abortIfReplayEgressViolation = do
  violation <- replayEgressViolation
  case violation of
    Nothing -> pure ()
    Just _  -> exitFailure
