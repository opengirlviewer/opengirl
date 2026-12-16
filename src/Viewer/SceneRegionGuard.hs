-- Optional child-region admission around the native scene mutation boundary.
-- Install only before scene writers start; remove only after their shutdown.
module Viewer.SceneRegionGuard
 ( HomeSceneOp(..), installRegionGuard, withHomeSceneOp, withChildSceneOp ) where

import Control.Concurrent.MVar
import Control.Exception (mask_)
import Data.IORef
import Data.Word
import System.IO.Unsafe (unsafePerformIO)

data HomeSceneOp = HomeLocalIDs ![Word32] | HomeSceneClear deriving (Eq,Show)
data Guard = Guard !(MVar ()) !(HomeSceneOp -> IO ())

{-# NOINLINE installed #-}
installed :: IORef (Maybe Guard)
installed = unsafePerformIO (newIORef Nothing)

-- Lifecycle is deliberately one installation per process. A circuit reset changes
-- the caller's registry epoch, not this lock. Hook actions must use raw scene
-- functions and must never call another guarded operation or join a worker.
installRegionGuard :: (HomeSceneOp -> IO ()) -> IO ()
installRegionGuard hook = do
 lock <- newMVar ()
 ok <- atomicModifyIORef' installed $ \old -> case old of
  Nothing -> (Just (Guard lock hook),True)
  Just _ -> (old,False)
 if ok then pure () else ioError (userError "child-region guard already installed")

withHomeSceneOp :: HomeSceneOp -> IO a -> IO a
withHomeSceneOp op action = do
 g <- readIORef installed
 case g of
  Nothing -> action
  Just (Guard lock hook) -> withMVar lock $ \_ -> mask_ (hook op >> action)

-- A child callback rechecks its lease while holding this same lock. Calling this
-- without installation is an error rather than an unguarded foreign insertion.
withChildSceneOp :: IO a -> IO a
withChildSceneOp action = do
 g <- readIORef installed
 case g of
  Nothing -> ioError (userError "child-region scene guard not installed")
  Just (Guard lock _) -> withMVar lock $ \_ -> mask_ action
