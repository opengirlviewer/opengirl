{-# LANGUAGE ScopedTypeVariables #-}
-- | L4 (L4-REVIEW4590): the viewer's shutdown boundary around DJ worker closure.
-- Client.closeAndWait throws when the worker's exit cannot be observed or its
-- closure stays unconfirmed after bounded termination. Called bare, that
-- exception skipped the completion stamp and the session-return logic, and
-- replaced any exception already leaving the frame loop.
module DjShutdownBoundary (DjClosure(..), closeAtShutdown, closureFailureKind) where
import Control.Exception
import Data.Typeable (typeOf)
import System.Exit (ExitCode)
import System.IO.Error (ioeGetErrorType, isUserError)

data DjClosure = DjClosed | DjUnconfirmed !String deriving (Eq, Show)

-- | Close the DJ worker, run the session cleanup, then stamp completion.
-- A synchronous closure failure is logged BEFORE cleanup (so it is on record
-- even if cleanup leaves through exitWith), cleanup still runs, and the stamp
-- names the unconfirmed closure instead of a plain "complete". Asynchronous
-- exceptions and ExitCode are not caught: cleanup runs and they propagate
-- unchanged, unstamped, as before.
closeAtShutdown :: (String -> IO ()) -> IO () -> IO () -> IO DjClosure
closeAtShutdown say closeWorker finish = do
  closure <- (do
      r <- tryJust synchronous closeWorker
      case r of
        Right () -> pure DjClosed
        Left e -> do
          let kind = closureFailureKind e
          say ("dj-worker closure UNCONFIRMED kind=" ++ kind)
          pure (DjUnconfirmed kind)) `finally` finish
  say (case closure of
         DjClosed -> "complete"
         DjUnconfirmed kind -> "complete dj-worker-closure=UNCONFIRMED kind=" ++ kind)
  pure closure
  where
    synchronous e
      | Just (_ :: SomeAsyncException) <- fromException e = Nothing
      | Just (_ :: ExitCode) <- fromException e = Nothing
      | otherwise = Just e
{-# INLINE closeAtShutdown #-}

-- | Category only: no PID, command line, OS message text or credential.
closureFailureKind :: SomeException -> String
closureFailureKind e
  | Just (ioe :: IOException) <- fromException e =
      if isUserError ioe then "closure-unconfirmed" else "os-error:" ++ show (ioeGetErrorType ioe)
  | SomeException inner <- e = "exception:" ++ show (typeOf inner)
{-# INLINE closureFailureKind #-}
