{-# LANGUAGE ScopedTypeVariables #-}
-- L4 discriminating control (lane-DJ, C:\LocalDir\lanedj\L4_PREDICTION.md).
-- NEW   = DjShutdownBoundary.closeAtShutdown, the function opengirl links.
-- OLD   = literal model of the 739be80d call site:
--           closeAndWait c `finally` finishSession ; shutdownStamp "complete"
-- PLANT = NEW catching SomeException (swallows async + ExitCode), a planted negative.
-- Every case runs inside a `finally` finalizer, as the product's does. Exit 0 only
-- if each implementation passes/fails exactly the predicted cases.
module Main (main) where
import Control.Concurrent
import Control.Exception
import Data.IORef
import Data.List (intercalate, isInfixOf)
import System.Exit
import System.IO
import System.IO.Error (mkIOError, permissionErrorType)
import System.Timeout (timeout)
import DjShutdownBoundary

type Boundary = (String -> IO ()) -> IO () -> IO () -> IO DjClosure

oldBoundary, plantBoundary :: Boundary
oldBoundary say closeWorker finish = do
  closeWorker `finally` finish
  say "complete"
  pure DjClosed
plantBoundary say closeWorker finish = do
  closure <- (do
      r <- try closeWorker
      case r of
        Right () -> pure DjClosed
        Left (e :: SomeException) -> do
          let kind = closureFailureKind e
          say ("dj-worker closure UNCONFIRMED kind=" ++ kind)
          pure (DjUnconfirmed kind)) `finally` finish
  say (case closure of
         DjClosed -> "complete"
         DjUnconfirmed kind -> "complete dj-worker-closure=UNCONFIRMED kind=" ++ kind)
  pure closure

data WorkerExitUnknown = WorkerExitUnknown deriving Show
instance Exception WorkerExitUnknown

data Case = Case
  { caseId :: String
  , body :: IO ()                     -- what frameLoop does
  , closeWith :: IO () -> IO ()       -- close behaviour, given an "entered" signal
  , finishThen :: IO ()               -- what finishSession does after logging
  , killWhileClosing :: Bool
  , wantOutcome :: String
  , wantClosure :: Maybe DjClosure
  , wantTrace :: [String] }

unconfirmedLog, unconfirmedStamp :: String -> String
unconfirmedLog k = "say:dj-worker closure UNCONFIRMED kind=" ++ k
unconfirmedStamp k = "say:complete dj-worker-closure=UNCONFIRMED kind=" ++ k

closureUnconfirmed :: IO ()
closureUnconfirmed = throwIO (userError "DJ owned worker closure unconfirmed")

cases :: [Case]
cases =
  [ Case "A clean" (pure ()) (const (pure ())) (pure ()) False
      "returned" (Just DjClosed) ["close", "finish", "say:complete"]
  , Case "B unconfirmed" (pure ()) (const closureUnconfirmed) (pure ()) False
      "returned" (Just (DjUnconfirmed "closure-unconfirmed"))
      ["close", unconfirmedLog "closure-unconfirmed", "finish", unconfirmedStamp "closure-unconfirmed"]
  , Case "C exit-unknown" (pure ()) (const (throwIO WorkerExitUnknown)) (pure ()) False
      "returned" (Just (DjUnconfirmed "exception:WorkerExitUnknown"))
      ["close", unconfirmedLog "exception:WorkerExitUnknown", "finish", unconfirmedStamp "exception:WorkerExitUnknown"]
  , Case "D os-error" (pure ())
      (const (ioError (mkIOError permissionErrorType "terminateProcess" Nothing (Just "C:\\secret\\worker.exe"))))
      (pure ()) False
      "returned" (Just (DjUnconfirmed "os-error:permission denied"))
      ["close", unconfirmedLog "os-error:permission denied", "finish", unconfirmedStamp "os-error:permission denied"]
  , Case "E async-sync" (pure ()) (const (throwIO ThreadKilled)) (pure ()) False
      "thread killed" Nothing ["close", "finish"]
  , Case "F real-async" (pure ()) (\entered -> entered >> threadDelay 10000000) (pure ()) True
      "thread killed" Nothing ["close", "finish"]
  , Case "G exit" (pure ()) (const (throwIO (ExitFailure 3))) (pure ()) False
      "ExitFailure 3" Nothing ["close", "finish"]
  , Case "H cleanup-exit" (pure ()) (const closureUnconfirmed) (throwIO ExitSuccess) False
      "ExitSuccess" Nothing ["close", unconfirmedLog "closure-unconfirmed", "finish"]
  , Case "I precedence" (throwIO (ExitFailure 7)) (const closureUnconfirmed) (pure ()) False
      "ExitFailure 7" (Just (DjUnconfirmed "closure-unconfirmed"))
      ["close", unconfirmedLog "closure-unconfirmed", "finish", unconfirmedStamp "closure-unconfirmed"]
  ]

outcomeName :: Either SomeException () -> String
outcomeName (Right ()) = "returned"
outcomeName (Left e)
  | Just (c :: ExitCode) <- fromException e = show c
  | Just (a :: AsyncException) <- fromException e = show a
  | otherwise = "exception:" ++ show e

-- | Nothing = REFUSE (the case did not complete); Just (pass, observation).
runCase :: Boundary -> Case -> IO (Maybe (Bool, String))
runCase boundary c = do
  trace <- newIORef []
  closureRef <- newIORef Nothing
  entered <- newEmptyMVar
  done <- newEmptyMVar
  let note s = atomicModifyIORef' trace (\t -> (s : t, ()))
      closeWorker = note "close" >> closeWith c (putMVar entered ())
      finish = note "finish" >> finishThen c
      shutdown = boundary (note . ("say:" ++)) closeWorker finish >>= writeIORef closureRef . Just
  tid <- forkIO (try (body c `finally` shutdown) >>= putMVar done)
  if killWhileClosing c
    then do
      got <- timeout 5000000 (takeMVar entered)
      maybe (pure ()) (const (killThread tid)) got
    else pure ()
  result <- timeout 15000000 (takeMVar done)
  case result of
    Nothing -> pure Nothing
    Just r -> do
      t <- reverse <$> readIORef trace
      closure <- readIORef closureRef
      let outcome = outcomeName r
          leaked = any ("secret" `isInfixOf`) t || any ("terminateProcess" `isInfixOf`) t
          pass = outcome == wantOutcome c && closure == wantClosure c && t == wantTrace c && not leaked
      pure (Just (pass, outcome ++ " | " ++ show closure ++ " | " ++ intercalate " > " t))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let impls = [ ("NEW", closeAtShutdown, [])
              , ("OLD", oldBoundary, ["B unconfirmed", "C exit-unknown", "D os-error", "H cleanup-exit", "I precedence"])
              , ("PLANT", plantBoundary, ["E async-sync", "F real-async", "G exit"]) ]
  verdicts <- mapM (\(name, boundary, predictedFails) -> do
      rows <- mapM (\c -> (,) c <$> runCase boundary c) cases
      mapM_ (\(c, r) -> putStrLn ("[L4] " ++ name ++ " " ++ caseId c ++ ": " ++ case r of
                Nothing -> "REFUSE (did not complete)"
                Just (p, obs) -> (if p then "PASS" else "FAIL") ++ " :: " ++ obs)) rows
      let refused = [caseId c | (c, Nothing) <- rows]
          fails = [caseId c | (c, Just (False, _)) <- rows]
          match = null refused && fails == predictedFails
      putStrLn ("[L4] " ++ name ++ " fails=" ++ show fails ++ " predicted=" ++ show predictedFails
                ++ " refused=" ++ show refused ++ (if match then " MATCH" else " MISMATCH"))
      pure match) impls
  if and verdicts
    then putStrLn "[L4] VERDICT PASS: NEW 9/9, OLD and PLANT fail exactly as predicted" >> exitSuccess
    else putStrLn "[L4] VERDICT FAIL: observed pattern differs from L4_PREDICTION.md" >> exitWith (ExitFailure 1)
