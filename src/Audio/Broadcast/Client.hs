{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- Viewer controller: nonblocking commands and snapshots only on the UI thread.
-- This owns a separate worker; parcel-playback respawns never restart broadcasting.
module Audio.Broadcast.Client
  ( Client, View(..), newClient, readView, refresh, start, stop, updateMix
  , resetClip, updateTitle, saveProfiles, setHotkey, close, closeAndWait, mustShowBroadcast, dismissFailure
  ) where
import Audio.Broadcast.Protocol
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.IORef
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import GHC.Clock
import System.Directory (doesFileExist, renameFile)
import System.Environment (getExecutablePath,lookupEnv)
import System.FilePath ((</>),takeDirectory)
import System.IO
import System.Exit (ExitCode(..))
import System.Timeout (timeout)
import Viewer.ReplayEgressPolicy (ReplayEgressMode(..),replayEgressMode)
import Viewer.ReplayProcess
data View = View
  { snapshot :: !Snapshot, endpoints :: ![Endpoint], osBuild :: !Int
  , profiles :: ![Profile], hotkey :: !Int, clientNote :: !T.Text
  , lastUpdate :: !Integer, lastProgress :: !Integer, listenerCount :: !(Maybe Int), listenerStamp :: !Integer, titleStatus :: !T.Text
  , failureAcknowledged :: !Bool
  } deriving Show
data Job = Send !Command | Save ![Profile] !Int | Close
-- The original OS error stays in the publisher result; callers get a typed
-- classification so retry messaging never promises to repair a sticky wait.
data WorkerExitUnknown = WorkerExitUnknown deriving Show
instance Exception WorkerExitUnknown
data WorkerProcess = WorkerProcess !ProcessHandle !(TMVar (Either SomeException ExitCode))
data Owned = Owned !Handle !Handle !Handle !WorkerProcess !ThreadId !ThreadId !(Maybe Int)
data Client = Client !(TVar View) !(TBQueue Job) !(TVar (Maybe Int)) !(TVar Int) !(TVar (Maybe WorkerProcess)) !(TVar Bool) !(TMVar ())
-- Never call waitForProcess/getProcessExitCode outside the exit publisher.
waitWorker :: WorkerProcess -> IO ExitCode
waitWorker (WorkerProcess _ result) =
  atomically (readTMVar result) >>= either (const (throwIO WorkerExitUnknown)) pure
pollWorker :: WorkerProcess -> IO (Maybe ExitCode)
pollWorker (WorkerProcess _ result) = do
  outcome <- atomically (tryReadTMVar result)
  traverse (either (const (throwIO WorkerExitUnknown)) pure) outcome
terminateWorker :: WorkerProcess -> IO ()
terminateWorker (WorkerProcess ph result) = do
  outcome <- atomically (tryReadTMVar result)
  case outcome of
    Just (Right _) -> pure ()
    _ -> terminateProcess ph

exitWaitFault :: T.Text
exitWaitFault = "Worker closure could not be confirmed: exit status is unavailable; restart required."
exitWaitNote :: T.Text
exitWaitNote = "Worker exit status is unavailable; restart the viewer before using DJ."
closureFailureView :: SomeException -> T.Text -> View -> View
closureFailureView ex ordinary v =
  case (fromException ex :: Maybe WorkerExitUnknown) of
    Just _ | not (active (snapshot v)) -> v{clientNote=exitWaitNote}
    Just _ -> v{snapshot=(snapshot v){phaseName="Uncertain",fault=exitWaitFault}}
    Nothing -> v{snapshot=(snapshot v){phaseName="Uncertain",fault=ordinary}}

settingsPath :: IO FilePath
settingsPath = (</> "broadcast_profiles.json") . takeDirectory <$> getExecutablePath
newClient :: IO Client
newClient = do
  prefsPath <- settingsPath
  stored <- (do
      exists <- doesFileExist prefsPath
      if not exists then pure Nothing else do
        bytes <- withBinaryFile prefsPath ReadMode (\h -> B.hGet h 65537)
        pure (if B.length bytes<=65536 then decodeStrict' bytes else Nothing))
    `catch` (\(_ :: IOException) -> pure Nothing)
  let (ps,key)=maybe ([defaultProfile],0) id stored
  view <- newTVarIO (View idleSnapshot [] 0 (take 32 ps) (validHotkey key) "" 0 0 Nothing 0 "" False )
  queue <- newTBQueueIO 32
  urgent <- newTVarIO Nothing
  serial <- newTVarIO 0
  ownedRef <- newTVarIO Nothing
  closedRef <- newTVarIO False
  closedDone <- newEmptyTMVarIO
  let client=Client view queue urgent serial ownedRef closedRef closedDone
  _ <- forkIO (actor client Nothing)
  pure client
readView :: Client -> IO View
readView (Client ref _ _ _ _ _ _) = do
  v <- readTVarIO ref
  now <- toInteger <$> getMonotonicTimeNSec
  let current=v{listenerCount=if phaseName (snapshot v)/="Live" || listenerStamp v==0 || now-listenerStamp v>15000000000 then Nothing else listenerCount v}
  pure $ if active (snapshot v) && phaseName (snapshot v)/="Uncertain" && lastUpdate v>0 && now-lastUpdate v>3000000000
    then current {snapshot=(snapshot v){phaseName="Uncertain",fault="Worker status delayed; broadcast may still be live"}}
    else if phaseName (snapshot v)=="Live" && lastProgress v>0 && now-lastProgress v>3000000000
      then current{snapshot=(snapshot v){phaseName="Uncertain",fault="Outgoing audio has not advanced; broadcast status is uncertain"}}
      else current
mustShowBroadcast :: Client -> IO Bool
mustShowBroadcast c = do
  v <- readView c
  pure (broadcastVisible (snapshot v) && not (phaseName (snapshot v)=="Failed" && failureAcknowledged v))
dismissFailure :: Client -> IO ()
dismissFailure (Client ref _ _ _ _ _ _) = atomically $ modifyTVar' ref $ \v ->
  if phaseName (snapshot v)=="Failed" then v{failureAcknowledged=True} else v
enqueue :: Client -> Job -> IO Bool
enqueue (Client ref queue _ _ _ closedRef _) job = atomically $ do
  closed <- readTVar closedRef
  full <- isFullTBQueue queue
  if closed then pure False else if full then modifyTVar' ref (\v -> v{clientNote="Command queue busy; stop remains available"}) >> pure False
    else writeTBQueue queue job >> pure True
refresh :: Client -> IO ()
refresh c@(Client ref _ _ _ _ _ _) = do
  mode <- replayEgressMode
  if mode==LiveUnrestricted then void (enqueue c (Send Enumerate))
    else atomically (modifyTVar' ref (\v -> v{clientNote="Broadcast capture is unavailable during replay"}))
start :: Client -> Bool -> Source -> Mix -> Profile -> T.Text -> IO Bool
start (Client ref queue _ _ _ closedRef _) preview source mix profile password = do
  mode <- replayEgressMode
  now <- toInteger <$> getMonotonicTimeNSec
  atomically $ do
    v <- readTVar ref
    closed <- readTVar closedRef
    full <- isFullTBQueue queue
    if mode/=LiveUnrestricted then modifyTVar' ref (\v' -> v'{clientNote="Broadcast capture is unavailable during replay"}) >> pure False
    else if closed || (active (snapshot v) && (preview || phaseName (snapshot v)/="Preview")) || full then pure False else do
      let gen=sessionId (snapshot v)+1
      writeTVar ref v {snapshot=idleSnapshot{sessionId=gen,phaseName="Preparing"},lastUpdate=now,lastProgress=now,clientNote="",listenerCount=Nothing,listenerStamp=0,titleStatus="",failureAcknowledged=False}
      writeTBQueue queue (Send (Start gen preview source mix profile password))
      pure True
stop :: Client -> IO ()
stop (Client ref _ urgent _ _ _ _) = atomically $ do
  v <- readTVar ref
  when (active (snapshot v)) $ do
    writeTVar urgent (Just (sessionId (snapshot v)))
    writeTVar ref v{snapshot=(snapshot v){phaseName="Stopping"}}
updateMix :: Client -> Mix -> IO Bool
updateMix c@(Client ref _ _ _ _ closedRef _) mix = do
  v <- readView c
  closed <- readTVarIO closedRef
  if closed || not (validMix mix) then pure False
  else if phaseName (snapshot v)=="Stopping" then do
    atomically (modifyTVar' ref (\current -> current{clientNote="Wait for Stop to finish before changing the mix"}))
    pure False
  else if active (snapshot v)
    then enqueue c (Send (SetMix (sessionId (snapshot v)) mix))
    else pure True
updateTitle :: Client -> T.Text -> IO ()
updateTitle c title = readView c >>= \v ->
  when (phaseName (snapshot v)=="Live") (void (enqueue c (Send (SetTitle (sessionId (snapshot v)) (T.take 255 title)))))
resetClip :: Client -> IO ()
resetClip c = readView c >>= \v -> when (active (snapshot v)) (void (enqueue c (Send (ResetClip (sessionId (snapshot v))))))
saveProfiles :: Client -> [Profile] -> Int -> IO Bool
saveProfiles c@(Client ref _ _ _ _ _ _) ps key = do
  let bounded=take 32 ps; binding=validHotkey key
  if BL.length (encode (bounded,binding))>65536 then do
    atomically (modifyTVar' ref (\v -> v{clientNote="Profiles are too large to save. Shorten profile fields and try again."}))
    pure False
  else do
    ok <- enqueue c (Save bounded binding)
    when ok $ atomically (modifyTVar' ref (\v -> v{profiles=bounded,hotkey=binding}))
    pure ok
setHotkey :: Client -> Int -> IO ()
setHotkey c key = readView c >>= \v -> void (saveProfiles c (profiles v) key)
close :: Client -> IO ()
close (Client _ _ _ _ _ closedRef _) = atomically (writeTVar closedRef True)
closeAndWait :: Client -> IO ()
closeAndWait c@(Client _ _ _ _ ownedRef _ done) = do
  close c
  closed <- timeout 6000000 (atomically (readTMVar done))
  when (closed==Nothing) $ do
    procHandle <- readTVarIO ownedRef
    case procHandle of
      Nothing -> pure ()
      Just ph -> do
        terminateWorker ph
        result <- timeout 3000000 (waitWorker ph)
        when (result==Nothing) (throwIO (userError "DJ owned worker closure unconfirmed"))

actor :: Client -> Maybe Owned -> IO ()
actor c@(Client ref queue urgent serial ownedRef closedRef closedDone) owned = do
  let urgentJob = do
        g <- readTVar urgent
        case g of
          Nothing -> retry
          Just gen -> writeTVar urgent Nothing >> pure (Send (Stop gen))
  next <- atomically $
    (readTVar closedRef >>= check >> pure Close)
    `orElse` urgentJob
    `orElse` readTBQueue queue
  case next of
    Close -> do
      closed <- try (maybe (closeUntracked ownedRef) dispose owned)
      case closed of
        Right () -> atomically (writeTVar ownedRef Nothing >> void (tryPutTMVar closedDone ()))
        Left (closeError :: SomeException) -> do
          atomically $ modifyTVar' ref
            (closureFailureView closeError "Worker closure could not be confirmed; audio may still be live")
          threadDelay 100000
          actor c owned
    Save ps key -> do
      prefsPath <- settingsPath
      (do BL.writeFile (prefsPath++".tmp") (encode (ps,key))
          renameFile (prefsPath++".tmp") prefsPath
          atomically (modifyTVar' ref (\v -> v{clientNote="Profile saved; password kept only for this session"})))
        `catch` (\(_ :: IOException) -> atomically (modifyTVar' ref (\v -> v{clientNote="Could not save profile"})))
      actor c owned
    Send cmd -> do
      -- The UI may have stopped a session while commands were queued. A stale
      -- mix/title/reset must never create a fresh worker after that Stop.
      current <- snapshot <$> readTVarIO ref
      let same gen=sessionId current==gen
          relevant=case cmd of
            Start gen _ _ _ _ _ -> same gen && phaseName current=="Preparing"
            Stop gen -> same gen && active current
            SetMix gen _ -> same gen && active current && phaseName current/="Stopping"
            SetTitle gen _ -> same gen && phaseName current=="Live"
            ResetClip gen -> same gen && active current && phaseName current/="Stopping"
            _ -> True
          markIdle gen=atomically $ do
            -- Any previous owned process has exited before this path. Retire
            -- its watcher before admitting another generation.
            modifyTVar' serial (+1)
            writeTVar ownedRef Nothing
            modifyTVar' ref $ \v ->
              if sessionId (snapshot v)/=gen then v
              else v{snapshot=(snapshot v){phaseName="Idle",inputMeter=silentMeter,mixMeter=silentMeter,fault=""}}
          send worker@(Owned hin hout herr ph reader drain sentGeneration) =
            (do
              sent <- timeout 1000000 (BL.hPut hin (encode cmd) >> B.hPut hin (B.singleton 10) >> hFlush hin)
              when (sent==Nothing) (throwIO (userError "DJ worker command timeout"))
              case cmd of
                Stop gen -> do
                  -- A Stop is complete only when the owned process is gone.
                  -- DNS/connect can block inside the worker; bounded cleanup
                  -- still means a successful user-requested stop, with a note.
                  ended <- timeout 3000000 (waitWorker ph)
                  dispose worker
                  markIdle gen
                  atomically $ modifyTVar' ref $ \v ->
                    if sessionId (snapshot v)/=gen then v else v{clientNote=case ended of
                      Nothing -> "Stopped after bounded worker cleanup"
                      Just ExitSuccess -> ""
                      Just _ -> "Stopped; worker reported an error while closing"}
                  pure Nothing
                _ -> do
                  let generation=case cmd of Start gen _ _ _ _ _ -> Just gen; _ -> sentGeneration
                  pure (Just (Owned hin hout herr ph reader drain generation)))

      if not relevant then actor c owned else do
        attempted <- newIORef owned
        result <- try $ case (cmd,owned) of
          (Stop gen,Nothing) -> closeUntracked ownedRef >> markIdle gen >> pure Nothing
          (Stop gen,Just worker@(Owned _ _ _ _ _ _ sentGeneration))
            | sentGeneration/=Just gen -> do
                -- Stop won the race before this generation's Start was sent.
                -- Close any enumeration/previous-preview worker through EOF;
                -- a not-yet-started session needs no new process to stop it.
                dispose worker
                markIdle gen
                pure Nothing
          _ -> do
            worker <- case owned of
              Nothing -> spawn c
              Just w@(Owned _ _ _ ph _ _ _) -> pollWorker ph >>= \exit ->
                case exit of
                  Nothing -> pure w
                  Just _ -> dispose w >> writeIORef attempted Nothing >> spawn c
            writeIORef attempted (Just worker)
            send worker
        case result of
          Right worker -> actor c worker
          Left (ex :: SomeException) -> do
            attemptedWorker <- readIORef attempted
            -- Cleanup is guarded too. Unknown closure keeps ownership and a
            -- visible warning; it never admits a Start or declares OFF AIR.
            cleanup <- try (maybe (closeUntracked ownedRef) dispose attemptedWorker)
            case (cleanup,cmd) of
              (Right (),Stop gen) -> do
                -- A Stop whose first write/wait failed can still close cleanly.
                -- Preserve a newer queued Start and guard the note by session.
                markIdle gen
                atomically $ modifyTVar' ref $ \v ->
                  if sessionId (snapshot v)/=gen then v
                  else v{clientNote="Stopped after confirming worker cleanup"}
              _ -> atomically $ do
                let drain = tryReadTBQueue queue >>= maybe (pure ()) (const drain)
                drain
                case cleanup of
                  Left (cleanupError :: SomeException) -> modifyTVar' ref
                    (closureFailureView cleanupError "Worker closure could not be confirmed; audio may still be live. Press Stop to retry.")
                  Right () -> do
                    modifyTVar' serial (+1)
                    writeTVar ownedRef Nothing
                    let reason=if T.isInfixOf "DJ worker not installed" (T.pack (displayException ex))
                          then "DJ worker not installed for this launch; see the run.bat warning, rebuild and relaunch."
                          else "DJ worker unavailable. Check the installation and refresh devices."
                    modifyTVar' ref $ \v -> case cmd of
                      Enumerate | not (active (snapshot v)) -> v{clientNote=reason}
                      _ -> v{snapshot=(snapshot v){phaseName="Failed",inputMeter=silentMeter,mixMeter=silentMeter,fault=reason}}

            case cleanup of
              Left (_ :: SomeException) -> actor c attemptedWorker
              Right () -> actor c Nothing

-- Covers spawn/setup failure before an Owned value exists. Creation already
-- published this process handle, so no process-name or PID search is needed.
closeUntracked :: TVar (Maybe WorkerProcess) -> IO ()
closeUntracked ref = readTVarIO ref >>= maybe (pure ()) (\ph -> do
  existing <- pollWorker ph
  when (existing==Nothing) $ do
    terminateWorker ph
    closed <- timeout 3000000 (waitWorker ph)
    when (closed==Nothing) (throwIO (userError "DJ owned worker closure unconfirmed")))

spawn :: Client -> IO Owned
spawn (Client ref _ _ serial ownedRef closedRef _) = mask $ \restore -> do
  mode <- replayEgressMode
  when (mode/=LiveUnrestricted) (throwIO (userError "Broadcast worker unavailable during replay"))
  -- A setup failure may leave ownership published before Owned was returned.
  -- Refresh must never replace that unconfirmed process with another one.
  previous <- readTVarIO ownedRef
  forM_ previous $ \(WorkerProcess _ result) -> do
    outcome <- atomically (tryReadTMVar result)
    case outcome of
      Just (Right _) -> pure ()
      _ -> throwIO (userError "Previous DJ worker closure unconfirmed")
  token <- atomically (modifyTVar' serial (+1) >> readTVar serial)
  viewer <- getExecutablePath
  let exe=takeDirectory viewer </> "dj-broadcast-worker.exe"
  unavailable <- lookupEnv "OPENGIRL_DJ_WORKER_UNAVAILABLE"
  when (unavailable==Just "1") (throwIO (userError "DJ worker not installed for this launch"))
  installed <- doesFileExist exe
  unless installed (throwIO (userError "DJ worker not installed"))
  (Just hin,Just hout,Just herr,ph) <- createProcess (proc exe ["--serve","+RTS","-N2","-qn2","-A4m","-xn","-RTS"])
    {std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe}
  exited <- newEmptyTMVarIO :: IO (TMVar (Either SomeException ExitCode))
  let workerProcess=WorkerProcess ph exited
  atomically (writeTVar ownedRef (Just workerProcess))
  -- Exactly one thread waits on the OS process handle. Everyone else observes
  -- this TMVar, including Stop, disposal, reuse, and concurrent viewer close.
  _ <- forkIO $ do
    outcome <- try (waitForProcess ph)
    atomically $ do
      putTMVar exited outcome
      current <- readTVar serial
      when (current==token) $ case outcome of
        Left (_ :: SomeException) -> modifyTVar' ref
          (closureFailureView (toException WorkerExitUnknown) exitWaitFault)
        Right exitCode -> do
          writeTVar ownedRef Nothing
          modifyTVar' ref $ \v ->
            let expected=phaseName (snapshot v)=="Stopping" || (exitCode==ExitSuccess && phaseName (snapshot v)=="Idle")
            in if not (active (snapshot v))
               then v{clientNote=if exitCode==ExitSuccess then clientNote v else "DJ worker exited. Check the installation and refresh devices."}
               else v {snapshot=(snapshot v){phaseName=if expected then "Idle" else "Failed",inputMeter=silentMeter,mixMeter=silentMeter
                 ,fault=if expected then "" else "Broadcast worker exited. Start explicitly to retry."}}
  closing <- readTVarIO closedRef
  when closing (terminateWorker workerProcess)
  let cleanup = do
        terminateWorker workerProcess
        closed <- timeout 2000000 (waitWorker workerProcess)
        when (closed==Nothing) (throwIO (userError "DJ owned worker closure unconfirmed"))
        mapM_ (\h -> hClose h `catch` (\(_ :: IOException) -> pure ())) [hin,hout,herr]
  restore (do
    mapM_ (\h -> hSetBinaryMode h True) [hin,hout,herr]
    hSetBuffering hin NoBuffering
    let readerLoop = do
          line <- readRecord hout
          case line of
            Nothing -> pure ()
            Just bytes -> case eitherDecodeStrict' bytes of
              Left _ -> throwIO (userError "Invalid DJ worker response")
              Right notice -> do
                now <- toInteger <$> getMonotonicTimeNSec
                atomically $ modifyTVar' ref $ \v -> case notice of
                  Devices build devices -> v{osBuild=build,endpoints=devices
                    ,clientNote=if "DJ worker" `T.isPrefixOf` clientNote v then "" else clientNote v}
                  Audience gen count | gen==sessionId (snapshot v) -> v{listenerCount=count,listenerStamp=now}
                  TitleResult gen ok | gen==sessionId (snapshot v) -> v{titleStatus=if ok then "Title confirmed by server" else "Title not confirmed; check mount permissions"}
                  State _ | phaseName (snapshot v)=="Failed"
                         || T.isPrefixOf "Worker closure could not be confirmed" (fault (snapshot v)) -> v
                  State state | sessionId state==sessionId (snapshot v) ->
                    let next=normaliseSnapshot state
                        -- Keep Stop pending until the process watcher confirms
                        -- exit. An Idle notice alone must not admit a new Start
                        -- that the old process's late exit can overwrite.
                        shown=if phaseName (snapshot v)=="Stopping" && (active next || phaseName next=="Idle")
                                then next{phaseName="Stopping"} else next
                    in v{snapshot=shown,lastUpdate=now,lastProgress=if bytesSent next>bytesSent (snapshot v) then now else lastProgress v}
                  _ -> v
                readerLoop
    reader <- forkIO (readerLoop `catch` (\(_ :: SomeException) -> pure ()))
    -- Do not log raw protocol/error text; discard bounded chunks.
    drain <- forkIO $ let loop = B.hGetSome herr 4096 >>= \b -> unless (B.null b) loop
                      in loop `catch` (\(_ :: IOException) -> pure ())
    pure (Owned hin hout herr workerProcess reader drain Nothing)) `onException` cleanup
dispose :: Owned -> IO ()
dispose (Owned hin hout herr ph reader drain _) = do
  hClose hin `catch` (\(_ :: IOException) -> pure ())
  exited <- timeout 1000000 (waitWorker ph)
  when (exited==Nothing) $ do
    terminateWorker ph
    ended <- timeout 2000000 (waitWorker ph)
    when (ended==Nothing) (throwIO (userError "DJ owned worker closure unconfirmed"))
  killThread reader
  killThread drain
  mapM_ (\h -> hClose h `catch` (\(_ :: IOException) -> pure ())) [hout,herr]
