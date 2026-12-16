{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module Main where
import qualified OpenGirl.Env
import qualified Audio.Broadcast.Client as C
import Audio.Broadcast.Protocol
import Control.Concurrent
import Control.Concurrent.STM hiding (check)
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Data.IORef
import System.Environment
import System.Exit
import System.IO
import Viewer.ReplayEgressPolicy (configureReplayEgress,replayEgressViolation)
import System.Timeout
check :: String -> Bool -> IO ()
check label ok=unless ok (throwIO (userError label))
await :: C.Client -> (Snapshot -> Bool) -> IO Snapshot
await client predicate = do
  let loop = do
        s <- C.snapshot <$> C.readView client
        if predicate s then pure s else threadDelay 10000 >> loop
  result <- timeout 8000000 loop
  maybe (throwIO (userError "snapshot deadline")) pure result
main :: IO ()
main = OpenGirl.Env.adoptLegacyEnv >> (getArgs >>= \args -> if args==["--serve"] then fakeWorker else if args==["--replay-control"] then replayControl else if args==["--missing-worker-control"] then missingWorkerControl else if args==["--unavailable-worker-control"] then unavailableWorkerControl else
  (bracket C.newClient C.closeAndWait $ \client -> do
    C.refresh client
    let inventoryLoop = do
          v <- C.readView client
          if C.osBuild v==19045 then pure v else threadDelay 10000 >> inventoryLoop
    inv <- timeout 2000000 inventoryLoop
    check "inventory" (maybe False ((==2).length.C.endpoints) inv)
    let src=Source "System" "owned"
        p=defaultProfile{profileHost="127.0.0.1"}
        begin profile=C.start client False src defaultMix profile "OWNED_CONTROL_SECRET"
    begin p >>= check "explicit start admitted"
    one <- await client ((=="Live").phaseName)
    check "stale generation ignored" (sessionId one==1)
    begin p >>= check "duplicate start refused" . not
    C.mustShowBroadcast client >>= check "hidden panel still needs badge"
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p >>= check "second explicit start"
    two <- await client ((=="Live").phaseName)
    check "new generation" (sessionId two==2)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p{profileName="closed-input"} >>= check "closed-input stop test start"
    _ <- await client ((=="CONTROL_INPUT_CLOSED").fault)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    threadDelay 300000
    closedInput <- C.readView client
    check "confirmed Stop after broken input must not become Failed" (phaseName (C.snapshot closedInput)=="Idle")
    check "broken-input cleanup branch exercised" (C.clientNote closedInput=="Stopped after confirming worker cleanup")
    C.mustShowBroadcast client >>= check "confirmed broken-input Stop clears badge" . not
    begin p >>= check "new session admitted after confirmed broken-input Stop"
    _ <- await client ((=="Live").phaseName)
    threadDelay 300000
    newAfterClosedInput <- C.snapshot <$> C.readView client
    check "old Stop cleanup cannot overwrite new session" (phaseName newAfterClosedInput=="Live")
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p{profileName="crash"} >>= check "crash test start"
    _ <- await client ((=="Failed").phaseName)
    C.mustShowBroadcast client >>= check "hidden-panel broadcast failure remains visible"
    C.dismissFailure client
    C.mustShowBroadcast client >>= check "failure acknowledgement clears only the badge" . not
    threadDelay 200000
    failed <- C.snapshot <$> C.readView client
    check "no automatic restart" (phaseName failed=="Failed")
    begin p{profileName="failure-then-idle"} >>= check "terminal failure test start"
    _ <- await client ((=="Failed").phaseName)
    threadDelay 300000
    terminalFailure <- C.snapshot <$> C.readView client
    check "late same-session Idle cannot erase failure" (phaseName terminalFailure=="Failed")
    C.mustShowBroadcast client >>= check "late Idle cannot hide failure badge"
    C.dismissFailure client
    begin p{profileName="silence"} >>= check "fresh explicit start after worker crash"
    _ <- await client ((=="Live").phaseName)
    threadDelay 3200000
    delayed <- C.snapshot <$> C.readView client
    check "stale live remains visible and uncertain" (phaseName delayed=="Uncertain" && broadcastVisible delayed)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p{profileName="heartbeat-stall"} >>= check "heartbeat without outgoing audio test start"
    _ <- await client ((=="Live").phaseName)
    threadDelay 3200000
    stalled <- C.snapshot <$> C.readView client
    check "heartbeats alone cannot certify LIVE" (phaseName stalled=="Uncertain" && broadcastVisible stalled)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p{profileName="ignore-stop"} >>= check "stuck stop test start"
    _ <- await client ((=="Live").phaseName)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    C.mustShowBroadcast client >>= check "completed bounded Stop clears the broadcast badge" . not
    begin p{profileName="delayed-exit"} >>= check "delayed worker exit start"
    _ <- await client ((=="Live").phaseName)
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p >>= check "new Start after confirmed process closure"
    _ <- await client ((=="Live").phaseName)
    threadDelay 300000
    stable <- C.snapshot <$> C.readView client
    check "old worker exit cannot overwrite a new session" (phaseName stable=="Live")
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    begin p{profileName="queue-stop"} >>= check "queued control stop test start"
    _ <- await client ((=="CONTROL_QUEUE_BLOCKED").fault)
    beforeStop <- B.count 10 <$> B.readFile "worker-starts.txt"
    admitted <- replicateM 5000 (C.updateMix client defaultMix{sourceGainDb=(-12)})
    check "bounded queue exercised" (not (and admitted))
    C.stop client
    _ <- await client ((=="Idle").phaseName)
    threadDelay 400000
    afterStop <- B.count 10 <$> B.readFile "worker-starts.txt"
    check "queued controls do not respawn after Stop" (afterStop==beforeStop)
    C.updateMix client defaultMix >>= check "idle mix edits stay local"
    priorProfiles <- C.profiles <$> C.readView client
    let tooLarge=replicate 32 p{profileName=T.replicate 1000 "広"}
    C.saveProfiles client tooLarge 2 >>= check "oversized UTF8 profile save refused" . not
    keptProfiles <- C.profiles <$> C.readView client
    check "refused oversized save preserves current profiles" (keptProfiles==priorProfiles)
    C.saveProfiles client [p] 2 >>= check "bounded profile save admitted"
    let waitSaved = do
          loaded <- try (B.readFile "broadcast_profiles.json") :: IO (Either IOException B.ByteString)
          case loaded of
            Right bytes | (decodeStrict' bytes :: Maybe ([Profile],Int))==Just ([p],2) -> pure bytes
            _ -> threadDelay 10000 >> waitSaved
    savedResult <- timeout 3000000 waitSaved
    saved <- maybe (throwIO (userError "profile persistence deadline")) pure savedResult
    check "saved profile contains no private password" (not (B.isInfixOf "OWNED_CONTROL_SECRET" saved))
    begin p{profileName="delayed-exit"} >>= check "concurrent close session start"
    _ <- await client ((=="Live").phaseName)
    C.stop client
    firstClose <- newEmptyMVar
    secondClose <- newEmptyMVar
    forM_ [firstClose,secondClose] $ \done -> do
      _ <- forkIO ((try (C.closeAndWait client) :: IO (Either SomeException ())) >>= putMVar done)
      pure ()
    forM_ [firstClose,secondClose] $ \done -> do
      ended <- timeout 8000000 (takeMVar done)
      case ended of
        Just (Right ()) -> pure ()
        Just (Left ex) -> throwIO ex
        Nothing -> throwIO (userError "concurrent close deadline")
    begin p >>= check "closed controller cannot restart" . not
    C.updateMix client defaultMix >>= check "closed controller rejects mix edits" . not
    putStrLn "DJ_CLIENT_CPU_PASS inventory_generation_duplicate_stop_crash_no_respawn_stale_badge_forced_stop_private_profile_queued_stop_no_respawn_mix_admission_single_exit_publisher_confirmed_stop_after_broken_input_concurrent_close")
  `catch` (\(ex :: SomeException) -> hPutStrLn stderr (displayException ex) >> exitFailure))
fakeWorker :: IO ()
fakeWorker = do
  appendFile "worker-starts.txt" "owned-fake-worker-start\n"
  hSetBinaryMode stdin True;hSetBinaryMode stdout True;hSetBuffering stdout NoBuffering
  output <- newMVar ()
  state <- newTVarIO idleSnapshot
  behavior <- newTVarIO "normal"
  let emit n=withMVar output $ \_ -> BL.hPut stdout (encode n) >> B.hPut stdout (B.singleton 10)
      readCommands = readRecord stdin >>= \line -> case line of
        Nothing -> pure ()
        Just bytes -> case eitherDecodeStrict' bytes of
          Left _ -> exitFailure
          Right Quit -> pure ()
          Right cmd -> do
            case cmd of
              Enumerate -> emit (Devices 19045 [Endpoint "render" "owned" "Owned render",Endpoint "capture" "owned-mic" "Owned mic"])
              Start gen _ _ _ profile _ -> do
                when (profileName profile=="crash") exitFailure
                when (profileName profile=="queue-stop") $ do
                  let blocked=idleSnapshot{sessionId=gen,phaseName="Preparing",fault="CONTROL_QUEUE_BLOCKED"}
                  atomically (writeTVar state blocked)
                  emit (State blocked)
                  threadDelay 500000
                emit (State idleSnapshot{sessionId=gen-1,phaseName="Failed"})
                atomically (writeTVar behavior (profileName profile) >> writeTVar state idleSnapshot
                  {sessionId=gen,phaseName="Live"
                  ,fault=if "SCREENSHOT" `T.isPrefixOf` profileName profile then "MOCK DATA - no audio or network broadcast" else ""
                  ,inputMeter=Meter 0.71 0.56 0.18 0.14 False,mixMeter=Meter 0.56 0.45 0.14 0.11 False})
                readTVarIO state >>= emit . State
                when (profileName profile=="closed-input") $ do
                  hClose stdin
                  atomically (modifyTVar' state (\s -> s{fault="CONTROL_INPUT_CLOSED"}))
                  readTVarIO state >>= emit . State
                  threadDelay 5000000
                  exitSuccess
                when (profileName profile=="failure-then-idle") $ do
                  emit (State idleSnapshot{sessionId=gen,phaseName="Failed",fault="Owned planted failure"})
                  atomically (writeTVar state idleSnapshot{sessionId=gen})
                  readTVarIO state >>= emit . State
                when ("SCREENSHOT" `T.isPrefixOf` profileName profile) (emit (Audience gen (Just 38)))
              SetTitle gen _ -> emit (TitleResult gen True)
              Stop gen -> do
                mode <- readTVarIO behavior
                unless (mode=="ignore-stop") $ do
                  atomically (writeTVar state idleSnapshot{sessionId=gen})
                  readTVarIO state >>= emit . State
                  when (mode=="delayed-exit") (threadDelay 250000)
              _ -> pure ()
            mode <- readTVarIO behavior
            case cmd of
              Stop _ | mode/="ignore-stop" -> pure ()
              _ -> readCommands
  tid <- forkIO $ forever $ do
    mode <- readTVarIO behavior
    unless (mode=="silence") $ do
      when (mode/="heartbeat-stall") $ atomically $ modifyTVar' state $ \s ->
        if phaseName s=="Live" then s{bytesSent=bytesSent s+1600} else s
      readTVarIO state >>= emit . State
    threadDelay 100000
  readCommands `finally` killThread tid

replayControl :: IO ()
replayControl = do
  _ <- configureReplayEgress ["--replay-mode"]
  bracket C.newClient C.closeAndWait $ \client -> do
    C.refresh client
    accepted <- C.start client False (Source "System" "owned") defaultMix
      defaultProfile "OWNED_CONTROL_SECRET"
    check "replay start refused" (not accepted)
    v <- C.readView client
    check "replay note" (C.clientNote v=="Broadcast capture is unavailable during replay")
    violation <- replayEgressViolation
    check "opening DJ in replay does not attempt egress or void the leg" (violation==Nothing)
    putStrLn "DJ_REPLAY_CPU_PASS no_capture_no_process_no_egress_violation"


-- The driver copies only this executable into a fresh empty sibling directory.
-- No fake worker is present: this exercises the actual missing-install path.
missingWorkerControl :: IO ()
missingWorkerControl =
  (bracket C.newClient C.closeAndWait $ \client -> do
    C.refresh client
    let waitNote=do
          v <- C.readView client
          if "DJ worker not installed" `T.isPrefixOf` C.clientNote v then pure v
            else threadDelay 10000 >> waitNote
    result <- timeout 3000000 waitNote
    check "missing worker has an installation note" (maybe False (const True) result)
    v <- C.readView client
    check "enumeration failure does not claim a failed broadcast" (phaseName (C.snapshot v)=="Idle")
    C.mustShowBroadcast client >>= check "enumeration failure has no live badge" . not
    accepted <- C.start client False (Source "System" "owned") defaultMix
      defaultProfile{profileHost="127.0.0.1"} "OWNED_CONTROL_SECRET"
    check "explicit start reaches missing-install refusal" accepted
    _ <- await client ((=="Failed").phaseName)
    C.mustShowBroadcast client >>= check "explicit start failure is visible"
    C.dismissFailure client
    C.mustShowBroadcast client >>= check "missing-install failure can be acknowledged" . not
    putStrLn "DJ_MISSING_WORKER_CPU_PASS enumeration_note_explicit_start_failure_visible_dismissed_no_child")
  `catch` (\(ex :: SomeException) -> hPutStrLn stderr (displayException ex) >> exitFailure)

-- A launcher warning must disable a stale sibling without blocking the viewer.
-- The fake worker exists here, so zero new starts distinguishes this from the
-- physically-missing-worker control.
unavailableWorkerControl :: IO ()
unavailableWorkerControl = bracket_ (setEnv "OPENGIRL_DJ_WORKER_UNAVAILABLE" "1")
  (unsetEnv "OPENGIRL_DJ_WORKER_UNAVAILABLE") $ do
    let starts = catch (B.readFile "worker-starts.txt") (\(_ :: IOException) -> pure B.empty)
    before <- starts
    missingWorkerControl
    after <- starts
    check "unavailable launch never starts the stale sibling" (before==after)
    putStrLn "DJ_UNAVAILABLE_WORKER_CPU_PASS stale_sibling_not_started"
