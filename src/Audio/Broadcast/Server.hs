{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- Dedicated worker service. Parent pipe EOF closes every owned resource.
module Audio.Broadcast.Server (serve) where
import Audio.Broadcast.Protocol
import Audio.Broadcast.Native (enumerateEndpoints, windowsBuild)
import Audio.Broadcast.Pipeline
import Audio.Broadcast.Admin (runAdmin)
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Clock
import System.IO
import System.Timeout
import System.Exit (exitFailure)
data Running = Running !Int !ThreadId !(TVar Bool) !(MVar ()) !(TVar Mix) !(TBQueue T.Text)
serve :: IO ()
serve = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hSetBuffering stdout NoBuffering
  output <- newMVar ()
  status <- newTVarIO idleSnapshot
  current <- newMVar Nothing
  let emit notice = withMVar output $ \_ -> BL.hPut stdout (encode notice) >> B.hPut stdout (B.singleton 10)
      finish Nothing = pure ()
      finish (Just (Running _ tid stopping done _ _)) = do
        already <- tryReadMVar done
        when (already==Nothing) $ do
          atomically $ do
            writeTVar stopping True
            modifyTVar' status (\s -> s {phaseName="Stopping"})
          closed <- timeout 2500000 (killThread tid >> readMVar done)
          case closed of
            Just _ -> pure ()
            Nothing -> do
              atomically (modifyTVar' status (\s -> s {phaseName="Uncertain",fault="Audio worker did not close; stopping process"}))
              readTVarIO status >>= emit . State
              exitFailure
        -- Preserve final health counters before the heartbeat is stopped and
        -- the private output pipe closes. Idle alone never admits a new viewer
        -- session until its owned process watcher confirms exit.
        readTVarIO status >>= emit . State
      enumerate = do
        raw <- enumerateEndpoints
        eps <- either (const (throwIO (userError "Endpoint inventory failed"))) pure (eitherDecodeStrict' (TE.encodeUtf8 (T.pack raw)))
        build <- windowsBuild
        emit (Devices build (map (\d -> d{name=T.take 120 (name d)}) (take 64 eps)))
      command Enumerate = enumerate
      command (Start gen preview source mix profile password) = modifyMVar_ current $ \old -> do
        prior <- readTVarIO status
        when (active prior && phaseName prior/="Preview") (throwIO (userError "Stop the active session first"))
        finish old
        unless (validMix mix) (throwIO (userError "Invalid mix"))
        stopRef <- newTVarIO False
        mixRef <- newTVarIO mix
        done <- newEmptyMVar
        titles <- newTBQueueIO 4
        atomically $ do
          writeTVar status (idleSnapshot {sessionId=gen,phaseName=if preview then "Preview" else "Preparing"})
        tid <- forkIO $ do
          outcome <- try $ if preview
            then runPipeline preview source mixRef profile password status stopRef
            else bracket (forkIO (runAdmin gen profile password status titles emit)) killThread $
                   \_ -> runPipeline preview source mixRef profile password status stopRef
          stopped <- readTVarIO stopRef
          atomically $ modifyTVar' status $ \s -> s
            {phaseName=if stopped then "Idle" else "Failed"
            ,inputMeter=silentMeter,mixMeter=silentMeter
            ,fault=if stopped then "" else case outcome of
                Left ex -> safeFault (ex :: SomeException)
                Right _ -> "Audio pipeline ended"}
          putMVar done ()
        pure (Just (Running gen tid stopRef done mixRef titles))
      command (Stop gen) = modifyMVar_ current $ \old -> case old of
        Just (Running g _ _ _ _ _) | g==gen -> finish old >> pure Nothing
        _ -> pure old
      command (SetTitle gen title) = withMVar current $ \old -> case old of
        Just (Running g _ _ _ _ titles) | g==gen -> do
          accepted <- atomically $ do
            full <- isFullTBQueue titles
            if full then pure False else writeTBQueue titles (T.take 255 title) >> pure True
          unless accepted (emit (TitleResult gen False))
        _ -> emit (TitleResult gen False)
      command (SetMix gen mix) = withMVar current $ \old -> case old of
        Just (Running g _ _ _ ref _) | g==gen && validMix mix -> do
          prior <- readTVarIO ref
          when (micEnabled prior==micEnabled mix && micEndpoint prior==micEndpoint mix) $
            atomically (writeTVar ref mix)
        _ -> pure ()
      command (ResetClip gen) = atomically $ modifyTVar' status $ \s ->
        if sessionId s/=gen then s else s {inputMeter=(inputMeter s){clipped=False,peakL=0,peakR=0},mixMeter=(mixMeter s){clipped=False,peakL=0,peakR=0}}
      command Quit = pure ()
      loop = readRecord stdin >>= \record -> case record of
        Nothing -> pure ()
        Just bytes -> case eitherDecodeStrict' bytes of
          Left _ -> throwIO (userError "Invalid private command")
          Right Quit -> pure ()
          Right cmd@(Stop gen) -> do
            matches <- withMVar current $ \old -> pure $ case old of
              Just (Running g _ _ _ _ _) -> g==gen
              _ -> False
            command cmd
            -- A completed broadcast stop ends this dedicated worker as well.
            -- The viewer observes its process exit before reusing a worker.
            -- Stale STOPs do not terminate a newer session.
            unless matches loop
          Right cmd -> command cmd >> loop
  heartbeat <- forkIO $
    let pulse oldGen oldPhase began = do
          s <- readTVarIO status
          now <- toInteger <$> getMonotonicTimeNSec
          let running=elem (phaseName s) ["Live","Preview"]
              origin | running && (sessionId s/=oldGen || phaseName s/=oldPhase) = now
                     | sessionId s/=oldGen = 0
                     | otherwise = began
              secs=if origin==0 || not (active s) then 0 else fromInteger (div (now-origin) 1000000000)
          emit (State s {elapsedSeconds=secs})
          threadDelay 100000
          pulse (sessionId s) (phaseName s) origin
    in pulse 0 "Idle" 0
  (loop `finally` (modifyMVar_ current (\old -> finish old >> pure Nothing)))
    `finally` killThread heartbeat

safeFault :: SomeException -> T.Text
safeFault ex =
  let message=displayException ex
      known=["source rejected HTTP 401","source rejected HTTP 403","source rejected HTTP 409"
            ,"source address lookup timeout","source connect timeout"
            ,"Selected input stopped producing audio packets","Selected microphone stopped producing audio packets"
            ,"Audio clock missed its bounded deadline"
            ,"Microphone and source sample rates must match","Capture/microphone alignment exceeded one second"
            ,"PCM backlog exceeded one second","Non-finite capture sample","TLS source adapter not yet available"
            ,"SHOUTcast is not yet available","source authentication timeout","source write timeout"
             ,"encoded backlog exceeded two seconds","Active source was unexpectedly padded","Capture requires mono or stereo at 32, 44.1 or 48 kHz"
            ,"source server disconnected","read capture","open selected capture","open MP3 encoder"]
  in case [label | label<-known,T.pack label `T.isInfixOf` T.pack message] of
       "source rejected HTTP 401":_ -> "Destination rejected the source username or password"
       "source rejected HTTP 403":_ -> "Source account is not permitted to publish to this mount"
       "source rejected HTTP 409":_ -> "Destination mount is already in use"
       "source address lookup timeout":_ -> "The source host could not be resolved in time"
       "source connect timeout":_ -> "Could not connect to the streaming server in time"
       "source authentication timeout":_ -> "The server did not confirm source authentication in time"
       "source write timeout":_ -> "The streaming server stopped accepting audio"
       "source server disconnected":_ -> "The streaming server disconnected"
       "Selected input stopped producing audio packets":_ -> "The selected audio input stopped responding"
       "Selected microphone stopped producing audio packets":_ -> "The selected microphone stopped responding"
       "Capture/microphone alignment exceeded one second":_ -> "Audio input buffering exceeded one second; broadcast stopped"
       "PCM backlog exceeded one second":_ -> "Audio processing could not keep up; broadcast stopped"
       "encoded backlog exceeded two seconds":_ -> "The server connection could not keep up; broadcast stopped"
       "Active source was unexpectedly padded":_ -> "Audio continuity check failed; broadcast stopped"
       "Microphone and source sample rates must match":_ -> "Microphone and source formats need matching sample rates"
       "Non-finite capture sample":_ -> "The audio device returned invalid samples"
       "Capture requires mono or stereo at 32, 44.1 or 48 kHz":_ -> "The selected audio format is unsupported; choose mono or stereo at 32, 44.1 or 48 kHz"
       "read capture":_ -> "Audio capture stopped. Check that the selected device is connected and Windows audio is available."
       "open selected capture":_ -> "Could not open the selected device; check its connection, format and privacy permissions"
       "open MP3 encoder":_ -> "Could not start MP3 encoding; check Windows media components and the selected audio format"
       label:_ -> T.pack label
       [] -> "Source, encoder or destination failed. Check selection and profile."
