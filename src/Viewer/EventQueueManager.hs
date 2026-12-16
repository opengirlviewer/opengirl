{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | EventQueueGet lifecycle management.
-- Handles starting, health-checking, and restarting the EQG long-poll thread.
-- Extracted from OpenGirl.hs Phase 0D.
--
-- 2026-08-02 wedge rework: the health checker used to blind-refork the SAME
-- cap URL from capsMVar forever. In the wedged session the sim had
-- deregistered that cap (410 then 404), so every ~600 frames it re-forked a
-- loop that could only 404 — for 20 minutes, silently, while teleports and
-- IMs were dead grid-side. Restarts now escalate: cached URL first, then a
-- seed-cap re-fetch for a FRESH EventQueueGet URL, then a user-visible
-- "session is broken, relog" warning while still retrying (auto-heal if the
-- sim restores us).
module Viewer.EventQueueManager
  ( startEventQueue
  , stopEventQueue
  , checkEventQueueHealth
  , EqgHealthState
  , newEqgHealthState
  ) where

import Data.IORef
import Data.Word (Word32)
import Control.Concurrent (forkIO, threadDelay, ThreadId)
import Control.Exception (finally)
import Control.Monad (when)
import Data.Time (UTCTime, NominalDiffTime, getCurrentTime, diffUTCTime)
import GHC.Conc (threadStatus, ThreadStatus(..))
import System.IO (hFlush, stdout)
import qualified Data.Map.Strict as Map
import Control.Concurrent.MVar (readMVar, swapMVar, MVar)
import qualified Viewer.ReplayHttpClient as HC

import Viewer.EventQueue (EQCallback, runEventQueue)
import Viewer.Capabilities (requestCapabilitiesOnce)
import qualified Viewer.SessionDeath as SD
import qualified Viewer.CircuitHealth as CH
import Viewer.TeleportFFI (teleportGetPhase)

-- | Restart bookkeeping for the health checker. One per session.
data EqgHealthState = EqgHealthState
  { ehRestarts    :: !(IORef Int)
  , ehLastRestart :: !(IORef (Maybe UTCTime))
  , ehWorkerBusy  :: !(IORef Bool)
  , ehTpSince     :: !(IORef (Maybe UTCTime))  -- ^ [TPFIX] first tick that saw TP phase 2..5
  , ehTpLogged    :: !(IORef Word32)           -- ^ [TPFIX] phase last logged as skipped (0 none)
  }

newEqgHealthState :: IO EqgHealthState
newEqgHealthState = EqgHealthState <$> newIORef 0 <*> newIORef Nothing <*> newIORef False
                                   <*> newIORef Nothing <*> newIORef 0

-- | [TPFIX] 2026-11-08 (rowe2 TP 2 hang). While a teleport owns the event queue the health checker
-- must not restart it: C++ TP phase Pending 2 .. Loading 5 (engine/teleport_handler.h). TeleportFinish
-- and CrossedRegion call teleportSetPending on the EQ thread BEFORE the old loop releases its queue and
-- exits (EventQueue.hs dispatchEvents), so a handoff exit is always seen here as guarded. A restart in
-- that window re-polled the RELEASED origin queue, and TP Phase 1 then blocked killing that poll.
-- Requested (1) is not guarded: the queue must live to deliver TeleportFinish. Idle / Complete /
-- Failed are not guarded: today's escalation stays for a failed TP. BOUNDED: 90 s from the first tick
-- that saw phase 2..5 (a TP path with no proven bound, e.g. the synchronous caps fetch), then
-- "[EQG-HEALTH] guard expired" and restarts resume. PIN class FREE (an atomic C++ load + POD IORefs).
tpGuardMaxSec :: NominalDiffTime
tpGuardMaxSec = 90

tpGuardExpiredTag :: Word32
tpGuardExpiredTag = 0xFFFFFFFF

tpPhaseOwnsQueue :: Word32 -> Bool
tpPhaseOwnsQueue ph = ph >= 2 && ph <= 5

-- | Every health tick: tracks entry into phase 2..5, logs the expiry once. True = do not restart.
tpGuardTick :: EqgHealthState -> IO Bool
tpGuardTick hs = do
  ph <- teleportGetPhase
  if not (tpPhaseOwnsQueue ph)
    then do
      writeIORef (ehTpSince hs) Nothing
      writeIORef (ehTpLogged hs) 0
      pure False
    else do
      now <- getCurrentTime
      mSince <- readIORef (ehTpSince hs)
      case mSince of
        Nothing -> writeIORef (ehTpSince hs) (Just now) >> pure True
        Just t0
          | diffUTCTime now t0 <= tpGuardMaxSec -> pure True
          | otherwise -> do
              logged <- readIORef (ehTpLogged hs)
              when (logged /= tpGuardExpiredTag) $ do
                writeIORef (ehTpLogged hs) tpGuardExpiredTag
                putStrLn $ "[EQG-HEALTH] guard expired: TP phase=" ++ show ph
                         ++ " held > 90 s, health restarts resume"
                hFlush stdout
              pure False

-- | Read-only twin for the seed re-fetch worker (its own thread): no writes, same answer.
tpGuardPeek :: EqgHealthState -> IO Bool
tpGuardPeek hs = do
  ph <- teleportGetPhase
  if not (tpPhaseOwnsQueue ph)
    then pure False
    else do
      now <- getCurrentTime
      mSince <- readIORef (ehTpSince hs)
      pure (maybe True (\t0 -> diffUTCTime now t0 <= tpGuardMaxSec) mSince)

-- | Start the EventQueueGet long-poll loop.
-- Returns True if started successfully, False if capability not available.
-- BUG-A5-008 fix: takes a shared long-poll HC.Manager rather than creating
-- a fresh one. Previously each call to startEventQueue (and each
-- checkEventQueueHealth restart) created a new Manager that was never
-- explicitly closed — leaking sockets/connections across the session.
{-# INLINE startEventQueue #-}
startEventQueue :: HC.Manager
                -> String
                -> Map.Map String String
                -> CH.CircuitHealth
                -> EQCallback
                -> IORef (Maybe (IORef Bool))
                -> IORef (Maybe ThreadId)
                -> IO Bool
startEventQueue httpMgrLong label caps circuitHealth eqCb eqgStopRef eqgTidRef =
  case Map.lookup "EventQueueGet" caps of
    Nothing -> do
      putStrLn "[EQG] EventQueueGet capability not available"
      hFlush stdout
      pure False
    Just eqgUrl -> do
      eqgAlive <- newIORef True
      writeIORef eqgStopRef (Just eqgAlive)
      tid <- forkIO $ runEventQueue httpMgrLong label eqgUrl eqgAlive circuitHealth eqCb
      writeIORef eqgTidRef (Just tid)
      putStrLn "[Main] EventQueueGet loop forked."
      hFlush stdout
      pure True

-- | Stop the EventQueueGet thread by setting its alive flag to False.
-- NOTE: cooperative only — a loop blocked in a long-poll notices at
-- poll-return (up to 60s). The teleport path additionally killThreads the
-- loop (see TeleportHandler Phase 1); the loop's exit path sends the
-- done=true release either way.
{-# INLINE stopEventQueue #-}
stopEventQueue :: IORef (Maybe (IORef Bool)) -> IO ()
stopEventQueue eqgStopRef = do
  curStop <- readIORef eqgStopRef
  case curStop of
    Just ref -> writeIORef ref False
    Nothing  -> pure ()

-- | Check EQG thread health and restart if dead.
-- Should be called periodically (every ~600 frames).
-- Without EQG, TeleportFinish events are never delivered.
--
-- Escalation ladder (restart streak resets after 10min without a death):
--   #1   : refork the cached capsMVar URL (plain thread death).
--   #2+  : that URL is evidently dead — a WORKER re-POSTs the region's seed cap
--          (single attempts, ~2 s apart) for a fresh EventQueueGet URL. A sim
--          that still owns our agent re-registers the cap; a sim that RELEASED
--          us cannot. The user is warned once when the worker starts, and each
--          failure feeds Viewer.SessionDeath, which ends the session to the
--          login screen when the grid has evidently dropped us.
{-# INLINE checkEventQueueHealth #-}
checkEventQueueHealth :: HC.Manager           -- ^ long-poll manager (EQ loop)
                      -> HC.Manager           -- ^ short-request manager (seed re-fetch)
                      -> IORef (Maybe ThreadId)
                      -> IORef (Maybe (IORef Bool))
                      -> MVar (Map.Map String String)
                      -> IORef String         -- ^ current region's seed-cap URL
                      -> [String]             -- ^ cap names for seed re-fetch
                      -> (String -> IO ())    -- ^ user-visible warning sink
                      -> CH.CircuitHealth
                      -> EqgHealthState
                      -> EQCallback
                      -> IO ()
checkEventQueueHealth httpMgrLong httpMgrShort eqgTidRef eqgStopRef capsMVar
                      seedCapRef capNames notifyUser circuitHealth hs eqCb = do
  tpOwned <- tpGuardTick hs   -- [TPFIX] every tick, so phase entry is timed even while the loop lives
  mTid <- readIORef eqgTidRef
  case mTid of
    Nothing -> pure ()
    Just tid -> do
      st <- threadStatus tid
      case st of
        ThreadFinished -> restartOrSkip tpOwned "finished"
        ThreadDied     -> restartOrSkip tpOwned "died"
        _              -> pure ()
  where
    restartOrSkip tpOwned reason
      | tpOwned = do
          ph <- teleportGetPhase
          logged <- readIORef (ehTpLogged hs)
          when (logged /= ph && tpPhaseOwnsQueue ph) $ do
            writeIORef (ehTpLogged hs) ph
            putStrLn $ "[EQG-HEALTH] restart skipped (thread " ++ reason ++ "): TP phase="
                     ++ show ph ++ " owns the queue"
            hFlush stdout
      | otherwise = restartEQG reason
    restartEQG reason = do
      busy <- readIORef (ehWorkerBusy hs)
      if busy then pure () else restartEQG' reason
    restartEQG' reason = do
      now <- getCurrentTime
      mLast <- readIORef (ehLastRestart hs)
      case mLast of
        Just t | diffUTCTime now t > 600 -> writeIORef (ehRestarts hs) 0
        _ -> pure ()
      writeIORef (ehLastRestart hs) (Just now)
      n <- atomicModifyIORef' (ehRestarts hs) (\k -> (k + 1, k + 1))
      CH.circuitHealthNoteEqgRestart circuitHealth
      if n < 2
        then do
          capsNow <- readMVar capsMVar
          forkEqg ("Thread dead (" ++ reason ++ "), restart #" ++ show n) n capsNow
        else spawnCapsWorker n
    forkEqg msg n capsNow =
      case Map.lookup "EventQueueGet" capsNow of
        Nothing -> pure ()
        Just eqgUrl -> do
          putStrLn $ "[EQG-HEALTH] " ++ msg
          hFlush stdout
          eqgAlive' <- newIORef True
          writeIORef eqgStopRef (Just eqgAlive')
          tid' <- forkIO $ runEventQueue httpMgrLong ("health" ++ show n) eqgUrl eqgAlive' circuitHealth eqCb
          writeIORef eqgTidRef (Just tid')
    -- Cached URL is evidently dead (restart #2+). The seed re-fetch used to run
    -- synchronously HERE (render thread), up to ~62 s per call of 404 retries —
    -- the viewer hung. It now runs on a worker: single attempts every 2 s, each
    -- result feeding Viewer.SessionDeath's inferred-release detector.
    -- PIN class FREE: POD in/out (URL strings, caps map), forces no scene thunks.
    spawnCapsWorker n = do
      already <- atomicModifyIORef' (ehWorkerBusy hs) (\b -> (True, b))
      if already
        then pure ()
        else do
          epoch0 <- CH.circuitHealthEpoch circuitHealth
          notifyUser $ "The connection to the region stopped working (try #"
                     ++ show n ++ "). Trying to reconnect. If the grid has ended"
                     ++ " this session, you will go back to the login screen."
          _ <- forkIO $ capsWorker n epoch0 (0 :: Int)
                          `finally` writeIORef (ehWorkerBusy hs) False
          pure ()
    capsWorker n epoch0 attempt = do
      epochNow <- CH.circuitHealthEpoch circuitHealth
      fired <- SD.firedReason
      mTid <- readIORef eqgTidRef
      eqgRunning <- case mTid of
        Nothing  -> pure False
        Just tid -> do
          st <- threadStatus tid
          pure (st /= ThreadFinished && st /= ThreadDied)
      seed <- readIORef seedCapRef
      tpOwned <- tpGuardPeek hs   -- [TPFIX] a TP owns the queue: never forkEqg over it
      let giveUp = epochNow /= epoch0 || eqgRunning || null seed
                   || fired /= Nothing || attempt >= 150 || tpOwned
      if giveUp
        then SD.noteSeedOk   -- region changed / EQG healthy / session ended / TP owns the queue: no span
        else do
          r <- requestCapabilitiesOnce httpMgrShort seed capNames
          case r of
            Right fresh | Map.member "EventQueueGet" fresh -> do
              SD.noteSeedOk
              _ <- swapMVar capsMVar fresh
              forkEqg "Re-fetched caps from seed (fresh EventQueueGet URL)" n fresh
            Right _ -> do
              SD.noteSeedFail
              putStrLn "[EQG-HEALTH] Seed re-fetch returned no EventQueueGet — sim has released this agent"
              hFlush stdout
              retryLater n epoch0 attempt
            Left e -> do
              SD.noteSeedFail
              putStrLn $ "[EQG-HEALTH] Seed re-fetch failed: " ++ e
              hFlush stdout
              retryLater n epoch0 attempt
    retryLater n epoch0 attempt = do
      threadDelay (if attempt < 30 then 2000000 else 10000000)
      capsWorker n epoch0 (attempt + 1)
