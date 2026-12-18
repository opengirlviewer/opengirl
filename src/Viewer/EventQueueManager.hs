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
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Conc (threadStatus, ThreadStatus(..))
import System.IO (hFlush, stdout)
import qualified Data.Map.Strict as Map
import Control.Concurrent.MVar (readMVar, swapMVar, MVar)
import qualified Viewer.ReplayHttpClient as HC

import Viewer.EventQueue (EQCallback, runEventQueue)
import Viewer.Capabilities (requestCapabilitiesOnce)
import Viewer.SeedRetry (SeedRetry(..), SeedRetryEnd(..), runSeedRetry)
import qualified Viewer.SessionDeath as SD
import qualified Viewer.CircuitHealth as CH
import Viewer.TeleportFFI (teleportGetPhase)

-- | Fixed origin for the re-try clock ('srNowSec' only needs differences).
t0Epoch :: UTCTime
t0Epoch = posixSecondsToUTCTime 0

-- | Restart bookkeeping for the health checker. One per session.
data EqgHealthState = EqgHealthState
  { ehRestarts    :: !(IORef Int)
  , ehLastRestart :: !(IORef (Maybe UTCTime))
  , ehWorkerBusy  :: !(IORef Bool)
  , ehTpSince     :: !(IORef (Maybe UTCTime))  -- ^ [TPFIX] first tick that saw TP phase 2..5
  , ehTpLogged    :: !(IORef Word32)           -- ^ [TPFIX] phase last logged as skipped (0 none)
  , ehUserLines   :: !(IORef [String])         -- ^ lines the seed worker wants shown; the health tick
                                               --   (render thread) hands them to the user sink
  , ehRecovered   :: !(IORef (Maybe (Map.Map String String)))
                                               -- ^ [SEEDRETRY] caps the worker re-fetched; the health tick
                                               --   applies them to the region on the render thread
  }

newEqgHealthState :: IO EqgHealthState
newEqgHealthState = EqgHealthState <$> newIORef 0 <*> newIORef Nothing <*> newIORef False
                                   <*> newIORef Nothing <*> newIORef 0 <*> newIORef []
                                   <*> newIORef Nothing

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
--   #1   : refork the cached capsMVar URL (plain thread death). Skipped when capsMVar has
--          no EventQueueGet at all (a teleport whose fast seed tries all failed): straight to #2.
--   #2+  : that URL is evidently dead — a WORKER re-POSTs the region's seed cap
--          for a fresh EventQueueGet URL (Viewer.SeedRetry: 2 s, then 10 s, then 30 s, for as
--          long as the region is current; no count limit). A sim that still owns our agent
--          re-registers the cap; a sim that RELEASED us cannot. The user hears one plain line
--          once it has failed for 20 s, and one when it works again. On success the fresh caps
--          are applied to the region (all of them, not only EventQueueGet) on the next tick.
--          Each failure feeds Viewer.SessionDeath, which ends the session to the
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
                      -> (Map.Map String String -> IO ())  -- ^ apply re-fetched caps to the region (render thread)
                      -> CH.CircuitHealth
                      -> EqgHealthState
                      -> EQCallback
                      -> IO ()
checkEventQueueHealth httpMgrLong httpMgrShort eqgTidRef eqgStopRef capsMVar
                      seedCapRef capNames notifyUser applyCaps circuitHealth hs eqCb = do
  tpOwned <- tpGuardTick hs   -- [TPFIX] every tick, so phase entry is timed even while the loop lives
  recovered <- atomicModifyIORef' (ehRecovered hs) (\m -> (Nothing, m))
  case recovered of   -- [SEEDRETRY] PIN_RENDER: the caps apply touches renderer/inventory state
    Just fresh -> do
      putStrLn $ "[EQG-HEALTH] applying " ++ show (Map.size fresh) ++ " re-fetched caps to the region"
      hFlush stdout
      applyCaps fresh
    Nothing -> pure ()
  lines' <- atomicModifyIORef' (ehUserLines hs) (\ls -> ([], reverse ls))
  mapM_ notifyUser lines'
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
      capsNow <- readMVar capsMVar
      if n < 2 && Map.member "EventQueueGet" capsNow
        then forkEqg ("Thread dead (" ++ reason ++ "), restart #" ++ show n) n capsNow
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
          _ <- forkIO $ capsWorker n epoch0
                          `finally` writeIORef (ehWorkerBusy hs) False
          pure ()
    -- The schedule and the user lines live in Viewer.Capabilities.runSeedRetry (tested there);
    -- this wires it to the session.
    capsWorker n epoch0 = do
      end <- runSeedRetry SeedRetry
        { srPost     = do seed <- readIORef seedCapRef
                          requestCapabilitiesOnce httpMgrShort seed capNames
        , srSleepUs  = threadDelay
        , srNowSec   = do t <- getCurrentTime
                          pure (realToFrac (diffUTCTime t t0Epoch))
        , srStop     = stopReason epoch0
        , srOnFail   = \msg -> do
            SD.noteSeedFail
            putStrLn ("[EQG-HEALTH] " ++ msg)
            hFlush stdout
        , srGotCaps  = \fresh -> do
            SD.noteSeedOk
            _ <- swapMVar capsMVar fresh
            writeIORef (ehRecovered hs) (Just fresh)   -- applied by the next health tick
            forkEqg "Re-fetched caps from seed (fresh EventQueueGet URL)" n fresh
        , srTellUser = tellUser
        }
      case end of
        SeedRetryGotQueue  -> pure ()
        SeedRetryStopped _ -> SD.noteSeedOk   -- region changed / EQG healthy / session ended / TP owns the queue: no span
    tellUser msg = atomicModifyIORef' (ehUserLines hs) (\ls -> (msg : ls, ()))
    stopReason epoch0 = do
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
      pure $ case () of
        _ | epochNow /= epoch0 -> Just "region changed"
          | eqgRunning         -> Just "event queue running"
          | null seed          -> Just "no seed"
          | fired /= Nothing   -> Just "session ended"
          | tpOwned            -> Just "teleport owns the queue"
          | otherwise          -> Nothing
