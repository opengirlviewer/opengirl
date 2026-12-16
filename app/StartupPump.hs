{-# LANGUAGE ScopedTypeVariables, BangPatterns, PatternSynonyms #-}

-- | StartupPump — keep the WORLD window's message queue pumped from
-- CreateWindow to the first world frame (owner bug 2026-09-28, lane B).
--
-- WHY
-- ---
-- The world window is created on the main thread (the render thread, hs-render),
-- and only that thread can pump its queue. From CreateWindow until the frame loop's
-- first 'pumpMessages', the main thread ran a long synchronous startup (caps wait,
-- the InterestList reset over HTTP, Vulkan init, terrain/water/logo, the startup
-- teleport) and pumped NOTHING. Windows marks a window whose thread has not read its
-- queue for 5 s as hung: IsHungAppWindow true, ghosted "Not Responding", and a click
-- or close in that state ends in WER AppHangB1. Measured 2026-09-28 on EVERY build:
-- BoxName ~63 s hung; BoxName longer (the owner's session closed as AppHangB1).
--
-- HOW (two tools, both main-thread-only, both inert after the first frame)
-- ------------------------------------------------------------------------
-- * 'startupPump' label — a CHECKPOINT: drain the queue now. Called between the
--   main-thread-pinned startup steps (PIN_RENDER / PIN_ENGINE work stays exactly
--   where it was, on this thread; the pump runs AROUND it, never inside it).
-- * 'withPumping' label act — for a step that is only a WAIT on thread-agnostic IO
--   (an MVar, an HTTP round trip): run it on a worker thread and pump every
--   'pumpSliceUs' until it finishes. Its result or exception is re-raised on main,
--   so the caller's control flow is unchanged. Never use it for Vulkan, palette,
--   ImGui or scene work: those are PIN_RENDER/PIN_ENGINE and must not move.
-- * 'withPumpingDeadline' label us act — the same, with a deadline the WAITER enforces
--   (System.Timeout cannot interrupt a blocked socket read on Windows; see below).
--   This, not the pump, is what shortens startup: the IL reset's 61 s becomes <= 10 s.
--
-- PIN class: every node here is PIN_RENDER (it pumps the render thread's own queue,
-- and the WndProc it dispatches to already runs on this thread every frame). The
-- worker 'withPumping' forks forces nothing shared: it runs only the IO action it is
-- handed (an HTTP request, an MVar read), whose result is returned as an MVar value.
--
-- WM_QUIT pulled by a startup pump sets the running flag False, exactly as the frame
-- loop's pump does, so a close during startup is not lost: startup runs to the frame
-- loop, which then exits at once.
--
-- WITNESS: 'startupPumpFinish' (first world frame) prints one [STARTPUMP] line with
-- the span, the number of pumps, the largest gap between two pumps and the two
-- checkpoints around it, plus a per-checkpoint timeline. maxGapMs is the in-process
-- twin of the external IsHungAppWindow probe (5 s = hung).
--
-- OPT-OUT: OPENGIRL_STARTUP_PUMP=0 restores the old behaviour byte-for-byte on the
-- message queue (no pump before the frame loop; 'withPumping' runs its action inline
-- on main). The gap accounting still runs in that arm, so it is also the NEGATIVE
-- CONTROL: the witness must report a multi-second maxGapMs and the probe must see
-- hung samples.
module StartupPump
  ( startupPumpInit
  , startupPump
  , withPumping
  , withPumpingDeadline
  , withPumpingDeadlineProgress
  , startupPumpFinish
  , startupPumpActive
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception (SomeException, throwIO, try)
import System.Timeout (timeout)
import Control.Monad (when)
import Data.IORef
import GHC.Clock (getMonotonicTimeNSec)
import Data.Word (Word64)
import Foreign (alloca, peek)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Win32 (MSG(..), peekMessage, translateMessage, dispatchMessage, pattern WM_QUIT)

data PumpState = PumpState
  { psOn       :: !Bool            -- ^ False = opt-out arm: account, but never pump
  , psRunning  :: !(IORef Bool)    -- ^ the frame loop's running flag (WM_QUIT -> False)
  , psStartNs  :: !Word64          -- ^ world window creation
  , psLastNs   :: !Word64          -- ^ last checkpoint
  , psLastLbl  :: !String
  , psPumps    :: !Int
  , psMsgs     :: !Int             -- ^ messages dispatched
  , psMaxGapNs :: !Word64
  , psMaxGapAt :: !String          -- ^ "before->after" around the largest gap
  , psTimeline :: ![(String, Word64)]   -- ^ newest first
  }

{-# NOINLINE gPump #-}
gPump :: IORef (Maybe PumpState)
gPump = unsafePerformIO (newIORef Nothing)

-- | Pump cadence inside 'withPumping'. 15 ms keeps the window responsive (and the
-- splash-covered world window repaints) without measurable CPU.
pumpSliceUs :: Int
pumpSliceUs = 15000

-- | Arm at world-window creation. Main thread.
startupPumpInit :: IORef Bool -> IO ()
startupPumpInit runningRef = do
  optOut <- lookupEnv "OPENGIRL_STARTUP_PUMP"
  now <- getMonotonicTimeNSec
  let on = optOut `notElem` [Just "0", Just "off", Just "false"]
  writeIORef gPump $ Just PumpState
    { psOn = on, psRunning = runningRef, psStartNs = now, psLastNs = now
    , psLastLbl = "create-window", psPumps = 0, psMsgs = 0
    , psMaxGapNs = 0, psMaxGapAt = "-", psTimeline = [("create-window", 0)] }
  putStrLn $ "[STARTPUMP] armed " ++ (if on then "ON (default; OPENGIRL_STARTUP_PUMP=0 opts out)"
                                             else "OFF (OPENGIRL_STARTUP_PUMP=0: no pump until the frame loop -- NEGCTL arm)")
  hFlush stdout

-- | True between 'startupPumpInit' and 'startupPumpFinish'.
startupPumpActive :: IO Bool
startupPumpActive = maybe False (const True) <$> readIORef gPump

-- | Drain the calling thread's queue (PeekMessage/PM_REMOVE loop, same as the frame
-- loop's pumpMessages). Returns the number of messages dispatched.
drain :: IORef Bool -> IO Int
drain runningRef = alloca $ \msgPtr -> do
  let go !n = do
        got <- peekMessage msgPtr
        if not got then pure n else do
          m <- peek msgPtr
          when (msgMessage m == WM_QUIT) $ writeIORef runningRef False
          translateMessage msgPtr
          dispatchMessage msgPtr
          go (n + 1)
  go (0 :: Int)

-- | Checkpoint: account the gap since the previous one, then pump (unless opted out).
-- No-op outside the startup window. Main thread only.
startupPump :: String -> IO ()
startupPump label = do
  mst <- readIORef gPump
  case mst of
    Nothing -> pure ()
    Just st -> do
      now <- getMonotonicTimeNSec
      n <- if psOn st then drain (psRunning st) else pure 0
      let gap = now - psLastNs st
          bigger = gap > psMaxGapNs st
      writeIORef gPump $ Just st
        { psLastNs = now, psLastLbl = label
        , psPumps = psPumps st + (if psOn st then 1 else 0)
        , psMsgs = psMsgs st + n
        , psMaxGapNs = if bigger then gap else psMaxGapNs st
        , psMaxGapAt = if bigger then psLastLbl st ++ "->" ++ label else psMaxGapAt st
        , psTimeline = case psTimeline st of
            ((l, _) : _) | l == label -> psTimeline st     -- repeated slice checkpoints collapse
            tl -> (label, now - psStartNs st) : tl
        }

-- | Run a thread-agnostic IO action (a wait on an MVar, an HTTP round trip) on a
-- worker while the main thread keeps pumping; re-raise its exception on main.
-- Outside the startup window, or in the opt-out arm, it runs inline (old behaviour).
withPumping :: String -> IO a -> IO a
withPumping label act = do
  mst <- readIORef gPump
  case mst of
    Just st | psOn st -> do
      startupPump (label ++ ":begin")
      box <- newEmptyMVar
      _ <- forkIO (try act >>= putMVar box)
      let wait = do
            r <- tryTakeMVar box
            case r of
              Just (Right a) -> pure a
              Just (Left (e :: SomeException)) -> throwIO e
              Nothing -> do
                threadDelay pumpSliceUs
                startupPump label
                wait
      a <- wait
      startupPump (label ++ ":end")
      pure a
    _ -> do
      a <- act
      startupPump label
      pure a

-- | A deadline that actually fires, for a thread-agnostic network step.
--
-- 'System.Timeout.timeout' cannot interrupt a thread blocked in a SAFE foreign call:
-- the async exception waits until the call returns. On Windows every socket recv/send
-- in the threaded RTS is such a call (network -> GHC.IO.FD blocking read; there is no
-- readiness-based IO manager for sockets there), so @timeout n (http ...)@ waits for
-- the server however long it takes. Measured 2026-09-29: the InterestList cap answers
-- each request after ~30 s, and the startup reset's "10 s timeout" never fired once.
--
-- Here the WAITER enforces the deadline instead of throwing into the blocked thread:
-- the action runs on a worker, main pumps and waits at most @us@ microseconds, then
-- proceeds with 'Nothing'; the worker is left to finish on its own and its late
-- result is dropped (an exception it raises after the deadline is dropped too).
-- Opt-out arm (OPENGIRL_STARTUP_PUMP=0): the old code exactly, @timeout us act@ inline.
withPumpingDeadline :: String -> Int -> IO a -> IO (Maybe a)
withPumpingDeadline label us = withPumpingDeadlineProgress label us (\_ -> pure ())

-- | 'withPumpingDeadline', reporting elapsed / deadline (0..1) to @progress@ on every pump slice while it waits
-- (the splash fills the step's band with it: the step is over by the deadline). Opt-out arm: no reports.
withPumpingDeadlineProgress :: String -> Int -> (Double -> IO ()) -> IO a -> IO (Maybe a)
withPumpingDeadlineProgress label us progress act = do
  mst <- readIORef gPump
  case mst of
    Just st | not (psOn st) -> do
      r <- timeout us act
      startupPump label
      pure r
    _ -> do
      startupPump (label ++ ":begin")
      t0 <- getMonotonicTimeNSec
      box <- newEmptyMVar
      _ <- forkIO (try act >>= putMVar box)
      let deadline = t0 + fromIntegral us * 1000
          wait = do
            r <- tryTakeMVar box
            case r of
              Just (Right a) -> pure (Just a)
              Just (Left (e :: SomeException)) -> throwIO e
              Nothing -> do
                now <- getMonotonicTimeNSec
                if now >= deadline then pure Nothing else do
                  progress (fromIntegral (now - t0) / (fromIntegral us * 1000))
                  threadDelay pumpSliceUs
                  startupPump label
                  wait
      r <- wait
      startupPump (label ++ (if null r then ":deadline" else ":end"))
      pure r

-- | First world frame: print the witness and disarm. Main thread.
startupPumpFinish :: IO ()
startupPumpFinish = do
  startupPump "first-frame"
  mst <- readIORef gPump
  case mst of
    Nothing -> pure ()
    Just st -> do
      writeIORef gPump Nothing
      let ms x = show ((fromIntegral x :: Double) / 1.0e6)
          msI x = show (x `div` 1000000)
      putStrLn $ "[STARTPUMP] done mode=" ++ (if psOn st then "ON" else "OFF(negctl)")
              ++ " spanMs=" ++ msI (psLastNs st - psStartNs st)
              ++ " pumps=" ++ show (psPumps st) ++ " msgs=" ++ show (psMsgs st)
              ++ " maxGapMs=" ++ ms (psMaxGapNs st) ++ " at=" ++ psMaxGapAt st
              ++ " hungRisk=" ++ (if psMaxGapNs st >= 5000000000 then "YES(>=5s)" else "no")
      putStrLn $ "[STARTPUMP] timeline(ms) "
              ++ unwords [ l ++ "@" ++ msI t | (l, t) <- reverse (psTimeline st) ]
      hFlush stdout
