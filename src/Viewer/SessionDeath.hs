-- | Dead-session detection: a session the grid has dropped must end at the
-- login screen with a readable reason, never hang.
--
-- PIN class: FREE. Everything here is scalar IORefs; no scene thunks are
-- forced. UDP handlers and the caps worker only WRITE; the render thread's
-- 1 s tick is the only reader that acts.
--
-- Definitive signals (act at once): KickUser, an unrequested LogoutReply, the
-- circuit's own 30 s no-packet death, and DisableSimulator for the agent's own
-- region (only when not loading/TP and the circuit then stays silent).
-- Inferred release acts only when two signals agree: seed-cap fetches have been
-- failing for >= 'inferredSpanSec' AND no inbound traffic for >= the same span.
-- Never during TP, crossing, loading or replay.
--
-- OPENGIRL_SESSION_DEATH=0 disables the whole feature; =log runs the detectors
-- and logs what they WOULD do (the false-positive witness mode).
module Viewer.SessionDeath
  ( DeathMode(..)
  , sessionDeathMode
  , noteDefinitive
  , noteDisableSimulator
  , noteCircuitDead
  , noteSeedFail
  , noteSeedOk
  , evaluateSessionDeath
  , firedReason
  , markFired
  , inferredSpanSec
  ) where

import Data.IORef
import GHC.Clock (getMonotonicTime)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

data DeathMode = DeathAct | DeathLogOnly | DeathOff
  deriving (Eq, Show)

{-# NOINLINE sessionDeathMode #-}
sessionDeathMode :: DeathMode
sessionDeathMode = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SESSION_DEATH"
  pure $ case v of
    Just "0"   -> DeathOff
    Just "log" -> DeathLogOnly
    _          -> DeathAct

-- | Seed-fail span and rx-silence span that must BOTH be reached for an
-- inferred release.
inferredSpanSec :: Double
inferredSpanSec = 10.0

-- | DisableSimulator is only believed if the circuit stays silent this long
-- afterwards (a live sim keeps sending).
disableSilenceSec :: Double
disableSilenceSec = 3.0

{-# NOINLINE definitiveRef #-}
definitiveRef :: IORef (Maybe String)
definitiveRef = unsafePerformIO (newIORef Nothing)

-- | (monotonic receipt time, whether the viewer was busy at receipt)
{-# NOINLINE disableRef #-}
disableRef :: IORef (Maybe (Double, Bool))
disableRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE seedFailSinceRef #-}
seedFailSinceRef :: IORef (Maybe Double)
seedFailSinceRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE firedRef #-}
firedRef :: IORef (Maybe String)
firedRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE busyNowRef #-}
busyNowRef :: IORef Bool
busyNowRef = unsafePerformIO (newIORef False)

-- | First definitive reason wins.
noteDefinitive :: String -> IO ()
noteDefinitive why = do
  atomicModifyIORef' definitiveRef $ \m -> (maybe (Just why) Just m, ())
  putStrLn ("[SESSION-DEATH] definitive signal: " ++ why)
  hFlush stdout

-- | Called from the UDP DisableSimulator handler for the main circuit.
noteDisableSimulator :: IO ()
noteDisableSimulator = do
  now <- getMonotonicTime
  busy <- readIORef busyNowRef
  atomicModifyIORef' disableRef $ \m -> (maybe (Just (now, busy)) Just m, ())
  putStrLn ("[SESSION-DEATH] DisableSimulator on main circuit (busy=" ++ show busy ++ ")")
  hFlush stdout

noteCircuitDead :: IO ()
noteCircuitDead = noteDefinitive circuitLostText

circuitLostText :: String
circuitLostText = "The connection to the region was lost (no data from the grid for 30 seconds)."

-- | No inbound packet for this long (not loading / TP / replay) = the session is over.
-- The receive loop's own 30 s check runs only when a recv returns, and recv has no
-- timeout, so a real outage (Wi-Fi off, cable out, NAT drop) never trips it; this tick
-- reads the receipt-time stamp instead (CircuitHealth, -1 until the first packet of an
-- epoch, so it can't fire across a TP).
circuitSilenceSec :: Double
circuitSilenceSec = 30.0

-- | A seed-cap fetch failed (404 / HTTP error). Starts the fail span.
noteSeedFail :: IO ()
noteSeedFail = do
  now <- getMonotonicTime
  atomicModifyIORef' seedFailSinceRef $ \m -> (maybe (Just now) Just m, ())

noteSeedOk :: IO ()
noteSeedOk = writeIORef seedFailSinceRef Nothing

firedReason :: IO (Maybe String)
firedReason = readIORef firedRef

markFired :: String -> IO ()
markFired = writeIORef firedRef . Just

-- | Called from the render thread's 1 s tick. @busy@ = loading screen, TP in
-- flight or replay; @rxAgeSec@ = seconds since the last inbound packet.
-- Returns the user-facing reason when the session must end now.
evaluateSessionDeath :: Bool -> Double -> IO (Maybe String)
evaluateSessionDeath busy rxAgeSec
  | sessionDeathMode == DeathOff = pure Nothing
  | otherwise = do
      writeIORef busyNowRef busy
      now <- getMonotonicTime
      prior <- readIORef firedRef
      case prior of
        Just _ -> pure Nothing
        Nothing -> do
          defi <- readIORef definitiveRef
          dis  <- readIORef disableRef
          sf   <- readIORef seedFailSinceRef
          let disableOk = case dis of
                Just (t, busyThen) | not busyThen && not busy
                                   , rxAgeSec >= disableSilenceSec
                                   , now - t >= 0 -> True
                _ -> False
              inferredOk = case sf of
                Just t0 | not busy
                        , now - t0 >= inferredSpanSec
                        , rxAgeSec >= inferredSpanSec -> True
                _ -> False
              verdict = case () of
                _ | Just why <- defi -> Just ("definitive", why)
                  | disableOk -> Just ("definitive",
                      "The grid closed your region connection.")
                  | not busy && rxAgeSec >= circuitSilenceSec -> Just ("definitive", circuitLostText)
                  | inferredOk -> Just ("inferred",
                      "The grid no longer recognises this session (it may have been signed in elsewhere).")
                  | otherwise -> Nothing
          case verdict of
            Nothing -> pure Nothing
            Just (kind, why) -> do
              putStrLn ("[SESSION-DEATH] " ++ kind ++ " verdict ("
                        ++ (if sessionDeathMode == DeathLogOnly then "LOG-ONLY, no action" else "acting")
                        ++ "): " ++ why ++ " rxAge=" ++ show rxAgeSec)
              hFlush stdout
              if sessionDeathMode == DeathLogOnly
                then do
                  -- log once per signal class, then forget the evidence
                  writeIORef definitiveRef Nothing
                  writeIORef disableRef Nothing
                  writeIORef seedFailSinceRef Nothing
                  pure Nothing
                else do
                  writeIORef firedRef (Just why)
                  pure (Just why)
