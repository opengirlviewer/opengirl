module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

import qualified Viewer.CircuitHealth as CH

assertCase :: String -> Bool -> IO Int
assertCase label passed = do
  unless passed $ do
    putStrLn $ "[CIRCUIT-HEALTH-SELFTEST] FAIL " ++ label
    exitFailure
  pure 1

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  health <- CH.newCircuitHealthAt True 0
  epoch <- CH.circuitHealthEpoch health

  -- Flood + resend firing control: 600 packets arrive in a supplied one-second
  -- window, with one packet marked as a protocol resend.
  forM_ [1 .. 600 :: Int] $ \i ->
    CH.circuitHealthNoteRxAt health epoch 1 1024 (i == 1)
  flood <- CH.circuitHealthSampleAt health 1

  -- EQG controls: force a live polling state plus both timeout and restart
  -- counters. These are direct telemetry injections; no HTTP request is made.
  loopId <- CH.circuitHealthEqgStart health "selftest"
  CH.circuitHealthEqgSetPhase health loopId CH.EqgPolling
  CH.circuitHealthNoteEqgTimeout health loopId
  CH.circuitHealthNoteEqgRestart health

  -- UDP stale-timeout + last-RX stall control. Last RX was t=1; sampling t=7
  -- crosses the five-second observation threshold without sleeping.
  CH.circuitHealthNoteStaleTimeout health
  stalled <- CH.circuitHealthSampleAt health 7
  let floodLine = CH.formatCircuitFlood flood
      stallLine = CH.formatCircuitStall stalled
      healthLine = CH.formatCircuitHealth stalled
      hudLine = CH.formatHudKillCorrelation stalled [42, 99]

  counts <- sequence
    [ assertCase "last-received-age" (CH.chsLastRxAgeSec stalled == 6)
    , assertCase "rx-rate-flood" (CH.chsFloodFired flood && CH.chsRxPps flood == 600)
    , assertCase "resent-counter" (CH.chsResentPackets stalled == 1)
    , assertCase "stale-timeout-counter" (CH.chsStaleTimeouts stalled == 1)
    , assertCase "eqg-poll-state" (CH.chsEqgLabel stalled == "selftest"
                                    && CH.chsEqgPhase stalled == CH.EqgPolling)
    , assertCase "eqg-timeout-counter" (CH.chsEqgTimeouts stalled == 1)
    , assertCase "eqg-restart-counter" (CH.chsEqgRestarts stalled == 1)
    , assertCase "stall-marker" (CH.chsStallFired stalled
                                  && "[CIRCUIT-STALL]" `isInfixOf` stallLine)
    , assertCase "flood-marker" ("[RX-FLOOD]" `isInfixOf` floodLine)
    , assertCase "hud-kill-correlation" ("[CIRCUIT-HUD-KILL]" `isInfixOf` hudLine
                                          && "lids=[42,99]" `isInfixOf` hudLine
                                          && "eqgRestarts=1" `isInfixOf` hudLine)
    ]

  -- Epoch reset control: counters and EQG state cannot leak across teleport.
  epoch2 <- CH.circuitHealthResetAt health 8
  CH.circuitHealthNoteRxAt health epoch 9 2048 True
  resetSnapshot <- CH.circuitHealthPeekAt health 8
  resetCount <- assertCase "per-circuit-reset"
    (epoch2 == epoch + 1
     && CH.chsRxPackets resetSnapshot == 0
     && CH.chsResentPackets resetSnapshot == 0
     && CH.chsEqgPhase resetSnapshot == CH.EqgStopped)

  -- Opt-out control: the disabled constructor must accept the same probes while
  -- retaining an all-zero snapshot.
  disabled <- CH.newCircuitHealthAt False 0
  disabledEpoch <- CH.circuitHealthEpoch disabled
  CH.circuitHealthNoteRxAt disabled disabledEpoch 1 4096 True
  CH.circuitHealthNoteStaleTimeout disabled
  disabledLoop <- CH.circuitHealthEqgStart disabled "disabled"
  CH.circuitHealthEqgSetPhase disabled disabledLoop CH.EqgPolling
  CH.circuitHealthNoteEqgTimeout disabled disabledLoop
  CH.circuitHealthNoteEqgRestart disabled
  disabledSnapshot <- CH.circuitHealthSampleAt disabled 7
  disabledCount <- assertCase "explicit-opt-out"
    (CH.chsRxPackets disabledSnapshot == 0
     && CH.chsStaleTimeouts disabledSnapshot == 0
     && CH.chsEqgStarts disabledSnapshot == 0
     && CH.chsEqgTimeouts disabledSnapshot == 0
     && CH.chsEqgRestarts disabledSnapshot == 0
     && not (CH.chsStalled disabledSnapshot)
     && not (CH.chsFlooding disabledSnapshot))

  putStrLn floodLine
  putStrLn stallLine
  putStrLn healthLine
  putStrLn hudLine
  putStrLn $ "[CIRCUIT-HEALTH-SELFTEST] passed="
          ++ show (sum counts + resetCount + disabledCount)
          ++ " failed=0 injected-only=1"
