{-# LANGUAGE BangPatterns #-}

module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (evaluate)
import Control.Monad (forM, replicateM_)
import Data.List (sort)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)

import qualified Viewer.CircuitHealth as CH

batchCount, packetsPerBatch, sampleCount, formatCount :: Int
batchCount = 1000
packetsPerBatch = 1000
sampleCount = 10000
formatCount = 10000

percentile :: Double -> [Double] -> Double
percentile q values =
  let ordered = sort values
      index = min (length ordered - 1) (floor (q * fromIntegral (length ordered)))
  in ordered !! max 0 index

timeNs :: IO a -> IO (Double, a)
timeNs action = do
  start <- getMonotonicTimeNSec
  result <- action
  end <- getMonotonicTimeNSec
  pure (fromIntegral (end - start), result)

f2 :: Double -> String
f2 value = showFFloat (Just 2) value ""

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- Warm the same strict IORef update path before taking samples.
  warm <- CH.newCircuitHealthAt True 0
  warmEpoch <- CH.circuitHealthEpoch warm
  replicateM_ 10000 $ CH.circuitHealthNoteRxAt warm warmEpoch 1 1024 False

  health <- CH.newCircuitHealthAt True 0
  epoch <- CH.circuitHealthEpoch health
  packetBatchNs <- forM [1 .. batchCount] $ \_ -> do
    (elapsed, ()) <- timeNs $
      replicateM_ packetsPerBatch $
        CH.circuitHealthNoteRxAt health epoch 1 1024 False
    pure (elapsed / fromIntegral packetsPerBatch)

  flood <- CH.circuitHealthSampleAt health 1
  sampleNs <- forM [1 .. sampleCount] $ \i -> do
    (elapsed, snapshot) <- timeNs $ CH.circuitHealthSampleAt health (fromIntegral (i + 1))
    _ <- evaluate (CH.chsRxPackets snapshot)
    pure elapsed

  formatNs <- forM [1 .. formatCount] $ \i -> do
    -- Vary a rendered field so full-laziness cannot hoist the formatted line
    -- out of the timing loop.
    let floodAtI = flood { CH.chsEpoch = fromIntegral i }
    (elapsed, forcedLength) <- timeNs $ evaluate (length (CH.formatCircuitFlood floodAtI))
    _ <- evaluate forcedLength
    pure elapsed

  let packetMean = sum packetBatchNs / fromIntegral (length packetBatchNs)
      sampleMean = sum sampleNs / fromIntegral (length sampleNs)
      formatMean = sum formatNs / fromIntegral (length formatNs)
  putStrLn $ "[CIRCUIT-HEALTH-BENCH] packets="
          ++ show (batchCount * packetsPerBatch)
          ++ " packetNoteNsMean=" ++ f2 packetMean
          ++ " packetNoteNsP99=" ++ f2 (percentile 0.99 packetBatchNs)
  putStrLn $ "[CIRCUIT-HEALTH-BENCH] sampleCount=" ++ show sampleCount
          ++ " sampleNsMean=" ++ f2 sampleMean
          ++ " sampleNsP99=" ++ f2 (percentile 0.99 sampleNs)
  putStrLn $ "[CIRCUIT-HEALTH-BENCH] formatCount=" ++ show formatCount
          ++ " formatNsMean=" ++ f2 formatMean
          ++ " formatNsP99=" ++ f2 (percentile 0.99 formatNs)
          ++ " floodFired=" ++ show (CH.chsFloodFired flood)
          ++ " rxPps=" ++ f2 (CH.chsRxPps flood)
