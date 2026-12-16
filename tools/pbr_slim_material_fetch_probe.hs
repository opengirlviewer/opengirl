module Main where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (die)

import LLCommon.UUID (LLUUID, uuidFromString)
import Viewer.GLTFMaterialCache
  ( GLTFMatCache, gltfMatCacheStats, newGLTFMatCache, requestGLTFMaterials )
import Viewer.HttpThrottle (newHttpThrottle)
import Viewer.NetworkCapture
  ( closeCaptureSingleton, initCaptureFromEnv, isCaptureActive )
import Viewer.SightedAssets (makeSightedAssets, materialIdsForSlimRow)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read
  args <- getArgs
  (idsPath, capBase) <- case args of
    [a, b] -> pure (a, b)
    _ -> die "usage: pbr-slim-material-fetch-probe <material-id-file> <viewer-asset-cap-base>"
  raw <- lines <$> readFile idsPath
  ids <- case traverse uuidFromString raw of
    Just values -> pure values
    Nothing -> die "fixture material-id file contains an invalid UUID"
  let fixtureSet = Set.fromList ids
      collected = materialIdsForSlimRow Map.empty (makeSightedAssets [] ids)
      collectedSet = Set.fromList collected
  when (Set.null fixtureSet) $ die "fixture material-id file is empty"
  when (Set.size fixtureSet > 32) $ die "fixture exceeds one GLTF request batch"
  unless (fixtureSet == collectedSet && length collected == Set.size fixtureSet) $
    die "slim-world material restoration changed the fixture set"

  initCaptureFromEnv
  captureActive <- isCaptureActive
  unless captureActive $ die "OPENGIRL_NETCAPTURE_PATH did not activate capture"
  (do
      throttle <- newHttpThrottle
      cache <- newGLTFMatCache throttle
      requestGLTFMaterials cache capBase collected
      waitIdle cache 300
      (_decoded, _failed, active) <- gltfMatCacheStats cache
      unless (active == 0) $ die "material request workers did not quiesce"
      putStrLn $ "[PBR-SLIM-FIXTURE] input=" ++ show (Set.size fixtureSet)
              ++ " collected=" ++ show (Set.size collectedSet)
              ++ " queued=" ++ show (length collected)
    ) `finally` closeCaptureSingleton

waitIdle :: GLTFMatCache -> Int -> IO ()
waitIdle _ 0 = die "timed out waiting for material request workers"
waitIdle cache remaining = do
  (_decoded, _failed, active) <- gltfMatCacheStats cache
  if active == 0
    then pure ()
    else threadDelay 100000 >> waitIdle cache (remaining - 1)
