module Main where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (unless, when)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetEncoding, stderr, stdout, utf8)

import Viewer.GLTFMaterialCache (gltfMatTextureUUIDs, parseGLTFJSON)
import Viewer.HttpThrottle (newHttpThrottle)
import Viewer.NetworkCapture
  ( closeCaptureSingleton, initCaptureFromEnv, isCaptureActive )
import Viewer.TextureCache
  ( TextureCache, newTextureCache, requestTextures, setTexCacheFrame
  , textureCacheStats )

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  (documentsPath, textureCapBase) <- case args of
    [a, b] -> pure (a, b)
    _ -> die "usage: pbr-channel-texture-fetch-probe <material-jsonl> <texture-cap-base>"
  documentLines <- filter (not . BS8.null) . BS8.lines <$> BS8.readFile documentsPath
  entries <- case traverse parseGLTFJSON documentLines of
    Just values -> pure values
    Nothing -> die "fixture contains an invalid material document"
  let required = Set.fromList (concatMap gltfMatTextureUUIDs entries)
      admitted = Set.toAscList required
  when (null entries) $ die "fixture material-document set is empty"
  when (Set.null required) $ die "fixture material documents contain no image dependencies"

  initCaptureFromEnv
  captureActive <- isCaptureActive
  unless captureActive $ die "OPENGIRL_NETCAPTURE_PATH did not activate capture"
  (do
      throttle <- newHttpThrottle
      cache <- newTextureCache throttle
      setTexCacheFrame cache 1
      queued <- requestTextures cache textureCapBase admitted 8
      unless (queued == Set.size required) $
        die "texture request queue did not accept the complete fixture set"
      waitComplete cache queued 1200
      putStrLn $ "[PBR-CHANNEL-FIXTURE] documents=" ++ show (length entries)
              ++ " required=" ++ show (Set.size required)
              ++ " admitted=" ++ show (length admitted)
              ++ " queued=" ++ show queued
    ) `finally` closeCaptureSingleton

waitComplete :: TextureCache -> Int -> Int -> IO ()
waitComplete _ _ 0 = die "timed out waiting for texture request workers"
waitComplete cache expected remaining = do
  (decoded, failed, active) <- textureCacheStats cache
  if decoded + failed >= expected && active == 0
    then pure ()
    else threadDelay 100000 >> waitComplete cache expected (remaining - 1)
