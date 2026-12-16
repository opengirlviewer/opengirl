-- | Standalone texture worker executable.
-- Downloads J2K textures via HTTP, decodes via OpenJPEG, writes RGBA to temp files.
-- Communicates with the viewer via stdin/stdout line protocol.
-- Own GC heap isolates ~300MB of download/decode allocations from the viewer.
module Main (main) where

import qualified OpenGirl.Env
import System.Environment (getArgs)
import Texture.WorkerMain (textureWorkerMain)
import Viewer.ReplayEgressPolicy (configureReplayEgress)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  _ <- configureReplayEgress args
  textureWorkerMain
