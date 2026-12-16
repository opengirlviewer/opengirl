-- | Standalone mesh worker executable.
-- Downloads mesh assets via HTTP, decodes LLSD/zlib/vertex data,
-- writes decoded geometry to temp files for GPU upload by the viewer.
-- Own GC heap isolates mesh decode allocations from the viewer.
module Main (main) where

import qualified OpenGirl.Env
import System.Environment (getArgs)
import Mesh.WorkerMain (meshWorkerMain)
import Viewer.ReplayEgressPolicy (configureReplayEgress)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  _ <- configureReplayEgress args
  meshWorkerMain
