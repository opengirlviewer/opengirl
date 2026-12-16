module Viewer.ReflectionActivation (localProbesEnabled, localProbeStartupSelected) where
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- One startup contract for publication and its ordinary resource demand path.
-- Keep exactly the native selector specialization's LOCAL_PROBES=1 predicate.
localProbeStartupSelected :: Maybe String -> Bool
localProbeStartupSelected value = value == Just "1"

{-# NOINLINE localProbesEnabled #-}
localProbesEnabled :: Bool
localProbesEnabled = unsafePerformIO (localProbeStartupSelected <$> lookupEnv "OPENGIRL_LOCAL_PROBES")
