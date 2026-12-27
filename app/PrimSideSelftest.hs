-- | prim-side-selftest: does every face of a simple prim know which side is the outside? A flexible prim has it like
-- the straight one. A row of kind 'Fix' runs twice: as it is it must PASS, and with --mock it gets the rule the viewer
-- had before and must FAIL. A row of kind 'Same' says what must not have changed; it runs as it is in both runs.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM)
import qualified Data.Vector as V
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitFailure, exitSuccess, exitWith)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import Renderer.Types (PBRVertex (..))
import Viewer.Frame.DrawLoopBody (legacyFaceSign)
import Viewer.SceneTypes (VolumeParams (..), defaultVolumeParams)
import Viewer.Volume (VolumeMesh (..), generateVolume)

data Kind = Same | Fix deriving (Eq, Show)

-- | The Bool is "run the old rule instead" (--mock).
data Row = Row Kind String (Bool -> IO Bool)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let mock = "--mock" `elem` args
  res <- forM faceSignRows $ \(Row k name run) -> do
    ok <- run (mock && k == Fix)
    putStrLn ("  " ++ (if ok then "PASS" else "FAIL") ++ " " ++ show k ++ " " ++ name)
    pure (k, ok)
  let sameOk = and [ok | (Same, ok) <- res]
      fixes  = [ok | (Fix, ok) <- res]
  if mock
    then do
      -- exit 1 = the old rule was caught, 2 = it was missed (as in beta-gate-selftest)
      if sameOk && not (null fixes) && not (or fixes)
        then putStrLn ("[PRIM-SIDE-SELFTEST] RESULT FAIL (old rule: every one caught)") >> exitWith (ExitFailure 1)
        else putStrLn "[PRIM-SIDE-SELFTEST] RESULT MOCK-MISSED" >> exitWith (ExitFailure 2)
    else do
      let ok = sameOk && and fixes
      putStrLn ("[PRIM-SIDE-SELFTEST] RESULT " ++ (if ok then "PASS" else "BROKEN") ++ " rows=" ++ show (length res))
      if ok then exitSuccess else exitFailure

faceSignRows :: [Row]
faceSignRows =
  [ Row Fix ("flexible " ++ name ++ ": every face knows its outside") $ \old -> pure $
      -- the old rule looked the shape up without the flexible bit: path 0, which the table does not have
      right (shape prof 0x80) (if old then 0 else 0x80)
  | (name, prof) <- [("box", 1), ("cylinder", 0)] ] ++
  [ Row Same ("straight " ++ name ++ ": every face knows its outside") $ \_ -> pure $
      right (shape prof 0x10) 0x10
  | (name, prof) <- [("box", 1), ("cylinder", 0)] ]
  where
    shape prof path = defaultVolumeParams { vpPathCurve = path, vpProfileCurve = prof }
    -- the sign times the stored normal must point away from the prim's middle, at every corner of every triangle
    right vp lookupPath =
      let m   = generateVolume vp 1
          vs  = V.fromList (vmVertices m)
          ixs = V.fromList (vmIndices m)
          face k (s, c) =
            let sign = legacyFaceSign vp { vpPathCurve = lookupPath } (vmCapRange m) ixs k (s, c)
                ps   = [vs V.! fromIntegral (ixs V.! i) | i <- [s .. s + c - 1]]
                mid  = let n = fromIntegral (length ps) in
                       ( sum [x | PBRVertex { pvPos = (x, _, _) } <- ps] / n
                       , sum [y | PBRVertex { pvPos = (_, y, _) } <- ps] / n
                       , sum [z | PBRVertex { pvPos = (_, _, z) } <- ps] / n )
                out p | vpProfileCurve vp == 1 = dot mid (pvNormal p)   -- flat faces: away from the middle of the face
                      | otherwise              = dot (pvPos p) (pvNormal p)
            in sign /= 0 && not (null ps) && all (\p -> sign * out p > 0) ps
      in not (null (vmFaceRanges m)) && and (zipWith face [0 ..] (vmFaceRanges m))
    dot (a, b, c) (x, y, z) = a * x + b * y + c * z
