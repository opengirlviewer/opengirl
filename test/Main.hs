module Main where

import qualified OpenGirl.Env
import Test.QuickCheck hiding (allProperties)
import System.Exit (exitFailure)
import Control.Exception (try)
import System.IO (IOMode (ReadMode), withFile)
import System.IO.Error (isDoesNotExistError)
import QCReplay (qcReplayWith)
import Properties (allProperties)
import OracleCompare (runOracleValidation)
import qualified LLCommon.Properties as LLCommon
import qualified LLXml.Properties as LLXml
import qualified LLCoreHttp.Properties as LLCoreHttp
import qualified LLMessage.Properties as LLMessage
import qualified LLFilesystem.Properties as LLFilesystem
import qualified LLPrimitive.Properties as LLPrimitive
import qualified LLImage.Properties as LLImage
import qualified LLCharacter.Properties as LLCharacter
import qualified LLAppearance.Properties as LLAppearance
import qualified LLWindow.Properties as LLWindow
import qualified Viewer.Properties as Viewer

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "=== opengirlH QuickCheck Properties ==="
  results <- mapM runProp allProperties
  if and results
    then putStrLn "\nAll properties passed."
    else do
      putStrLn "\nSome properties FAILED."
      exitFailure

  putStrLn "\n=== LLCommon Properties ==="
  llcommonOk <- LLCommon.llcommonProperties
  if not llcommonOk
    then do
      putStrLn "LLCommon properties FAILED."
      exitFailure
    else putStrLn "LLCommon properties passed."

  putStrLn "\n=== LLXml Properties ==="
  llxmlOk <- LLXml.llxmlProperties
  if not llxmlOk
    then do
      putStrLn "LLXml properties FAILED."
      exitFailure
    else putStrLn "LLXml properties passed."

  putStrLn "\n=== LLCoreHttp Properties ==="
  httpOk <- LLCoreHttp.llcorehttpProperties
  if not httpOk
    then do
      putStrLn "LLCoreHttp properties FAILED."
      exitFailure
    else putStrLn "LLCoreHttp properties passed."

  putStrLn "\n=== LLMessage Properties ==="
  msgOk <- LLMessage.llmessageProperties
  if not msgOk
    then do
      putStrLn "LLMessage properties FAILED."
      exitFailure
    else putStrLn "LLMessage properties passed."

  putStrLn "\n=== LLFilesystem Properties ==="
  fsOk <- LLFilesystem.llfilesystemProperties
  if not fsOk
    then do
      putStrLn "LLFilesystem properties FAILED."
      exitFailure
    else putStrLn "LLFilesystem properties passed."

  putStrLn "\n=== LLPrimitive Properties ==="
  primOk <- LLPrimitive.llprimitiveProperties
  if not primOk
    then do
      putStrLn "LLPrimitive properties FAILED."
      exitFailure
    else putStrLn "LLPrimitive properties passed."

  putStrLn "\n=== LLImage Properties ==="
  imgOk <- LLImage.llimageProperties
  if not imgOk
    then do
      putStrLn "LLImage properties FAILED."
      exitFailure
    else putStrLn "LLImage properties passed."

  putStrLn "\n=== LLCharacter Properties ==="
  charOk <- LLCharacter.llcharacterProperties
  if not charOk
    then do
      putStrLn "LLCharacter properties FAILED."
      exitFailure
    else putStrLn "LLCharacter properties passed."

  putStrLn "\n=== LLAppearance Properties ==="
  appOk <- LLAppearance.llappearanceProperties
  if not appOk
    then do
      putStrLn "LLAppearance properties FAILED."
      exitFailure
    else putStrLn "LLAppearance properties passed."

  putStrLn "\n=== LLWindow Properties ==="
  winOk <- LLWindow.llwindowProperties
  if not winOk
    then do
      putStrLn "LLWindow properties FAILED."
      exitFailure
    else putStrLn "LLWindow properties passed."

  putStrLn "\n=== Viewer Properties ==="
  viewerOk <- Viewer.viewerProperties
  if not viewerOk
    then do
      putStrLn "Viewer properties FAILED."
      exitFailure
    else putStrLn "Viewer properties passed."

  putStrLn ""
  -- [lane-SUITE] The comparison data file is fleet-only and never distributed (nor brought to BoxName). Absent: say so
  -- and finish green instead of dying in openBinaryFile after every group passed. Present: the same call as before.
  -- The skip line avoids the word the BoxName QC summary greps to decide "oracle step: ran".
  let oracleFile = "oracle/oracle_firestorm.jsonl"
  probe <- try (withFile oracleFile ReadMode (\_ -> return ())) :: IO (Either IOError ())
  case probe of
    Left e | isDoesNotExistError e -> putStrLn "comparison data not present (fleet-only), skipped"
    _ -> runOracleValidation oracleFile

runProp :: (String, Property) -> IO Bool
runProp (name, prop) = do
  putStrLn $ "\nTesting: " ++ name
  qcReplayWith stdArgs { maxSuccess = 1000 } name prop   -- prints a QC-REPLAY line on any non-success (src/QCReplay.hs)
