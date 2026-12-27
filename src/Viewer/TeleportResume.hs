{-# LANGUAGE OverloadedStrings #-}
-- | Teleport resume: save/restore circuit state across process restarts.
-- When a TeleportFinish arrives, the viewer saves connection details to disk.
-- On restart with --tp-resume, the viewer skips login and reconnects directly.
-- Extracted from OpenGirl.hs Phase 0D.
module Viewer.TeleportResume
  ( tpResumeFile
  , writeTPResume
  , readTPResume
  , clearTPResume
  , resumeFromTeleport
  ) where

import Data.Word (Word16, Word32)
import Control.Exception (SomeException, try)
import System.IO (hFlush, stdout)
import System.Directory (removeFile)
import System.Exit (exitFailure)
import qualified Data.Map.Strict as Map
import qualified Viewer.ReplayHttpClient as HC

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, nullUUID)
import Viewer.Login (SimConnection(..), openUdpCircuit, sendCompleteAgentMovement,
                     saveCircuitState, noLibraryLogin)
import Viewer.Capabilities (capsFetchDeadlineUs, requestCapabilitiesBounded)
import Viewer.DevRoot (userBaseFile)

-- | Path to the TP resume state file: <base>\OpenGirl\tp_resume.txt (Viewer.DevRoot).
{-# INLINE tpResumeFile #-}
tpResumeFile :: FilePath
tpResumeFile = userBaseFile "tp_resume.txt"

-- | Write TP resume state. Called when TeleportFinish arrives.
{-# INLINE writeTPResume #-}
writeTPResume :: SimConnection -> String -> Word16 -> String -> IO ()
writeTPResume sc newSimIp newSimPort newSeedCap = do
  let content = unlines
        [ uuidToString (scAgentId sc)
        , uuidToString (scSessionId sc)
        , show (scCircuitCode sc)
        , newSimIp
        , show newSimPort
        , newSeedCap
        , uuidToString (scInventoryRoot sc)
        , scAppearanceUrl sc
        ]
  writeFile tpResumeFile content
  putStrLn $ "[TP-RESUME] State saved for " ++ newSimIp ++ ":" ++ show newSimPort

-- | Read TP resume state. Returns Nothing if file doesn't exist or is malformed.
{-# INLINE readTPResume #-}
readTPResume :: IO (Maybe (LLUUID, LLUUID, Word32, String, Word16, String, LLUUID, String))
readTPResume = do
  result <- try (readFile tpResumeFile) :: IO (Either SomeException String)
  case result of
    Left _ -> return Nothing
    Right raw -> case lines raw of
      (agentStr : sessStr : codeStr : simIp : portStr : seedCap : invRootStr : appUrl : _)
        | Just agentId <- uuidFromString agentStr
        , Just sessionId <- uuidFromString sessStr
        , [(code, "")] <- reads codeStr :: [(Int, String)]
        , [(port, "")] <- reads portStr :: [(Int, String)]
        , Just invRoot <- uuidFromString invRootStr
        -> return (Just (agentId, sessionId, fromIntegral code, simIp, fromIntegral port, seedCap, invRoot, appUrl))
      _ -> do
        putStrLn "[TP-RESUME] Resume file malformed"
        return Nothing

-- | Remove TP resume file after successful resume.
{-# INLINE clearTPResume #-}
clearTPResume :: IO ()
clearTPResume = do
  _ <- try (removeFile tpResumeFile) :: IO (Either SomeException ())
  return ()

-- | Resume from a teleport: read saved state, reconnect circuit, fetch caps.
-- Returns (SimConnection, capabilities map) or exits on failure.
{-# INLINE resumeFromTeleport #-}
resumeFromTeleport :: HC.Manager -> [String] -> IO (SimConnection, Map.Map String String)
resumeFromTeleport httpMgr capNames = do
  putStrLn "[TP-RESUME] Resuming from teleport..."
  mbResume <- readTPResume
  case mbResume of
    Nothing -> do
      putStrLn "[TP-RESUME] ERROR: No valid resume state found"
      exitFailure
    Just (agentId, sessionId, circuitCode, simIp, simPort, seedCap, invRoot, appUrl) -> do
      putStrLn $ "[TP-RESUME] Connecting to " ++ simIp ++ ":" ++ show simPort
      result <- openUdpCircuit simIp (fromIntegral simPort) agentId sessionId circuitCode
      case result of
        Left err -> do
          putStrLn $ "[TP-RESUME] Connection failed: " ++ err
          exitFailure
        Right sock -> do
          sendCompleteAgentMovement sock agentId sessionId circuitCode
          putStrLn "[TP-RESUME] CompleteAgentMovement sent"
          let sc = SimConnection
                { scAgentId = agentId
                , scSessionId = sessionId
                , scSecureSession = nullUUID
                , scCircuitCode = circuitCode
                , scSimIP = simIp
                , scSimPort = simPort
                , scSeedCap = seedCap
                , scRegionX = 0
                , scRegionY = 0
                , scStartLocation = "last"
                , scLookAt = (0, 1, 0)
                , scBuddyList = []
                , scMapServerUrl = ""
                , scInventoryRoot = invRoot
                , scGroupList = []
                , scAppearanceUrl = appUrl
                , scUdpSocket = sock
                , scInventorySkel = []
                , scCOFFolderId = nullUUID
                , scMfaTrusted = Nothing
                , scLibrary = noLibraryLogin  -- a resumed circuit has no login reply: no Library row
                }
          saveCircuitState sc
          caps <- either (const Map.empty) id
                    <$> requestCapabilitiesBounded capsFetchDeadlineUs httpMgr seedCap capNames  -- S1-1
          clearTPResume
          putStrLn "[TP-RESUME] Resume complete, entering viewer"
          pure (sc, caps)
