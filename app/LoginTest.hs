-- | Login test: login → run 15s → clean logout → relogin → run 15s → logout.
-- Tests UseCircuitCode retry, ACK system, AgentThrottle, and clean LogoutRequest.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import qualified Network.Socket as NS
import LLCommon.UUID (uuidToString)
import Viewer.Login
import Viewer.LaunchManifest (maskAvatarId, maskAvatarName)
import Viewer.UdpCircuit
import Viewer.Terrain (newTerrainState)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "=== opengirlH Login/Logout/Relogin Test ==="
  raw <- readFile "creds.txt"
  let ls = lines raw
  case ls of
    (first:lastN:pass:_) -> do
      let creds = LoginCredentials
            { lcFirstName = first
            , lcLastName  = lastN
            , lcPassword  = pass
            , lcStart     = "last"
            , lcLoginURI  = "https://login.agni.lindenlab.com/cgi-bin/login.cgi"
            , lcChannel   = "OpenGirl"
            , lcVersion   = "0.2.0.0"
            , lcConsents  = []  -- this test tool never agrees on anyone's behalf
            , lcMfaCode   = Nothing
            , lcMfaTrusted = Nothing
            }

      -- === PASS 1 ===
      putStrLn ""
      putStrLn "========== PASS 1: First login =========="
      r1 <- doLoginSession creds 15
      case r1 of
        False -> putStrLn "PASS 1 FAILED — aborting"
        True -> do
          -- Brief pause to let logout propagate
          putStrLn ""
          putStrLn "Waiting 3s before relogin..."
          threadDelay 3000000

          -- === PASS 2 ===
          putStrLn ""
          putStrLn "========== PASS 2: Relogin (tests clean logout) =========="
          r2 <- doLoginSession creds 15
          case r2 of
            False -> putStrLn "PASS 2 FAILED"
            True  -> do
              putStrLn ""
              putStrLn "========== ALL PASSES SUCCEEDED =========="
              putStrLn "Login, keepalive, logout, and relogin all working."

    _ -> putStrLn "ERROR: creds.txt must have 3 lines: first, last, password"

-- | Run one full login session: login → receive loop → logout → close.
-- Returns True on success.
doLoginSession :: LoginCredentials -> Int -> IO Bool
doLoginSession creds seconds = do
  putStrLn $ "Logging in as " ++ maskAvatarName (lcFirstName creds ++ " " ++ lcLastName creds) ++ "..."
  result <- login creds
  case result of
    Left err -> do
      putStrLn "LOGIN FAILED:"
      case err of
        LoginHttpError msg     -> putStrLn $ "  HTTP error: " ++ msg
        LoginXmlError msg      -> putStrLn $ "  XML parse error: " ++ msg
        LoginDenied reason msg -> putStrLn $ "  Denied (" ++ reason ++ "): " ++ msg
        LoginTosRequired _     -> putStrLn "  ToS acceptance required (log in from the viewer's login menu to review and agree)"
        LoginCriticalRequired _ -> putStrLn "  Critical message must be read (log in from the viewer's login menu)"
        LoginMfaRequired ch    -> putStrLn $ "  MFA required: " ++ ch
        LoginUpdateRequired u  -> putStrLn $ "  Update required: " ++ u
        LoginUdpError msg      -> putStrLn $ "  UDP error: " ++ msg
      return False
    Right sc -> do
      putStrLn "LOGIN SUCCESS!"
      putStrLn $ "  Agent ID:    " ++ maskAvatarId (uuidToString (scAgentId sc))
      putStrLn "  Session ID:  <redacted>"
      putStrLn $ "  Sim:         " ++ scSimIP sc ++ ":" ++ show (scSimPort sc)
      putStrLn $ "  Region:      (" ++ show (scRegionX sc) ++ ", " ++ show (scRegionY sc) ++ ")"

      -- Run UDP receive loop
      putStrLn $ "Running receive loop for " ++ show seconds ++ "s..."
      terrainSt <- newTerrainState
      udpCfg <- newUdpConfig (scUdpSocket sc) (scAgentId sc)
                             (scSessionId sc) (scCircuitCode sc) terrainSt
      runReceiveLoop udpCfg (Just seconds) Nothing

      -- Clean logout
      putStrLn "Sending LogoutRequest..."
      sendLogoutRequest udpCfg
      threadDelay 200000  -- 200ms for packet to go out
      putStrLn "Closing UDP socket..."
      NS.close (scUdpSocket sc)
      putStrLn "Session closed cleanly."
      return True
