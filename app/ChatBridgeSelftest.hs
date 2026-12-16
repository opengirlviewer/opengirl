-- | Bug 3 (lane S, 2026-09-29): the LSL bridge handshake must not reach local chat, and nothing else may be dropped.
--   1. the observed handshake (object, owner-say, "#Firestorm LSL Bridge v<ver>", bridge tags) is filtered;
--   2. any change to source type, chat type, or the object name un-filters it;
--   3. a body with no bridge tag is never filtered, whoever says it;
--   4. ordinary chat (any source/type, any name not starting with the bridge prefix) is never filtered.
module Main (main) where

import qualified OpenGirl.Env
import Data.List (isPrefixOf)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Viewer.GUI.MessageWiring (isLslBridgeProtocol)

handshake :: String
handshake = "<bridgeURL>http://sim.example:12046/cap/abc</bridgeURL><bridgeAuth>1234-5678</bridgeAuth><bridgeVer>2.29</bridgeVer>"

prop_handshakeFiltered :: Bool
prop_handshakeFiltered = isLslBridgeProtocol 2 8 "#Firestorm LSL Bridge v2.29" handshake

prop_wrongShapeKept :: Int -> Int -> Bool
prop_wrongShapeKept st ct =
  (st == 2 && ct == 8) || not (isLslBridgeProtocol st ct "#Firestorm LSL Bridge v2.29" handshake)

prop_wrongNameKept :: String -> Bool
prop_wrongNameKept n =
  ("#Firestorm LSL Bridge" `isPrefixOf` n) || not (isLslBridgeProtocol 2 8 n handshake)

prop_noTagKept :: String -> Property
prop_noTagKept msg = not (any (`elem` ["<bridgeURL>", "<bridgeAuth>", "<bridgeVer>"]) (tails' msg)) ==>
  not (isLslBridgeProtocol 2 8 "#Firestorm LSL Bridge v2.29" msg)
  where tails' s = [ take k t | t <- suffixes s, k <- [10, 12, 11] ]
        suffixes [] = [[]]
        suffixes s@(_:xs) = s : suffixes xs

prop_realChatKept :: Int -> Int -> String -> String -> Property
prop_realChatKept st ct n msg = not ("#Firestorm LSL Bridge" `isPrefixOf` n) ==>
  not (isLslBridgeProtocol st ct n msg)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  rs <- sequence
    [ quickCheckResult prop_handshakeFiltered
    , quickCheckResult prop_wrongShapeKept
    , quickCheckResult prop_wrongNameKept
    , quickCheckResult prop_noTagKept
    , quickCheckResult prop_realChatKept
    ]
  if all isSuccess rs then putStrLn "chat-bridge-selftest: PASS" >> exitSuccess
                      else putStrLn "chat-bridge-selftest: FAIL" >> exitFailure
