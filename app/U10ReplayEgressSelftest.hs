module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, bracket, fromException, try)
import Control.Monad (void)
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.ReplayEgressPolicy
import qualified Viewer.ReplaySocket as NS
import qualified Viewer.ReplaySocketByteString as NSB

expect :: Bool -> String -> IO ()
expect ok label = if ok then pure () else putStrLn ("FAIL " ++ label) >> exitFailure

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  case args of
    ["--live"] -> do
      mode <- configureReplayEgress []
      receipt <- newIORef False
      guardEgress "synthetic.live" (writeIORef receipt True)
      got <- readIORef receipt
      expect (mode == LiveUnrestricted && got) "live allowance"
      putStrLn "PASS live allowance"
    ["--replay"] -> do
      mode <- configureReplayEgress ["--replay-mode"]
      inherited <- lookupEnv "OPENGIRL_REPLAY_EGRESS_DENY"
      receipt <- newIORef False
      first <- try (guardEgress "synthetic.http" (writeIORef receipt True))
        :: IO (Either ReplayEgressViolation ())
      second <- try (guardEgress "synthetic.second" (pure ()))
        :: IO (Either ReplayEgressViolation ())
      got <- readIORef receipt
      sticky <- replayEgressViolation
      loopback <- newIORef False
      guardEndpoint "synthetic.loopback" True (writeIORef loopback True)
      loopbackGot <- readIORef loopback
      expect (mode == ReplayDenyNonLocal) "replay mode"
      expect (inherited == Just "1") "inherited deny"
      expect (not got) "block before receipt"
      expect (either (const True) (const False) first) "first exception"
      expect (either (const True) (const False) second) "second exception"
      expect (sticky == Just "synthetic.http") "first witness sticky"
      expect loopbackGot "explicit loopback allowance"
      putStrLn "PASS replay deny sticky loopback"
    ["--void-exit"] -> do
      _ <- configureReplayEgress ["--replay-mode"]
      _ <- try (guardEgress "synthetic.void" (pure ()))
        :: IO (Either ReplayEgressViolation ())
      abortIfReplayEgressViolation
      putStrLn "FAIL sticky VOID did not exit"
      exitSuccess
    [networkMode, host, tcpPort, httpPort, udpPort]
      | networkMode `elem` ["--network-live", "--network-replay",
                            "--network-loopback"] ->
          networkWitness networkMode host (read tcpPort) (read httpPort)
            (read udpPort)
    _ -> putStrLn "usage: u10-replay-egress-selftest --live|--replay|--void-exit|--network-{live,replay,loopback} HOST TCP HTTP UDP"
         >> exitFailure

networkWitness :: String -> String -> Int -> Int -> Int -> IO ()
networkWitness networkMode host tcpPort httpPort udpPort = do
  let replay = networkMode /= "--network-live"
  _ <- configureReplayEgress (if replay then ["--replay-mode"] else [])
  hostAddress <- case parseIPv4 host of
    Just (a, b, c, d) -> pure (NS.tupleToHostAddress
      (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))
    Nothing -> putStrLn "FAIL witness requires an IPv4 literal" >> exitFailure
  tcpDenied <- ranIntoReplayDeny $ bracket
    (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \sock -> do
      NS.connect sock (NS.SockAddrInet (fromIntegral tcpPort) hostAddress)
      NSB.sendAll sock (BS8.pack "tcp-receipt")
  httpDenied <- ranIntoReplayDeny $ do
    manager <- HC.newManager HC.defaultManagerSettings
    request0 <- HC.parseRequest
      ("http://" ++ host ++ ":" ++ show httpPort ++ "/synthetic")
    let request = request0
          { HC.responseTimeout = HC.responseTimeoutMicro 500000 }
    void (HC.httpNoBody request manager)
  udpDenied <- ranIntoReplayDeny $ bracket
    (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \sock ->
      void (NSB.sendTo sock (BS8.pack "udp-receipt")
        (NS.SockAddrInet (fromIntegral udpPort) hostAddress))
  sticky <- replayEgressViolation
  putStrLn $ "[U10-INCODE-RECEIPT-CLIENT] mode=" ++ networkMode
          ++ " tcp_denied=" ++ show tcpDenied
          ++ " http_denied=" ++ show httpDenied
          ++ " udp_denied=" ++ show udpDenied
          ++ " sticky=" ++ show sticky
  if replay && networkMode == "--network-replay"
    then do
      expect (tcpDenied && httpDenied && udpDenied) "non-loopback denies"
      abortIfReplayEgressViolation
      putStrLn "FAIL network replay violation did not void leg"
      exitSuccess
    else do
      expect (not tcpDenied && not httpDenied && not udpDenied)
        "live/loopback admission"
      expect (sticky == Nothing) "live/loopback no sticky violation"

ranIntoReplayDeny :: IO () -> IO Bool
ranIntoReplayDeny action = do
  outcome <- try action :: IO (Either SomeException ())
  pure $ case outcome of
    Left err -> case fromException err :: Maybe ReplayEgressViolation of
      Just _ -> True
      Nothing -> False
    Right () -> False

parseIPv4 :: String -> Maybe (Int, Int, Int, Int)
parseIPv4 value = case traverse readOctet (splitDots value) of
  Just [a, b, c, d] -> Just (a, b, c, d)
  _ -> Nothing
  where
    readOctet part = case reads part of
      [(n, "")] | n >= (0 :: Int) && n <= 255 -> Just n
      _ -> Nothing
    splitDots input = case break (== '.') input of
      (part, []) -> [part]
      (part, _ : remaining) -> part : splitDots remaining
