{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (Exception, bracket, finally, throwIO, try)
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.IORef
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Clock (getMonotonicTimeNSec)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.IO (hClose, openTempFile)

import Viewer.CommandSurface
import Viewer.Ellie
import Viewer.Ellie.CliOAuth
import Viewer.Ellie.Config
import Viewer.Ellie.Notice (ellieNoticeKey)
import Viewer.Ellie.Outbound (sealOutbound)
import Viewer.Ellie.Types
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.Panels (ellieTextCommands, ellieResultCommands)
import qualified Viewer.GUI.WidgetIds as WidgetIds
import Viewer.GUI.PanelState
  ( GUIState(..)
  , NearbyAvatar(..)
  , ServerLandmark(..)
  , ServerLandmarks(..)
  , newGUIStateWith
  , newInventoryState
  )
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UITypes (UIEvent(..), UICmd(..), UICmdRaw(..), cmdsToRaws, uiTextByteBudget, uiTextCont)


data AcceptanceFailure = AcceptanceFailure String
  deriving (Show)

instance Exception AcceptanceFailure

assertGate :: String -> Bool -> IO ()
assertGate label condition =
  unless condition (throwIO (AcceptanceFailure label))

data TeleportIntent
  = LandmarkIntent Text Text  -- name, landmark ASSET id
  | RegionIntent Text Float Float Float
  deriving (Eq, Show)

data ConversationHarness = ConversationHarness
  { chState :: GUIState
  , chSurface :: CommandSurface
  , chIntents :: IORef [TeleportIntent]
  }

newConversationHarness :: IO ConversationHarness
newConversationHarness = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  inventory <- newInventoryState
  -- Landmarks C1: Ellie's places are the account's Landmarks folder.
  writeIORef (gsServerLandmarks guiState) ServerLandmarks
    { slmFolder = Just "gate-lm-folder"
    , slmSubfolders = []
    , slmRows = [ServerLandmark "Gate Home" "Gate Region (64, 96, 32)" "gate-lm-home-item"
                   "gate-lm-home-asset" "Home" Nothing]
    }
  writeIORef (gsFavorites guiState) []
  writeIORef (gsParcelMusicURL guiState) "https://gate.example/music"
  writeIORef (gsMusicPlaying guiState) True
  writeIORef (gsParcelMusicMuted guiState) False
  writeIORef (gsNearby guiState)
    [ NearbyAvatar "gate-self" "Gate Owner" 128 128 24
    , NearbyAvatar "gate-friend" "Gate Friend" 132 129 24
    ]
  writeIORef (gsNearbyYouIdx guiState) 0
  intents <- newIORef []
  let emit value = modifyIORef' intents (<> [value])
      surface = mkGateCommandSurface guiState inventory
        (const (pure ()))
        (pure ())
        (\landmark -> emit (LandmarkIntent (slName landmark) (slAssetId landmark)))
        (\region x y z -> emit (RegionIntent region x y z))
        (const (pure ()))
        (const (pure False))
        (pure ())
        (pure False)
        (const (pure ()))
        (\_ _ -> pure ())
  pure ConversationHarness
    { chState = guiState
    , chSurface = surface
    , chIntents = intents
    }

main :: IO ()
main = Socket.withSocketsDo $ do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  outcome <- try runAcceptance :: IO (Either AcceptanceFailure ())
  case outcome of
    Left (AcceptanceFailure reason) -> do
      putStrLn ("ELLIE_CONVERSATION_GATE FAIL: " ++ reason)
      exitFailure
    Right () -> putStrLn
      "ELLIE_CONVERSATION_GATE PASS providers=scripted+openai-loopback turns=5 queries=2/2_STATE_MATCH+BOUNDED_BATCH persona=SECOND_LIFE_ONLY tp=IMMEDIATE_VARIED enter=SEND_CLEAR registry_bypass=0 frame_stalls=0"

runEllieRenderBoundaryGate :: IO ()
runEllieRenderBoundaryGate = do
  let longReply =
        "Tonight's roundup is clear: Ambrosia, Muddy's, London City, Mystic Harbor, and the Serena regions all answered; Arizona still is not a sim."
      textCmds = ellieTextCommands longReply
      resultCmds = ellieResultCommands longReply
      textChunks = [chunk | UIText chunk <- textCmds]
      resultChunks = [chunk | ColorText chunk _ _ _ <- resultCmds]
      -- UITEXT r1 (7c8d78698, 2026-12-04): a long reply is ONE item, and the
      -- marshaller (cmdsToRaws) carries it as a head raw plus UI_TEXT_CONT
      -- slices, each within the 127-byte field, that join to the exact bytes.
      replyBytes = TE.encodeUtf8 longReply
      wire = cmdsToRaws
      crossesAsSlices commands = case wire commands of
        (headRaw : conts@(_ : _)) ->
          crType headRaw /= uiTextCont && all ((== uiTextCont) . crType) conts
        _ -> False
      joinedBytes commands = BS.concat (map crText (wire commands))
      transportSafe commands =
        all ((<= uiTextByteBudget) . BS.length . crText) (wire commands)
  assertGate "Ellie render fixture is not longer than the FFI field"
    (BS.length replyBytes > uiTextByteBudget)
  assertGate "Ellie transcript is not one item" (textChunks == [longReply])
  assertGate "Ellie transcript did not cross as head + UI_TEXT_CONT slices"
    (crossesAsSlices textCmds)
  assertGate "Ellie transcript slices changed reply bytes"
    (joinedBytes textCmds == replyBytes)
  assertGate "Ellie transcript slice exceeded the FFI budget"
    (transportSafe textCmds)
  assertGate "Ellie result footer is not one item" (resultChunks == [longReply])
  assertGate "Ellie result footer did not cross as head + UI_TEXT_CONT slices"
    (crossesAsSlices resultCmds)
  assertGate "Ellie result footer slices changed result bytes"
    (joinedBytes resultCmds == replyBytes)
  assertGate "Ellie result footer slice exceeded the FFI budget"
    (transportSafe resultCmds)

runAcceptance :: IO ()
runAcceptance = do
  runEllieRenderBoundaryGate
  scriptedHarness <- newConversationHarness
  runAgentConversation "scripted" (Just scriptedCompletionProvider) scriptedHarness
  scriptedAttempts <- readIORef (ellieNetworkAttempts
    (gsEllie (chState scriptedHarness)))
  assertGate "scripted provider attempted network" (scriptedAttempts == 0)

  let responses =
        [ envelopeResponse "query" "Let me check who is nearby."
            (Just "nearby.avatars") []
        , envelopeResponse "say" "avatar 1 is nearby with us right now."   -- [TPV-2e] a provider sees handles only
            Nothing []
        , envelopeResponse "query" "Let me check the parcel music."
            (Just "parcel.music") []
        , envelopeResponse "say"
            "Parcel music is playing from https://gate.example right now."
            Nothing []
        , envelopeResponse "decline"
            "Pittsburgh? What sim is that in?"
            Nothing []
        , envelopeResponse "command" "Gate Home? Sure, let's go."
            (Just "tp.landmark") [textArgument "name" "Gate Home"]
        , envelopeResponse "command" "All right, Gate Region it is."
            (Just "tp.region") [textArgument "region" "Gate Region"]
        ]
  withHTTPResponses responses 150000 $ \endpoint requestsRef -> do
    realHarness <- newConversationHarness
    let realState = gsEllie (chState realHarness)
    withPrimedLoopbackProvider endpoint realState $ do
      runAgentConversation "openai-loopback" Nothing realHarness
    networkAttempts <- readIORef (ellieNetworkAttempts realState)
    assertGate "configured provider network-attempt accounting"
      (networkAttempts == 7)
    requests <- readIORef requestsRef
    assertGate "real adapter request count" (length requests == 7)
    forM_ requests $ \request -> do
      assertGate "real adapter request was not POST"
        ("POST /v1/responses HTTP/1.1" `BS.isPrefixOf` request)
      assertGate "real adapter request omitted bearer auth"
        ("Authorization: Bearer gate-token" `BS.isInfixOf` request)
      let body = requestBody request
      assertGate "real adapter persisted conversation"
        ("\"store\":false" `BS.isInfixOf` body)
      assertGate "real adapter leaked bearer into body"
        (not ("gate-token" `BS.isInfixOf` body))
      -- [TPV-2e] the exact wire body: no nearby avatar's name or UUID, the owner's included
      assertGate "real adapter request carried an avatar name or UUID (TPV 2.e)"
        (not (any (`BS.isInfixOf` body) ["Gate Friend", "Gate Owner", "gate-friend", "gate-self"]))
      assertGate "real adapter omitted provider registry"
        ("nearby.avatars" `BS.isInfixOf` body
          && "tp.landmark" `BS.isInfixOf` body
          && "tp.region" `BS.isInfixOf` body
          && "parcel.music" `BS.isInfixOf` body)
    assertGate "query-result evidence never reached real adapter"
      (any ("query_result" `BS.isInfixOf`) (map requestBody requests))

  boundedQueryBatchSuite
  registryBoundarySuite
  providerStatusSuite
  inputDispatchSuite
  liveOAuthRequested <- lookupEnv "OPENGIRL_ELLIE_LIVE_OAUTH_GATE"
  when (liveOAuthRequested == Just "1") liveOAuthTransportGate

providerStatusSuite :: IO ()
providerStatusSuite = do
  initial <- newEllieState
  initialStatus <- readIORef (ellieStatus initial)
  assertGate "fresh Ellie status was not unconfigured"
    (initialStatus == EllieProviderNotConfigured)
  oldScripted <- lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
  oldConfig <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
  let restore = do
        restoreEnvironment "OPENGIRL_ELLIE_SCRIPTED_PROVIDER" oldScripted
        restoreEnvironment "OPENGIRL_ELLIE_PROVIDER_CONFIG" oldConfig
  (do
      unsetEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
      -- [ELLIE-AUTH] a config path that cannot exist, not an unset variable:
      -- unset falls back to the viewer's own roster (exe dir, else cwd), which
      -- a source-root cwd has, and startup would then probe the real Claude CLI
      -- on the box. Missing must really mean missing.
      tempDirectory <- getTemporaryDirectory
      setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
        (tempDirectory ++ "/ellie-gate-no-such-dir/ellie-providers.json")
      unavailable <- newEllieState
      initializeEllieProvider unavailable
      unavailableStatus <- readIORef (ellieStatus unavailable)
      startupError <- readIORef (ellieProviderInitError unavailable)
      assertGate "missing provider did not transition to unavailable"
        (unavailableStatus == EllieProviderUnavailable)
      assertGate "missing provider startup error was not retained"
        (case startupError of Just ProviderUnavailable{} -> True; _ -> False))
    `finally` restore

inputDispatchSuite :: IO ()
inputDispatchSuite = do
  harness <- newConversationHarness
  let state = gsEllie (chState harness)
      surface = chSurface harness
      inputId = fromIntegral WidgetIds.ellieInput
  installCompletionProvider state scriptedCompletionProvider
  ready <- readIORef (ellieStatus state)
  assertGate "installed provider status was not ready"
    (ready == EllieProviderReady)

  setInputBuf inputId "who is nearby"
  processEllieEvents surface state
    [ TextChanged inputId
    , ButtonClicked (fromIntegral WidgetIds.ellieSend)
    ]
  enterBuffer <- getInputBuf inputId
  enterMirror <- readIORef (ellieInput state)
  enterWorking <- readIORef (ellieStatus state)
  assertGate "Enter did not clear Ellie input" (null enterBuffer && T.null enterMirror)
  assertGate "Enter did not transition Ellie to working"
    (enterWorking == EllieProviderWorking)
  waitOffFrame "ellie-enter" surface state
  enterResult <- readIORef (ellieResult state)
  enterReady <- readIORef (ellieStatus state)
  enterHandles <- readIORef (ellieAvatarHandles state)
  assertGate "Enter did not submit Ellie input"
    (displayWithAvatarNames enterHandles enterResult == "Gate Friend is nearby with us right now.")
  assertGate "successful Enter turn did not restore ready state"
    (enterReady == EllieProviderReady)
  enterCalls <- readIORef (ellieCalls state)
  assertGate "same-frame Enter and button events double-submitted"
    (enterCalls == 2)

  setInputBuf inputId "where's the music"
  processEllieEvents surface state
    [ButtonClicked (fromIntegral WidgetIds.ellieSend)]
  buttonBuffer <- getInputBuf inputId
  buttonMirror <- readIORef (ellieInput state)
  assertGate "Send button did not clear Ellie input"
    (null buttonBuffer && T.null buttonMirror)
  waitOffFrame "ellie-button" surface state
  buttonResult <- readIORef (ellieResult state)
  assertGate "Send button did not submit Ellie input"
    (buttonResult ==
      "Parcel music is playing from https://gate.example right now.")

  transientHarness <- newConversationHarness
  let transientState = gsEllie (chState transientHarness)
  installCompletionProvider transientState
    (CompletionProvider (const (pure (Left ProviderTimeout))))
  submitEllieText (chSurface transientHarness) transientState "hello"
  waitOffFrame "ellie-transient" (chSurface transientHarness) transientState
  transientStatus <- readIORef (ellieStatus transientState)
  transientProvider <- readIORef (ellieProviderOverride transientState)
  assertGate "retryable provider failure was labeled unavailable"
    (transientStatus == EllieTurnFailed)
  assertGate "retryable provider failure discarded installed provider"
    (case transientProvider of Just _ -> True; Nothing -> False)

restoreEnvironment :: String -> Maybe String -> IO ()
restoreEnvironment name oldValue = case oldValue of
  Nothing -> unsetEnv name
  Just value -> setEnv name value

liveOAuthTransportGate :: IO ()
liveOAuthTransportGate = do
  configPath <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
  path <- case configPath of
    Just value | not (null value) -> pure value
    _ -> throwIO (AcceptanceFailure
      "live OAuth gate requires OPENGIRL_ELLIE_PROVIDER_CONFIG")
  loaded <- loadEllieProviderConfig path
  config <- case loaded of
    Right value@EllieCliOAuthConfig{} -> pure value
    Right _ -> throwIO (AcceptanceFailure
      "live OAuth gate requires an OAuth CLI provider config")
    Left err -> throwIO (AcceptanceFailure
      ("live OAuth provider config failed: " ++ show err))
  providerResult <- mkCliOAuthCompletionProvider config
  provider <- case providerResult of
    Right value -> pure value
    Left err -> throwIO (AcceptanceFailure
      ("live OAuth provider initialization failed: " ++ show err))
  startupState <- newEllieState
  initializeEllieProvider startupState
  startupStatus <- readIORef (ellieStatus startupState)
  startupProvider <- readIORef (ellieProviderOverride startupState)
  assertGate "live OAuth startup label was not ready"
    (startupStatus == EllieProviderReady)
  assertGate "live OAuth startup did not install provider"
    (case startupProvider of Just _ -> True; Nothing -> False)
  let request = CompletionRequest
        { completionRequestId = RequestId 1
        , completionConversation = ConversationId 1
        , completionOwnerText = "Say one friendly word to me."
        , completionHistory = []
        , completionRegistryJSON = describeProviderRegistryJSON
        }
  requestBytes <- case buildCliBridgeRequest config request of
    Right value -> pure value
    Left err -> throwIO (AcceptanceFailure
      ("live OAuth request construction failed: " ++ show err))
  putStrLn ("ELLIE_LIVE_OAUTH_REQUEST bytes=" ++ show (BS.length requestBytes))
  let (_, _, sealed) = sealOutbound emptyAvatarHandles [] request
  reply <- complete provider sealed
  case reply of
    Right value -> putStrLn ("ELLIE_LIVE_OAUTH_TRANSPORT PASS reply=" ++ show value)
    Left err -> throwIO (AcceptanceFailure
      ("live OAuth provider turn failed: " ++ show err))

runAgentConversation
  :: String
  -> Maybe CompletionProvider
  -> ConversationHarness
  -> IO ()
runAgentConversation label maybeProvider harness = do
  let state = gsEllie (chState harness)
      surface = chSurface harness
      goButton what place before = do
        place1 <- readIORef (elliePendingPlace state)
        waiting <- readIORef (elliePending state)
        held <- readIORef (chIntents harness)
        assertGate (what ++ " did not wait for the Go button")
          (waiting /= Nothing && place1 == place && held == before)
        processEllieEvents surface state [ButtonClicked (fromIntegral WidgetIds.ellieConfirm)]
        after <- readIORef (elliePending state)
        assertGate (what ++ " kept its Go button after the click") (after == Nothing)
  forM_ maybeProvider (installCompletionProvider state)

  timedSubmit label surface state "who is nearby"
  waitOffFrame label surface state
  nearbyAnswer <- readIORef (ellieResult state)
  nearbyHandles <- readIORef (ellieAvatarHandles state)
  -- [TPV-2e] the provider answers in handles; the owner reads the name on screen
  assertGate (label ++ " state answer mismatch")
    (displayWithAvatarNames nearbyHandles nearbyAnswer == "Gate Friend is nearby with us right now.")
  queryIntents <- readIORef (chIntents harness)
  assertGate (label ++ " state query emitted action") (null queryIntents)

  timedSubmit label surface state "where's the music"
  waitOffFrame label surface state
  musicAnswer <- readIORef (ellieResult state)
  assertGate (label ++ " music-state answer mismatch")
    (musicAnswer ==
      "Parcel music is playing from https://gate.example right now.")
  musicIntents <- readIORef (chIntents harness)
  assertGate (label ++ " music-state query emitted action") (null musicIntents)

  timedSubmit label surface state "weather in pittsburgh"
  waitOffFrame label surface state
  linesAfterRefusal <- toList <$> readIORef (ellieLines state)
  assertGate (label ++ " outside fiction was not treated as an unknown sim")
    (any (\line -> ellieLineSpeaker line == EllieSpeaker
      && ellieLineSemantic line == Refusal
      && "pittsburgh? what sim is that in?" == T.toCaseFold (ellieLineText line))
      linesAfterRefusal)
  assertGate (label ++ " leaked meta-language about an outside world")
    (all (not . containsMetaWorldLanguage . ellieLineText) linesAfterRefusal)
  refusalIntents <- readIORef (chIntents harness)
  assertGate (label ++ " refusal emitted action") (null refusalIntents)

  timedSubmit label surface state "take me to gate home"
  waitOffFrame label surface state
  -- the lookups above are still in the chat, and the chat goes with the request: so this
  -- teleport waits for the Go button, which names the real place
  goButton (label ++ " landmark") "Gate Home (region not known yet)" queryIntents
  afterLandmark <- readIORef (chIntents harness)
  landmarkAck <- readIORef (ellieResult state)
  assertGate (label ++ " landmark did not execute on the click")
    (afterLandmark == [LandmarkIntent "Gate Home" "gate-lm-home-asset"])
  assertGate (label ++ " landmark leaked a template placeholder")
    (not ("tp landmark name" `T.isInfixOf` T.toCaseFold landmarkAck)
      && not ("[name]" `T.isInfixOf` T.toCaseFold landmarkAck))

  timedSubmit label surface state "take us to gate region"
  waitOffFrame label surface state
  goButton (label ++ " region") "Gate Region" afterLandmark
  afterRegion <- readIORef (chIntents harness)
  regionAck <- readIORef (ellieResult state)
  assertGate (label ++ " region did not execute on the click")
    (afterRegion ==
      [ LandmarkIntent "Gate Home" "gate-lm-home-asset"
      , RegionIntent "Gate Region" 128 128 30
      ])
  assertGate (label ++ " teleport acknowledgements were cookie-cutter")
    (landmarkAck /= regionAck)

  calls <- readIORef (ellieCalls state)
  assertGate (label ++ " completion call count") (calls == 7)

containsMetaWorldLanguage :: Text -> Bool
containsMetaWorldLanguage raw =
  let folded = T.toCaseFold raw
  in any (`T.isInfixOf` folded)
      [ "outside my world"
      , "outside world"
      , "real world"
      , "as an ai"
      , "i can't help with things outside"
      ]

boundedQueryBatchSuite :: IO ()
boundedQueryBatchSuite = do
  harness <- newConversationHarness
  requestsRef <- newIORef []
  let state = gsEllie (chState harness)
      provider = CompletionProvider $ \sealed -> do
        let request = outboundRequest sealed
        modifyIORef' requestsRef (<> [request])
        let resultCount = length
              [ ()
              | CompletionMessage CompletionQueryResult _ <- completionHistory request
              ]
        pure . Right $ case resultCount of
          0 -> ReplyQuery Proposal "I'll check our saved places first."
            (Just (ProposedQuery "landmark.list" []))
          1 -> ReplyQuery Proposal "Now I'll check their live populations."
            (Just (ProposedQuery "region.population" []))
          _ -> ReplyText Neutral
            "Gate Region is the saved place I can check for tonight."
  installCompletionProvider state provider
  timedSubmit "bounded-query-batch" (chSurface harness) state "what's happening tonight"
  waitOffFrame "bounded-query-batch" (chSurface harness) state
  calls <- readIORef (ellieCalls state)
  requests <- readIORef requestsRef
  result <- readIORef (ellieResult state)
  intents <- readIORef (chIntents harness)
  assertGate "bounded query batch did not use three completions" (calls == 3)
  assertGate "bounded query batch request count mismatch" (length requests == 3)
  assertGate "bounded query batch lost first result in final follow-up"
    (case reverse requests of
      finalRequest : _ -> length
        [ ()
        | CompletionMessage CompletionQueryResult _ <- completionHistory finalRequest
        ] == 2
      [] -> False)
  assertGate "bounded query batch answer mismatch"
    (result == "Gate Region is the saved place I can check for tonight.")
  assertGate "bounded query batch emitted action" (null intents)

  limitHarness <- newConversationHarness
  let limitState = gsEllie (chState limitHarness)
      loopingProvider = CompletionProvider $ \_ -> pure . Right $
        ReplyQuery Proposal "Let me check one more in-world thing."
          (Just (ProposedQuery "nearby.avatars" []))
  installCompletionProvider limitState loopingProvider
  timedSubmit "bounded-query-limit" (chSurface limitHarness) limitState "keep checking forever"
  waitOffFrame "bounded-query-limit" (chSurface limitHarness) limitState
  limitCalls <- readIORef (ellieCalls limitState)
  limitStatus <- readIORef (ellieStatus limitState)
  limitResult <- readIORef (ellieResult limitState)
  assertGate "bounded query valve did not stop at eight queries" (limitCalls == 9)
  assertGate "bounded query valve did not fail closed"
    (limitStatus == EllieTurnFailed
      && "looked things up 8 times" `T.isInfixOf` limitResult)

timedSubmit :: String -> CommandSurface -> EllieState -> Text -> IO ()
timedSubmit label surface state ownerText = do
  start <- getMonotonicTimeNSec
  submitEllieText surface state ownerText
  finish <- getMonotonicTimeNSec
  assertGate (label ++ " provider blocked owner submission")
    (finish - start < 50000000)

waitOffFrame :: String -> CommandSurface -> EllieState -> IO ()
waitOffFrame label surface state = go (2000 :: Int)
  where
    go 0 = throwIO (AcceptanceFailure (label ++ " provider did not settle"))
    go remaining = do
      start <- getMonotonicTimeNSec
      drainEllieIngress surface state
      finish <- getMonotonicTimeNSec
      assertGate (label ++ " ingress drain stalled render thread")
        (finish - start < 50000000)
      busy <- readIORef (ellieInFlight state)
      if busy
        then threadDelay 1000 >> go (remaining - 1)
        else pure ()

registryBoundarySuite :: IO ()
registryBoundarySuite = do
  commandSource <- readFile "src/Viewer/CommandSurface.hs"
  workerSource <- readFile "src/Viewer/Ellie/Worker.hs"
  providerSource <- readFile "src/Viewer/Ellie/OpenAI.hs"
  let exportBlock = takeWhile (/= "  ) where")
        (dropWhile (/= "module Viewer.CommandSurface") (lines commandSource))
      forbiddenExports =
        [ "Command(..)", "CmdAdapters", "CmdEnv", "cmdRun", "qryRun"
        , "CommandSurface(..)"
        ]
  forM_ forbiddenExports $ \token -> assertGate
    ("registry authority export: " ++ token)
    (not (any (T.isInfixOf (T.pack token) . T.pack) exportBlock))
  assertGate "provider worker imports registry authority"
    (not ("Viewer.CommandSurface" `T.isInfixOf` T.pack workerSource))
  assertGate "provider worker imports GUI authority"
    (not ("Viewer.GUI" `T.isInfixOf` T.pack workerSource))
  assertGate "HTTP adapter imports registry authority"
    (not ("Viewer.CommandSurface" `T.isInfixOf` T.pack providerSource))

withPrimedLoopbackProvider :: Text -> EllieState -> IO a -> IO a
withPrimedLoopbackProvider endpoint state action =
  bracket acquire release $ \_ -> do
    initializeEllieProvider state
    -- the notice has its own test (ellie-privacy-selftest NOTICE); here its OK is given
    notice <- readIORef (ellieNoticeFor state)
    writeIORef (ellieNoticeOk state) (Set.fromList (map ellieNoticeKey (maybe [] pure notice)))
    installed <- readIORef (ellieProviderOverride state)
    status <- readIORef (ellieStatus state)
    assertGate "configured startup did not install provider"
      (case installed of Just _ -> True; Nothing -> False)
    assertGate "configured startup label was not ready"
      (status == EllieProviderReady)
    action
  where
    acquire = do
      oldScripted <- lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
      oldToken <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN"
      oldConfig <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
      tempDirectory <- getTemporaryDirectory
      (path, handle) <- openTempFile tempDirectory "ellie-loopback-provider.json"
      hClose handle
      BL.writeFile path . Aeson.encode $ Aeson.object
        [ "provider" Aeson..= ("openai_responses" :: Text)
        , "endpoint" Aeson..= endpoint
        , "model" Aeson..= ("gate-explicit-model" :: Text)
        , "credential_env" Aeson..= ellieCredentialEnv
        , "response_timeout_ms" Aeson..= (1000 :: Int)
        , "max_response_bytes" Aeson..= (262144 :: Int)
        , "max_output_tokens" Aeson..= (512 :: Int)
        ]
      unsetEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
      setEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN" "gate-token"
      setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" path
      pure (path, oldScripted, oldToken, oldConfig)
    release (path, oldScripted, oldToken, oldConfig) = do
      restoreEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER" oldScripted
      restoreEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN" oldToken
      restoreEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" oldConfig
      removeFile path
    restoreEnv name oldValue = case oldValue of
      Nothing -> unsetEnv name
      Just value -> setEnv name value

textArgument :: Text -> Text -> Aeson.Value
textArgument name value = Aeson.object
  [ "kind" Aeson..= ("text" :: Text)
  , "name" Aeson..= name
  , "value" Aeson..= value
  ]

envelopeResponse
  :: Text -> Text -> Maybe Text -> [Aeson.Value] -> BS.ByteString
envelopeResponse kind message name arguments = completedResponse $ Aeson.object
  [ "arguments" Aeson..= arguments
  , "kind" Aeson..= kind
  , "message" Aeson..= message
  , "name" Aeson..= name
  ]

completedResponse :: Aeson.Value -> BS.ByteString
completedResponse envelope = BL.toStrict . Aeson.encode $ Aeson.object
  [ "status" Aeson..= ("completed" :: Text)
  , "output" Aeson..=
      [ Aeson.object
          [ "type" Aeson..= ("message" :: Text)
          , "content" Aeson..=
              [ Aeson.object
                  [ "type" Aeson..= ("output_text" :: Text)
                  , "text" Aeson..= TE.decodeUtf8
                      (BL.toStrict (Aeson.encode envelope))
                  ]
              ]
          ]
      ]
  ]

withHTTPResponses
  :: [BS.ByteString]
  -> Int
  -> (Text -> IORef [BS.ByteString] -> IO a)
  -> IO a
withHTTPResponses bodies delayMicros action =
  bracket acquire release $ \(listener, endpoint, requestsRef) -> do
    worker <- forkIO $ forM_ bodies $ \body -> do
      (connection, _) <- Socket.accept listener
      (`finally` Socket.close connection) $ do
        request <- receiveHTTPRequest connection
        modifyIORef' requestsRef (<> [request])
        when (delayMicros > 0) (threadDelay delayMicros)
        let headers = BSC.pack
              ("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                ++ show (BS.length body)
                ++ "\r\nConnection: close\r\n\r\n")
        SocketBS.sendAll connection (headers <> body)
    action endpoint requestsRef `finally` killThread worker
  where
    acquire = do
      listener <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      Socket.setSocketOption listener Socket.ReuseAddr 1
      Socket.bind listener
        (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen listener 5
      address <- Socket.getSocketName listener
      port <- case address of
        Socket.SockAddrInet value _ -> pure value
        _ -> throwIO (AcceptanceFailure "loopback server did not bind IPv4")
      requestsRef <- newIORef []
      pure (listener,
        "http://127.0.0.1:" <> T.pack (show port) <> "/v1/responses",
        requestsRef)
    release (listener, _, _) = Socket.close listener

receiveHTTPRequest :: Socket.Socket -> IO BS.ByteString
receiveHTTPRequest connection = receiveHeaders BS.empty
  where
    receiveHeaders accumulated = do
      chunk <- SocketBS.recv connection 4096
      when (BS.null chunk)
        (throwIO (AcceptanceFailure "loopback request closed before headers"))
      let combined = accumulated <> chunk
          (headers, markerAndBody) = BSC.breakSubstring "\r\n\r\n" combined
      if BS.null markerAndBody
        then receiveHeaders combined
        else receiveBody (headers <> "\r\n\r\n")
          (parseContentLength headers) (BS.drop 4 markerAndBody)

    receiveBody headers wanted body
      | BS.length body >= wanted = pure (headers <> BS.take wanted body)
      | otherwise = do
          chunk <- SocketBS.recv connection (wanted - BS.length body)
          when (BS.null chunk)
            (throwIO (AcceptanceFailure "loopback request closed before body"))
          receiveBody headers wanted (body <> chunk)

parseContentLength :: BS.ByteString -> Int
parseContentLength headers =
  case [value
       | line <- BSC.lines headers
       , let (name, rawValue) = BSC.break (== ':') line
       , BSC.map asciiLower name == "content-length"
       , let cleaned = BSC.dropWhile (`elem` [' ', '\t', ':']) rawValue
       , Just (value, _) <- [BSC.readInt cleaned]
       ] of
    value : _ -> value
    [] -> 0

asciiLower :: Char -> Char
asciiLower character
  | character >= 'A' && character <= 'Z' =
      toEnum (fromEnum character + 32)
  | otherwise = character

requestBody :: BS.ByteString -> BS.ByteString
requestBody request =
  let (_, markerAndBody) = BSC.breakSubstring "\r\n\r\n" request
  in BS.drop 4 markerAndBody
