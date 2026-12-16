{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Ellie v2 render-thread coordinator. Provider output remains data until this
-- module resolves immutable policy and invokes the opaque validated command
-- surface.
module Viewer.Ellie
  ( initializeEllieRegistrySnapshot
  , initializeEllieProvider
  , installCompletionProvider
  , scriptedCompletionProvider
  , submitEllieText
  , drainEllieIngress
  , confirmEllieProposal
  , rejectEllieProposal
  , processEllieEvents
  , waitEllieIdle
  , providerQueryRows
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically, tryReadTBQueue)
import Control.Exception (evaluate)
import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.IORef
import Data.List (mapAccumL)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)

import Viewer.CommandSurface
import Viewer.Ellie.Providers
  ( buildActiveEllieProvider, ellieProviderConfigPath, kickEllieAuthProbe, noteEllieTurnAuth
  , refreshEllieProviderMenu )
import Viewer.Ellie.Types
import Viewer.Ellie.Worker (launchCompletionWorker)
import qualified Viewer.GUI.WidgetIds as WidgetIds
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UITypes (UIEvent(..))


-- | PIN_SOLE_FORCER: force both registry CAF projections on the render thread,
-- then publish only the already-strict provider bytes to panel state.
initializeEllieRegistrySnapshot :: EllieState -> IO ()
initializeEllieRegistrySnapshot state = do
  current <- readIORef (ellieRegistrySnapshot state)
  when (BS.null current) $ do
    !_ <- evaluate (BS.length describeRegistryJSON)
    !_ <- evaluate (BS.length describeProviderRegistryJSON)
    writeIORef (ellieRegistrySnapshot state) describeProviderRegistryJSON

installCompletionProvider :: EllieState -> CompletionProvider -> IO ()
installCompletionProvider state provider = do
  writeIORef (ellieProviderOverride state) (Just provider)
  writeIORef (ellieProviderInitError state) Nothing
  writeIORef (ellieStatus state) EllieProviderReady

scriptedCompletionProvider :: CompletionProvider
scriptedCompletionProvider = CompletionProvider $ \request ->
  pure . Right $
    case latestQueryResult (completionHistory request) of
      Just resultJSON
        -- [TPV-2e] nearby rows reach a provider as handles; the panel shows the name.
        | "\"avatar 1\"" `T.isInfixOf` resultJSON -> ReplyText Neutral
            "avatar 1 is nearby with us right now."
        | "https://gate.example/music" `T.isInfixOf` resultJSON -> ReplyText Neutral
            "Parcel music is playing from https://gate.example/music right now."
        | otherwise -> ReplyText Neutral
            "I checked the viewer state, but there is nothing matching that question right now."
      Nothing -> case T.toCaseFold (T.strip (completionOwnerText request)) of
        "take us home" -> ReplyCommand Proposal
          "Yeah, okay. Home it is."
          (Just (ProposedCommand "tp.home" []))
        "take me to gate home" -> ReplyCommand Proposal
          "Gate Home? Sure, let's go."
          (Just (ProposedCommand "tp.landmark"
            [ProposedText "name" "Gate Home"]))
        "take us to gate region" -> ReplyCommand Proposal
          "All right, Gate Region it is."
          (Just (ProposedCommand "tp.region"
            [ProposedText "region" "Gate Region"]))
        "who is nearby" -> ReplyQuery Proposal
          "Let me check who is nearby."
          (Just (ProposedQuery "nearby.avatars" []))
        "what's going on" -> ReplyQuery Proposal
          "Let me look around us."
          (Just (ProposedQuery "nearby.avatars" []))
        "where's the music" -> ReplyQuery Proposal
          "Let me check the parcel music."
          (Just (ProposedQuery "parcel.music" []))
        "weather in pittsburgh" -> ReplyText Refusal
          "Pittsburgh? What sim is that in?"
        "what is arizona" -> ReplyText Refusal
          "Arizona? What sim is that in?"
        "wear the red jacket" -> ReplyText Refusal
          "I'd love to help, but wearing individual items is unavailable until inventory is repaired."
        _ -> ReplyText Neutral
          "I'm here for our in-world session. Ask what is nearby or where we should go."
  where
    latestQueryResult = foldl findResult Nothing
    findResult found message = case completionMessageRole message of
      CompletionQueryResult -> Just (completionMessageText message)
      _ -> found

appendLine :: EllieState -> EllieSpeaker -> ReplySemantic -> Text -> IO ()
appendLine state speaker semantic message = do
  modifyIORef' (ellieLines state) $ \lines0 ->
    let lines1 = lines0 Seq.|> EllieLine speaker semantic message
    in if Seq.length lines1 > 128 then Seq.drop 1 lines1 else lines1
  writeIORef (ellieScrollBottom state) True

setFailure :: EllieState -> Text -> IO ()
setFailure state message = do
  writeIORef (ellieStatus state) EllieTurnFailed
  writeIORef (ellieResult state) message
  appendLine state EllieSpeaker ActionFailed message

providerErrorMessage :: ProviderError -> Text
providerErrorMessage providerError = case providerError of
  ProviderUnavailable reason -> reason
  ProviderTimeout -> "completion provider timed out"
  ProviderTransport reason -> "completion transport failed: " <> reason
  ProviderMalformed reason -> "completion response was rejected: " <> reason
  ProviderLimitExceeded -> "completion provider limit exceeded"
  ProviderAuth reason -> reason
  ProviderFailed _ reason -> reason

configuredProvider :: EllieState -> IO (Either ProviderError CompletionProvider)
configuredProvider state = do
  override <- readIORef (ellieProviderOverride state)
  case override of
    Just provider -> pure (Right provider)
    Nothing -> do
      scripted <- lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
      if scripted == Just "1"
        then pure (Right scriptedCompletionProvider)
        else buildActiveEllieProvider state

-- | Prime strict configuration and the selected provider during
-- once-per-session startup, before the render loop begins. Missing or invalid
-- credentials are intentionally silent here; submission reports them loudly
-- without attempting network I/O.
initializeEllieProvider :: EllieState -> IO ()
initializeEllieProvider state = do
  initializeEllieRegistrySnapshot state
  writeIORef (ellieStatus state) EllieProviderStarting
  refreshEllieProviderMenu state
  providerResult <- configuredProvider state
  case providerResult of
    Left err -> do
      writeIORef (ellieProviderInitError state) (Just err)
      writeIORef (ellieStatus state) EllieProviderUnavailable
      writeIORef (ellieResult state) (providerErrorMessage err)
    Right _ -> do
      writeIORef (ellieProviderInitError state) Nothing
      writeIORef (ellieStatus state) EllieProviderReady
      writeIORef (ellieResult state) ""

-- | Render-thread lookup. Provider construction and config-file I/O are not
-- permitted here: production startup must already have installed the counted
-- provider. The scripted provider remains an explicit offline seam.
submissionProvider :: EllieState -> IO (Either ProviderError CompletionProvider)
submissionProvider state = do
  override <- readIORef (ellieProviderOverride state)
  case override of
    Just provider -> pure (Right provider)
    Nothing -> do
      startupError <- readIORef (ellieProviderInitError state)
      case startupError of
        Just err -> pure (Left err)
        Nothing -> do
          scripted <- lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
          if scripted == Just "1"
            then pure (Right scriptedCompletionProvider)
            else do
              configPath <- ellieProviderConfigPath
              pure . Left . ProviderUnavailable $ T.pack
                ("Ellie has no usable provider from " ++ configPath
                  ++ "; pick one in Ellie Controls; zero provider attempts")

submitEllieText :: EllieState -> Text -> IO ()
submitEllieText state rawText = do
  let ownerText = T.strip rawText
  unless (T.null ownerText) $ do
    calls <- readIORef (ellieCalls state)
    busy <- readIORef (ellieInFlight state)
    if calls >= ellieSessionCap state
      then setFailure state "Ellie per-session completion cap reached"
      else if busy
        then do
          writeIORef (ellieStatus state) EllieProviderWorking
          writeIORef (ellieResult state) "Ellie already has one request in flight"
        else do
          writeIORef (ellieTurnQueryCount state) 0
          writeIORef (ellieTurnQueryResults state) []
          writeIORef (elliePending state) Nothing
          generation <- atomicModifyIORef' (ellieGeneration state) $ \current ->
            let next = current + 1 in (next, next)
          appendLine state OwnerSpeaker Neutral ownerText
          initializeEllieRegistrySnapshot state
          providerResult <- submissionProvider state
          case providerResult of
            Left err -> do
              modifyIORef' (ellieCalls state) (+ 1)
              deliverProviderError state err
            Right provider -> do
              requestNumber <- atomicModifyIORef' (ellieNextRequest state)
                (\n -> (n + 1, n))
              registryJSON <- readIORef (ellieRegistrySnapshot state)
              transcript <- completionTranscript state
              let !request = CompletionRequest
                    { completionRequestId = RequestId requestNumber
                    , completionConversation = ConversationId generation
                    , completionOwnerText = ownerText
                    , completionHistory = transcript
                    , completionRegistryJSON = registryJSON
                    }
              !_ <- evaluate (BS.length (completionRegistryJSON request))
              modifyIORef' (ellieCalls state) (+ 1)
              writeIORef (ellieInFlight state) True
              writeIORef (ellieStatus state) EllieProviderWorking
              launchCompletionWorker provider generation
                (ellieIngressQueue state) request

completionTranscript :: EllieState -> IO [CompletionMessage]
completionTranscript state = do
  lines0 <- toList <$> readIORef (ellieLines state)
  -- submitEllieText appends the current owner turn before provider/config
  -- validation so loud failures remain visible. The dedicated owner_text field
  -- carries that turn to the adapter; history contains only prior turns.
  let prior = case reverse lines0 of
        [] -> []
        (_current : rest) -> reverse rest
      bounded = drop (max 0 (length prior - 24)) prior
  pure (map toMessage bounded)
  where
    toMessage line = CompletionMessage
      { completionMessageRole = case ellieLineSpeaker line of
          OwnerSpeaker -> CompletionOwner
          EllieSpeaker -> CompletionEllie
      , completionMessageText = ellieLineText line
      }

deliverProviderError :: EllieState -> ProviderError -> IO ()
deliverProviderError state providerError = do
  let message = providerErrorMessage providerError
  putStrLn ("[ELLIE] " ++ T.unpack message)
  writeIORef (ellieTurnQueryCount state) 0
  writeIORef (ellieTurnQueryResults state) []
  writeIORef (ellieStatus state) $ case providerError of
    ProviderUnavailable{} -> EllieProviderUnavailable
    _ -> EllieTurnFailed
  writeIORef (ellieResult state) message
  -- [ELLIE-LOOK] the status light names the failure class (amber = try again soon).
  writeIORef (ellieTurnFault state) (Just (ellieTurnFaultLight providerError))
  appendLine state EllieSpeaker ActionFailed message
  -- [ELLIE-AUTH] an "auth" result re-probes, so the status stops saying signed in.
  -- [K] It first marks the active provider Rejected itself: `auth status` is local
  -- and can still say logged in while the API refuses the sign-in.
  case providerError of
    ProviderAuth{} -> do
      noteEllieTurnAuth state True
      kickEllieAuthProbe state
    _ -> pure ()

drainEllieIngress :: CommandSurface -> EllieState -> IO ()
drainEllieIngress surface state = do
  next <- atomically (tryReadTBQueue (ellieIngressQueue state))
  case next of
    Nothing -> pure ()
    Just ingress -> do
      writeIORef (ellieInFlight state) False
      generation <- readIORef (ellieGeneration state)
      if ingressGeneration ingress /= generation
        then setFailure state "stale Ellie completion discarded"
        else case ingressReply ingress of
          Left err -> deliverProviderError state err
          Right reply -> do
            -- [ELLIE-AUTH K] a turn that answered lifts a turn's "auth" mark.
            noteEllieTurnAuth state False
            -- [ELLIE-LOOK] and the last failure's light.
            writeIORef (ellieTurnFault state) Nothing
            enforcePersonaPolicy state reply >>= handleCompletionReply surface state
      drainEllieIngress surface state

enforcePersonaPolicy :: EllieState -> CompletionReply -> IO CompletionReply
enforcePersonaPolicy state reply = do
  ownerQuestion <- latestOwnerQuestion state
  pure $ if explicitOutOfWorldTopic ownerQuestion
         || explicitOutOfWorldTopic (replyMessage reply)
    then ReplyText Refusal
      (inWorldIgnoranceReply ownerQuestion)
    else reply

-- Ellie does not know an "outside world" exists.  This render-side guard is
-- deliberately phrased as ordinary Second Life ignorance, never as a policy,
-- capability disclaimer, or meta refusal.
inWorldIgnoranceReply :: Text -> Text
inWorldIgnoranceReply rawText
  | has "arizona" = "Arizona? What sim is that in?"
  | has "pittsburgh" = "Pittsburgh? What sim is that in?"
  | has "weather" = "Weather where? Give me a sim or parcel name."
  | has "headline" || has "news" = "News from which group or venue?"
  | has "election" || has "politics" = "Politics? Is that a roleplay sim?"
  | has "stock price" = "Stock? Is that a marketplace object or a group?"
  | has "sports score" = "Score for which in-world game?"
  | has "recipe" = "Recipe? Is that a notecard or a resident?"
  | has "write code" || has "programming" =
      "Code? Is that a resident or a script in your inventory?"
  | otherwise =
      "I don't know that sim, parcel, group, or resident. What is it called in Second Life?"
  where
    folded = T.toCaseFold rawText
    has needle = needle `T.isInfixOf` folded

replyMessage :: CompletionReply -> Text
replyMessage (ReplyText _ message) = message
replyMessage (ReplyCommand _ message _) = message
replyMessage (ReplyQuery _ message _) = message

explicitOutOfWorldTopic :: Text -> Bool
explicitOutOfWorldTopic rawText =
  let text = T.toCaseFold rawText
      blockedTopics =
        [ "forecast", "pittsburgh", "arizona", "headline", "news"
        , "election", "politics", "stock price", "sports score"
        , "recipe", "write code", "programming"
        ]
      tokens = topicTokens text
      weatherTopic =
        "weather" `elem` tokens
        && ( any (`elem` tokens)
               [ "current", "today", "tomorrow", "temperature", "degree"
               , "degrees", "fahrenheit", "celsius", "rain", "raining"
               , "snow", "snowing", "sunny", "cloudy", "humidity"
               ]
             || containsTokenPair "weather" "in" tokens
             || containsTokenPair "weather" "for" tokens
             || containsTokenPair "weather" "at" tokens
             || containsTokenPair "real" "world" tokens
             || containsTokenPair "wind" "speed" tokens
           )
  in weatherTopic || any (`T.isInfixOf` text) blockedTopics

topicTokens :: Text -> [Text]
topicTokens = T.words . T.map (\c -> if isAlphaNum c then c else ' ')

containsTokenPair :: Text -> Text -> [Text] -> Bool
containsTokenPair first second = go
  where
    go (a:b:rest) = (a == first && b == second) || go (b:rest)
    go _ = False

handleCompletionReply :: CommandSurface -> EllieState -> CompletionReply -> IO ()
handleCompletionReply _ state (ReplyText semantic message) = do
  writeIORef (ellieTurnQueryCount state) 0
  writeIORef (ellieTurnQueryResults state) []
  writeIORef (ellieStatus state) EllieProviderReady
  writeIORef (ellieResult state) message
  appendLine state EllieSpeaker semantic message
handleCompletionReply surface state (ReplyCommand semantic message maybeProposal) = do
  writeIORef (ellieTurnQueryCount state) 0
  writeIORef (ellieTurnQueryResults state) []
  appendLine state EllieSpeaker semantic message
  case maybeProposal of
    Nothing -> setFailure state "provider command reply omitted its proposal"
    Just proposal -> case lookupProviderCommandDoc (proposedName proposal) of
      Nothing -> setFailure state
        ("provider command is unknown, stubbed, or quarantined: " <> proposedName proposal)
      Just policy -> do
        let args = map proposedArgToCmdArg (proposedArgs proposal)
        case commandDocConfirm policy of
          NoConfirm -> runProposal surface state proposal
          _ -> do
            writeIORef (elliePending state) (Just proposal)
            writeIORef (ellieStatus state) EllieConfirmationRequired
            writeIORef (ellieResult state)
              ("Preview: " <> proposedName proposal <> formatArgs args)
            appendLine state EllieSpeaker NeedsConfirmation
              ("Preview: " <> proposedName proposal <> formatArgs args)
handleCompletionReply surface state (ReplyQuery semantic message maybeQuery) = do
  appendLine state EllieSpeaker semantic message
  case maybeQuery of
    Nothing -> setFailure state "provider query reply omitted its proposal"
    Just query -> do
      queryCount <- readIORef (ellieTurnQueryCount state)
      if queryCount >= maxQueriesPerOwnerTurn
        then setFailure state
          ("Ellie reached the " <> T.pack (show maxQueriesPerOwnerTurn)
            <> "-query limit for one owner turn")
        else case lookupProviderQueryDoc (proposedQueryName query) of
          Nothing -> setFailure state
            ("provider query is unknown or unavailable: " <> proposedQueryName query)
          Just _ -> do
            result <- runQuery surface (proposedQueryName query)
              (map proposedArgToCmdArg (proposedQueryArgs query))
            case result of
              QueryRows rows -> do
                -- [TPV-2e] the rows as they may leave: no avatar name / UUID
                handles0 <- readIORef (ellieAvatarHandles state)
                let (handles1, providerRows) =
                      providerQueryRows handles0 (proposedQueryName query) rows
                writeIORef (ellieAvatarHandles state) handles1
                launchQueryFollowup state providerRows
              QueryInvalidArgs detail -> setFailure state detail
              QueryNotFound name -> setFailure state ("query not found: " <> name)
              QueryNotImplemented name -> setFailure state ("query unavailable: " <> name)

launchQueryFollowup :: EllieState -> [[CmdArg]] -> IO ()
launchQueryFollowup state rows = do
  calls <- readIORef (ellieCalls state)
  if calls >= ellieSessionCap state
    then setFailure state "Ellie per-session completion cap reached before query answer"
    else do
      providerResult <- submissionProvider state
      case providerResult of
        Left err -> deliverProviderError state err
        Right provider -> do
          ownerQuestion <- latestOwnerQuestion state
          history0 <- completionFollowupTranscript state
          requestNumber <- atomicModifyIORef' (ellieNextRequest state) (\n -> (n + 1, n))
          generation <- readIORef (ellieGeneration state)
          registryJSON <- readIORef (ellieRegistrySnapshot state)
          let resultText = TE.decodeUtf8 (BL.toStrict (Aeson.encode rows))
              resultMessage = CompletionMessage CompletionQueryResult resultText
          modifyIORef' (ellieTurnQueryCount state) (+ 1)
          modifyIORef' (ellieTurnQueryResults state) (<> [resultMessage])
          queryResults <- readIORef (ellieTurnQueryResults state)
          let
              !request = CompletionRequest
                { completionRequestId = RequestId requestNumber
                , completionConversation = ConversationId generation
                , completionOwnerText = ownerQuestion
                , completionHistory = history0 <> queryResults
                , completionRegistryJSON = registryJSON
                }
          modifyIORef' (ellieCalls state) (+ 1)
          writeIORef (ellieInFlight state) True
          writeIORef (ellieStatus state) EllieProviderAnswering
          launchCompletionWorker provider generation (ellieIngressQueue state) request

latestOwnerQuestion :: EllieState -> IO Text
latestOwnerQuestion state = do
  lines0 <- toList <$> readIORef (ellieLines state)
  pure $ case [ellieLineText line | line <- reverse lines0,
              ellieLineSpeaker line == OwnerSpeaker] of
    question : _ -> question
    [] -> "Answer from the latest viewer query result."

completionFollowupTranscript :: EllieState -> IO [CompletionMessage]
completionFollowupTranscript state = do
  lines0 <- toList <$> readIORef (ellieLines state)
  let withoutCurrentOwner = reverse (dropLatestOwner (reverse lines0))
      bounded = drop (max 0 (length withoutCurrentOwner - 24)) withoutCurrentOwner
  pure (map lineToCompletionMessage bounded)
  where
    dropLatestOwner [] = []
    dropLatestOwner (line : rest)
      | ellieLineSpeaker line == OwnerSpeaker = rest
      | otherwise = line : dropLatestOwner rest

lineToCompletionMessage :: EllieLine -> CompletionMessage
lineToCompletionMessage line = CompletionMessage
  { completionMessageRole = case ellieLineSpeaker line of
      OwnerSpeaker -> CompletionOwner
      EllieSpeaker -> CompletionEllie
  , completionMessageText = ellieLineText line
  }

maxQueriesPerOwnerTurn :: Int
maxQueriesPerOwnerTurn = 8

-- | [TPV-2e] A query's rows as they may leave for ANY provider (TPV policy 2.e: no SL
-- username and no avatar UUID). @nearby.avatars@ is the one query whose rows name avatars
-- (its "name" is the legacy name = the username; there is no display-name store, so no
-- display name goes either). Each of its rows leaves as a WHITELIST: a handle ("you" for
-- the owner, "avatar N" for anyone else, N kept in the local 'AvatarHandles'), x / y / z and
-- is_self; the uuid, the name and any column added later never leave. The other queries'
-- rows carry no avatar identity (checked 2026-12-09: inv.search / inv.worn / inv.recent =
-- kind, name, item or folder id, asset / inventory type, description, no creator or owner;
-- outfit.list = name, item_count; landmark.list = name, category, description;
-- region.population = region, count, refreshing, updated_at; parcel.music = stream_url,
-- available, playing, muted) and pass unchanged.
providerQueryRows :: AvatarHandles -> Text -> [[CmdArg]] -> (AvatarHandles, [[CmdArg]])
providerQueryRows handles0 queryName rows
  | queryName == "nearby.avatars" = mapAccumL privateRow handles0 rows
  | otherwise = (handles0, rows)
  where
    privateRow handles row =
      let isSelf = or [ flag | CmdBool "is_self" flag <- row ]
          textOf key = case [ value | CmdText name value <- row, name == key ] of
            value : _ -> value
            [] -> ""
          position = [ arg | arg@(CmdFloat name _) <- row, name `elem` ["x", "y", "z"] ]
          (handle, handles')
            | isSelf = ("you", handles)
            | otherwise =
                let (n, next) = avatarHandleFor (textOf "uuid") (textOf "name") handles
                in (avatarHandleText n, next)
      in (handles', CmdText "handle" handle : position ++ [CmdBool "is_self" isSelf])

formatArgs :: [CmdArg] -> Text
formatArgs [] = ""
formatArgs args = " [" <> T.intercalate ", " (map formatArg args) <> "]"

formatArg :: CmdArg -> Text
formatArg arg = cmdArgName arg <> "=" <> case arg of
  CmdText _ value -> "\"" <> value <> "\""
  CmdInt _ value -> T.pack (show value)
  CmdFloat _ value -> T.pack (show value)
  CmdBool _ value -> if value then "true" else "false"
  CmdUUID _ value -> T.pack (show value)

cmdArgName :: CmdArg -> Text
cmdArgName (CmdText name _) = name
cmdArgName (CmdInt name _) = name
cmdArgName (CmdFloat name _) = name
cmdArgName (CmdBool name _) = name
cmdArgName (CmdUUID name _) = name

proposedArgToCmdArg :: ProposedArg -> CmdArg
proposedArgToCmdArg proposed = case proposed of
  ProposedText name value -> CmdText name value
  ProposedInt name value -> CmdInt name value
  ProposedFloat name value -> CmdFloat name value
  ProposedBool name value -> CmdBool name value

runProposal :: CommandSurface -> EllieState -> ProposedCommand -> IO ()
runProposal surface state proposal = do
  result <- runCommand surface (proposedName proposal)
    (map proposedArgToCmdArg (proposedArgs proposal))
  (semantic, message) <- case result of
    CmdSucceeded detail -> do
      successMessage <- personalitySuccess state proposal detail
      pure (ActionAccepted, successMessage)
    CmdInvalidArgs detail -> pure (ActionFailed, detail)
    CmdNotFound name -> pure (ActionFailed, "command not found: " <> name)
    CmdNotImplemented name -> pure (ActionFailed, "command unavailable: " <> name)
  writeIORef (ellieResult state) message
  writeIORef (ellieStatus state) $ case semantic of
    ActionAccepted -> EllieProviderReady
    _ -> EllieCommandFailed
  appendLine state EllieSpeaker semantic message

personalitySuccess :: EllieState -> ProposedCommand -> Text -> IO Text
personalitySuccess state proposal fallback
  | proposedName proposal `elem` ["tp.home", "tp.landmark", "tp.region"] = do
      cursor <- atomicModifyIORef' (ellieTeleportAckCursor state) $ \current ->
        (current + 1, current)
      let target = teleportTarget proposal
          destination = maybe "" (" " <>) target
          acknowledgements =
            [ "Yeah, okay - let's go" <> destination <> "."
            , "All right," <> maybe " we're off." (<> " it is.") target
            , "Sure. Come on, let's go."
            , "Yep - taking us there now."
            ]
      pure (acknowledgements !! (cursor `mod` length acknowledgements))
  | otherwise = pure fallback

teleportTarget :: ProposedCommand -> Maybe Text
teleportTarget proposal
  | proposedName proposal == "tp.home" = Just "home"
  | otherwise = case
      [ value
      | ProposedText name value <- proposedArgs proposal
      , name `elem` ["name", "region"]
      ] of
      value : _ -> Just value
      [] -> Nothing

confirmEllieProposal :: CommandSurface -> EllieState -> IO ()
confirmEllieProposal surface state = do
  pending <- atomicModifyIORef' (elliePending state) (\value -> (Nothing, value))
  case pending of
    Nothing -> setFailure state "no Ellie proposal is awaiting confirmation"
    Just proposal -> runProposal surface state proposal

rejectEllieProposal :: EllieState -> IO ()
rejectEllieProposal state = do
  pending <- atomicModifyIORef' (elliePending state) (\value -> (Nothing, value))
  case pending of
    Nothing -> setFailure state "no Ellie proposal is awaiting rejection"
    Just _ -> do
      writeIORef (ellieStatus state) EllieProviderReady
      writeIORef (ellieResult state) "Okay, we'll stay right here."
      appendLine state EllieSpeaker Refusal "Okay, we'll stay right here."

processEllieEvents :: CommandSurface -> EllieState -> [UIEvent] -> IO ()
processEllieEvents surface state events = do
  drainEllieIngress surface state
  mapM_ handle events
  where
    submitCurrentInput = do
      text <- getInputBuf (fromIntegral WidgetIds.ellieInput)
      let ownerText = T.strip (T.pack text)
      unless (T.null ownerText) $ do
        -- InputTextPersist reports TextChanged only when Enter is pressed.
        -- Clear both the engine-owned buffer and the mirrored state before the
        -- asynchronous turn starts so Enter and the Send button are identical.
        setInputBuf (fromIntegral WidgetIds.ellieInput) ""
        writeIORef (ellieInput state) ""
        submitEllieText state ownerText
    handle (TextChanged eid) | eid == fromIntegral WidgetIds.ellieInput =
      submitCurrentInput
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieSend =
      submitCurrentInput
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieConfirm =
      confirmEllieProposal surface state
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieReject =
      rejectEllieProposal state
    -- [ELLIE-LOOK] a "try asking me" button sends its text exactly as if typed, through
    -- the ACTIVE provider (Envy 2026-12-07: never a silent provider switch).
    handle (ButtonClicked eid)
      | Just prompt <- tryAskPrompt eid = submitEllieText state prompt
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieProvidersToggle =
      modifyIORef' (ellieProvidersOpen state) not
    handle _ = pure ()
    tryAskPrompt eid =
      let slot = fromIntegral eid - WidgetIds.ellieTryAskBase
      in if slot >= 0 && slot < length ellieTryAsking then Just (ellieTryAsking !! slot) else Nothing

-- | Deterministic test helper: wait for the one allowed worker request, drain
-- it on this calling thread, and fail boundedly rather than sleeping forever.
waitEllieIdle :: CommandSurface -> EllieState -> IO Bool
waitEllieIdle surface state = go (200 :: Int)
  where
    go 0 = pure False
    go remaining = do
      drainEllieIngress surface state
      busy <- readIORef (ellieInFlight state)
      if not busy
        then pure True
        else threadDelay 1000 >> go (remaining - 1)

-- Keep an explicit use so the capability-free transcript type remains
-- exercised by warning-clean builds when rendering is compiled separately.
_ellieLineCount :: EllieState -> IO Int
_ellieLineCount state = length . toList <$> readIORef (ellieLines state)
