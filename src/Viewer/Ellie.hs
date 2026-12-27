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
  , acceptEllieNotice
  , processEllieEvents
  , waitEllieIdle
  , providerQueryRows
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically, tryReadTBQueue)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.IORef
import Data.List (mapAccumL)
import Data.Maybe (isJust)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)

import Viewer.CommandSurface
import Viewer.Ellie.Config (ellieNoticeFileFor, loadEllieNoticeOk, saveEllieNoticeOk)
import Viewer.Ellie.Notice (EllieHeld(..), ellieNoticeKey, ellieNoticeOwed)
import Viewer.Ellie.Outbound (KnownAvatar(..), SealReport(..), sealOutbound)
import Viewer.Ellie.Providers
  ( buildActiveEllieProvider, ellieProviderConfigPath, kickEllieAuthProbe, noteEllieTurnAuth
  , refreshEllieProviderMenu, windowOffers )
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

-- | A provider that sends to no company (the offline scripted one, a test's), so no notice
-- is owed. A company's goes through 'Viewer.Ellie.Providers.installCompanyProvider'.
installCompletionProvider :: EllieState -> CompletionProvider -> IO ()
installCompletionProvider state provider = do
  writeIORef (ellieNoticeFor state) Nothing
  writeIORef (ellieProviderOverride state) (Just provider)
  writeIORef (ellieProviderInitError state) Nothing
  writeIORef (ellieStatus state) EllieProviderReady

scriptedCompletionProvider :: CompletionProvider
scriptedCompletionProvider = CompletionProvider $ \sealed ->
  let request = outboundRequest sealed in pure . Right $
    case latestQueryResult (completionHistory request) of
      Just resultJSON
        -- [TPV-2e] nearby rows reach a provider as handles; the panel shows the name.
        | "\"avatar 1\"" `T.isInfixOf` resultJSON -> ReplyText Neutral
            "avatar 1 is nearby with us right now."
        | "https://gate.example\"" `T.isInfixOf` resultJSON -> ReplyText Neutral
            "Parcel music is playing from https://gate.example right now."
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

-- | A line of this turn: it counts as strangers' text when the turn read any.
appendLine :: EllieState -> EllieSpeaker -> ReplySemantic -> Text -> IO ()
appendLine state speaker semantic message = do
  foreignText <- readIORef (ellieTurnForeign state)
  appendLineWith foreignText state speaker semantic message

-- | A line made from viewer data (a landmark's own name), whatever the turn read.
appendForeignLine :: EllieState -> EllieSpeaker -> ReplySemantic -> Text -> IO ()
appendForeignLine = appendLineWith True

appendLineWith :: Bool -> EllieState -> EllieSpeaker -> ReplySemantic -> Text -> IO ()
appendLineWith foreignText state speaker semantic message = do
  modifyIORef' (ellieLines state) $ \lines0 ->
    let lines1 = lines0 Seq.|> EllieLine speaker semantic message foreignText
    in if Seq.length lines1 > 128 then Seq.drop 1 lines1 else lines1
  writeIORef (ellieScrollBottom state) True

setFailure :: EllieState -> Text -> IO ()
setFailure state message = do
  writeIORef (ellieStatus state) EllieTurnFailed
  writeIORef (ellieResult state) message
  appendLine state EllieSpeaker ActionFailed message

-- | She proposed something that is not hers to do: the viewer has no such command, or keeps it from
-- her. A look-up proposed as a command (or the other way round) is only a slip.
cannotDoThat :: Text -> Text
cannotDoThat name
  | isJust (lookupProviderCommandDoc name) || isJust (lookupProviderQueryDoc name) = mixedUp name
  | otherwise = ellieCannotLine <> " (" <> T.take 40 name <> ")"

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
      writeIORef (ellieResult state) (ellieProviderErrorLine err)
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
            else pure . Left . ProviderUnavailable $
              "I'm not connected yet, so nothing was sent. Press Providers at the top of my window and pick who answers."

submitEllieText :: CommandSurface -> EllieState -> Text -> IO ()
submitEllieText surface state rawText = do
  let ownerText = T.strip rawText
  unless (T.null ownerText) $ do
    busy <- readIORef (ellieInFlight state)
    waiting <- if busy then pure False else holdForNotice state ownerText
    -- No limit per session: a turn starts only with the user's own question, and one turn
    -- stops at eight look-ups.
    if busy
        then do
          writeIORef (ellieStatus state) EllieProviderWorking
          writeIORef (ellieResult state) ellieBusyLine
        else unless waiting $ do
          writeIORef (ellieTurnQueryCount state) 0
          writeIORef (ellieTurnQueryResults state) []
          writeIORef (elliePending state) Nothing
          writeIORef (elliePendingPlace state) ""
          writeIORef (ellieTurnForeign state) False
          writeIORef (ellieTurnLeftOut state) 0
          writeIORef (ellieTurnUnread state) 0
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
              transcript <- completionTranscript surface state ownerText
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
              sealed <- sealRequest surface state request
              launchCompletionWorker provider generation
                (ellieIngressQueue state) sealed

-- | True = the installed provider's company has no OK yet ('Viewer.Ellie.Notice'): the
-- question is kept, the panel shows the notice, and nothing is sent or added to the chat.
holdForNotice :: EllieState -> Text -> IO Bool
holdForNotice state question = do
  owed <- ellieNoticeOwed <$> readIORef (ellieNoticeOk state) <*> readIORef (ellieNoticeFor state)
  writeIORef (ellieHeld state) (EllieHeld question <$> owed)
  case owed of
    Nothing -> pure False
    Just _ -> do
      writeIORef (elliePending state) Nothing
      writeIORef (elliePendingPlace state) ""
      writeIORef (ellieStatus state) EllieConfirmationRequired
      writeIORef (ellieResult state) ""
      writeIORef (ellieScrollBottom state) True
      pure True

-- | The notice's OK button, and the only place an OK is given. It counts for the company
-- the button named; then the kept question goes the normal way, through the rule again.
acceptEllieNotice :: CommandSurface -> EllieState -> IO ()
acceptEllieNotice surface state = do
  held <- atomicModifyIORef' (ellieHeld state) (\value -> (Nothing, value))
  forM_ held $ \(EllieHeld question notice) -> do
    installed <- readIORef (ellieNoticeFor state)
    when (installed == Just notice) $ do
      modifyIORef' (ellieNoticeOk state) (Set.insert (ellieNoticeKey notice))
      file <- ellieNoticeFileFor <$> ellieProviderConfigPath
      saved <- loadEllieNoticeOk file      -- with the built-in list they do not count, but they stay
      readIORef (ellieNoticeOk state) >>= saveEllieNoticeOk file . Set.union saved
    submitEllieText surface state question

-- | The last step before a request leaves ('Viewer.Ellie.Outbound'). PIN_RENDER: reads the
-- known names and forces the sealed request here, so the worker forces nothing of ours.
sealRequest :: CommandSurface -> EllieState -> CompletionRequest -> IO OutboundRequest
sealRequest surface state request = do
  known <- map (\(uuid, name, self, close) -> KnownAvatar uuid name self close) <$> knownAvatars surface
  handles0 <- readIORef (ellieAvatarHandles state)
  let (!handles1, report, sealed0) = sealOutbound handles0 known request
  !sealed <- evaluate (force sealed0)
  !typed <- evaluate (force (srTypedNames report))
  writeIORef (ellieAvatarHandles state) handles1
  writeIORef (ellieTurnTyped state) typed
  modifyIORef' (ellieTurnLeftOut state) (+ srRowsLeftOut report)
  pure sealed

-- | The earlier chat of a new turn. "Take me home" needs none of it, so lines that may
-- repeat strangers' text stay out of that request and it needs no click.
completionTranscript :: CommandSurface -> EllieState -> Text -> IO [CompletionMessage]
completionTranscript surface state ownerText = do
  tells <- tellsHiddenPlace surface
  lines0 <- toList <$> readIORef (ellieLines state)
  -- submitEllieText appends the current owner turn before provider/config
  -- validation so loud failures remain visible. The dedicated owner_text field
  -- carries that turn to the adapter; history contains only prior turns.
  let prior = case reverse lines0 of
        [] -> []
        (_current : rest) -> reverse rest
      bounded = drop (max 0 (length prior - 24)) prior
      sent = filter (\line -> not (tells line || plainHomeOrder ownerText && ellieLineForeign line)) bounded
  writeIORef (ellieTurnForeign state) (any ellieLineForeign sent)
  pure (map lineToCompletionMessage sent)

-- | While a worn item hides the location, her lines that may tell it stay here: those with one
-- of its names, and all that may repeat looked-up text (they can tell the place in other words).
tellsHiddenPlace :: CommandSurface -> IO (EllieLine -> Bool)
tellsHiddenPlace surface = maybe (const False) tells <$> hiddenPlaces surface
  where
    tells names line = ellieLineSpeaker line == EllieSpeaker
      && (ellieLineForeign line || any (`T.isInfixOf` T.toCaseFold (ellieLineText line)) names)

deliverProviderError :: EllieState -> ProviderError -> IO ()
deliverProviderError state providerError = do
  let message = ellieProviderErrorLine providerError
  putStrLn ("[ELLIE] no answer: " ++ T.unpack (ellieProviderErrorDetail providerError))
  writeIORef (ellieTurnQueryCount state) 0
  writeIORef (ellieTurnQueryResults state) []
  writeIORef (ellieStatus state) $ case providerError of
    ProviderUnavailable{} -> EllieProviderUnavailable
    _ -> EllieTurnFailed
  writeIORef (ellieResult state) message
  -- [ELLIE-LOOK] the status light names the failure class (amber = try again soon).
  writeIORef (ellieTurnFault state) (Just (ellieTurnFaultLight providerError))
  -- Nobody to ask yet: the offer under the question says what is missing and has the button. A
  -- second line above it said "press Sign in" while that button read "Install".
  offered <- windowOffers state
  case providerError of
    ProviderUnavailable{} | offered -> writeIORef (ellieScrollBottom state) True
    _ -> appendLine state EllieSpeaker ActionFailed message
  -- [ELLIE-AUTH] an "auth" result re-probes, so the status stops saying signed in.
  -- [K] It first marks the active provider Rejected itself: `auth status` is local
  -- and can still say logged in while the API refuses the sign-in.
  case providerError of
    ProviderFailed EllieFailKey _ -> noteEllieTurnAuth state True   -- its row says "API key refused"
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
        then setFailure state "An old answer came in late, so I left it out. Please ask me again."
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
  leftOut <- readIORef (ellieTurnLeftOut state)
  when (leftOut > 0) $ appendLine state EllieSpeaker Neutral
    "I left something out, because it may show another resident's name."
  -- not left to the model: "you have none" is wrong while folders are still coming in
  unread <- readIORef (ellieTurnUnread state)
  when (unread > 0) $ appendLine state EllieSpeaker Neutral
    "Your inventory is still loading, so there may be more than I could see."
handleCompletionReply surface state (ReplyCommand semantic message maybeProposal) = do
  writeIORef (ellieTurnQueryCount state) 0
  writeIORef (ellieTurnQueryResults state) []
  appendLine state EllieSpeaker semantic message
  case maybeProposal of
    Nothing -> setFailure state "I lost my thread there. Please ask me again."
    Just received -> case lookupProviderCommandDoc (proposedName received) of
      Nothing -> setFailure state
        (cannotDoThat (proposedName received))
      Just policy -> do
        restore <- argumentNames state
        let proposal = received { proposedArgs = map restore (proposedArgs received) }
            args = map proposedArgToCmdArg (proposedArgs proposal)
        -- A teleport runs at once only when the owner named this very place in this
        -- message and the request held no text strangers wrote; else a Go button.
        planned <- planTeleport surface (proposedName proposal) args
        foreignText <- readIORef (ellieTurnForeign state)
        ownerText <- latestOwnerQuestion state
        case (planned, commandDocConfirm policy) of
          (Just (Left failed), _) -> reportCommandResult state proposal failed
          (Just (Right plan), _)
            | not foreignText && teleportNamedByOwner ownerText plan ->
                runProposal surface state proposal
            | otherwise -> holdProposal state proposal (tplPlace plan)
                ("Go to " <> tplPlace plan <> "?")
          (Nothing, NoConfirm) -> runProposal surface state proposal
          (Nothing, ConfirmUnlessNamed) | proposedName proposal == "ui.search" ->
            maybe (runProposal surface state proposal) (holdProposal state proposal "") (searchQuestion ownerText args)
          (Nothing, _) -> holdProposal state proposal ""
            ("Preview: " <> proposedName proposal <> formatArgs args)
handleCompletionReply surface state (ReplyQuery semantic message maybeQuery) = do
  appendLine state EllieSpeaker semantic message
  case maybeQuery of
    Nothing -> setFailure state "I lost my thread there. Please ask me again."
    Just query -> do
      queryCount <- readIORef (ellieTurnQueryCount state)
      if queryCount >= maxQueriesPerOwnerTurn
        then setFailure state
          ("I looked things up " <> T.pack (show maxQueriesPerOwnerTurn)
            <> " times and still have no answer, so I stopped. Try asking for one thing at a time.")
        else case lookupProviderQueryDoc (proposedQueryName query) of
          Nothing -> setFailure state
            (cannotDoThat (proposedQueryName query))
          Just _ -> do
            restore <- argumentNames state
            result <- runQuery surface (proposedQueryName query)
              (map (proposedArgToCmdArg . restore) (proposedQueryArgs query))
            case result of
              QueryRows rows -> do
                -- [TPV-2e] the rows as they may leave: no avatar name / UUID
                handles0 <- readIORef (ellieAvatarHandles state)
                let (handles1, providerRows) =
                      providerQueryRows handles0 (proposedQueryName query) rows
                writeIORef (ellieAvatarHandles state) handles1
                modifyIORef' (ellieTurnLeftOut state) (+ (length rows - length providerRows))
                forM_ [ n | row <- rows, CmdInt key n <- row, key == inventoryUnreadKey ] $
                  modifyIORef' (ellieTurnUnread state) . max
                launchQueryFollowup surface state providerRows
              QueryWithheld said -> handleCompletionReply surface state (ReplyText Neutral said)
              QueryInvalidArgs detail -> setFailure state detail
              QueryNotFound name -> setFailure state (cannotDoThat name)
              QueryNotImplemented name -> setFailure state (cannotDoThat name)

-- | Hold a command until the owner presses its button. @place@ = a teleport's real
-- destination ("" = not a teleport).
holdProposal :: EllieState -> ProposedCommand -> Text -> Text -> IO ()
holdProposal state proposal place question = do
  writeIORef (elliePending state) (Just proposal)
  writeIORef (elliePendingPlace state) place
  writeIORef (ellieStatus state) EllieConfirmationRequired
  writeIORef (ellieResult state) question
  appendForeignLine state EllieSpeaker NeedsConfirmation question

-- | A handle in an argument becomes the name again before the viewer uses it: the words
-- the owner typed this turn, else the avatar's name.
argumentNames :: EllieState -> IO (ProposedArg -> ProposedArg)
argumentNames state = do
  handles <- withTypedNames <$> readIORef (ellieTurnTyped state) <*> readIORef (ellieAvatarHandles state)
  pure $ \arg -> case arg of
    ProposedText name value -> ProposedText name (displayWithAvatarNames handles value)
    _ -> arg

launchQueryFollowup :: CommandSurface -> EllieState -> [[CmdArg]] -> IO ()
launchQueryFollowup surface state rows = do
  -- the user may have switched to another company while she was looking this up
  waiting <- latestOwnerQuestion state >>= holdForNotice state
  -- The question now waits with the notice; the OK asks it again from the start. So the turn
  -- cut short leaves the chat, else the question would stand there twice.
  when waiting $ modifyIORef' (ellieLines state) dropLatestTurn
  unless waiting $ do
      providerResult <- submissionProvider state
      case providerResult of
        Left err -> deliverProviderError state err
        Right provider -> do
          ownerQuestion <- latestOwnerQuestion state
          history0 <- completionFollowupTranscript surface state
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
          -- item, landmark and parcel text is written by other residents
          writeIORef (ellieTurnForeign state) True
          sealed <- sealRequest surface state request
          launchCompletionWorker provider generation (ellieIngressQueue state) sealed

-- | The chat without the newest question and everything after it.
dropLatestTurn :: Seq.Seq EllieLine -> Seq.Seq EllieLine
dropLatestTurn lines0 = case Seq.findIndexR ((== OwnerSpeaker) . ellieLineSpeaker) lines0 of
  Just newest -> Seq.take newest lines0
  Nothing -> lines0

latestOwnerQuestion :: EllieState -> IO Text
latestOwnerQuestion state = do
  lines0 <- toList <$> readIORef (ellieLines state)
  pure $ case [ellieLineText line | line <- reverse lines0,
              ellieLineSpeaker line == OwnerSpeaker] of
    question : _ -> question
    [] -> "Answer from the latest viewer query result."

completionFollowupTranscript :: CommandSurface -> EllieState -> IO [CompletionMessage]
completionFollowupTranscript surface state = do
  tells <- tellsHiddenPlace surface
  lines0 <- filter (not . tells) . toList <$> readIORef (ellieLines state)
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
-- is_self; the uuid, the name and any column added later never leave.
--
-- The other queries' rows are free text (an item, folder, outfit or landmark can be named
-- after a resident), so none of them is taken as name-free: every row still goes through
-- 'Viewer.Ellie.Outbound.sealOutbound'. Three things are cut here already: calling cards (the
-- item name IS an avatar's name), the item / folder id (no command she has takes one), and
-- everything of the music stream's address but its host.
providerQueryRows :: AvatarHandles -> Text -> [[CmdArg]] -> (AvatarHandles, [[CmdArg]])
providerQueryRows handles0 queryName rows
  | queryName == "nearby.avatars" = mapAccumL privateRow handles0 rows
  | "inv." `T.isPrefixOf` queryName =
      (handles0, [ filter ((/= "id") . cmdArgName) row | row <- rows, CmdInt "asset_type" 2 `notElem` row ])
  | queryName == "parcel.music" = (handles0, map (map streamHost) rows)
  | otherwise = (handles0, rows)
  where
    streamHost (CmdText "stream_url" url) =
      let (scheme, rest) = T.breakOn "://" url
          host = T.takeWhile (`notElem` ("/?#" :: String)) (T.drop 3 rest)
      in CmdText "stream_url" $
           if T.null host then "" else scheme <> "://" <> T.takeWhileEnd (/= '@') host
    streamHost arg = arg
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
  reportCommandResult state proposal result

reportCommandResult :: EllieState -> ProposedCommand -> CmdResult -> IO ()
reportCommandResult state proposal result = do
  (semantic, message) <- case result of
    CmdSucceeded detail -> do
      successMessage <- personalitySuccess state proposal detail
      pure (ActionAccepted, successMessage)
    CmdInvalidArgs detail -> pure (ActionFailed, detail)
    CmdNotFound name -> pure (ActionFailed, cannotDoThat name)
    CmdNotImplemented name -> pure (ActionFailed, cannotDoThat name)
  writeIORef (ellieResult state) message
  writeIORef (ellieStatus state) $ case semantic of
    ActionAccepted -> EllieProviderReady
    _ -> EllieCommandFailed
  -- a refusal can list saved places by name
  (if semantic == ActionAccepted then appendLine else appendForeignLine)
    state EllieSpeaker semantic message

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
    Nothing -> setFailure state "There is nothing waiting for your OK any more. Please ask me again."
    Just proposal -> do
      shown <- readIORef (elliePendingPlace state)
      planned <- planTeleport surface (proposedName proposal)
        (map proposedArgToCmdArg (proposedArgs proposal))
      case planned of
        -- the owner pressed a button that named another place: ask again
        Just (Right plan) | tplPlace plan /= shown ->
          holdProposal state proposal (tplPlace plan)
            ("That place has changed. Go to " <> tplPlace plan <> "?")
        _ -> runProposal surface state proposal

rejectEllieProposal :: EllieState -> IO ()
rejectEllieProposal state = do
  pending <- atomicModifyIORef' (elliePending state) (\value -> (Nothing, value))
  case pending of
    Nothing -> setFailure state "There is nothing waiting for your OK any more."
    Just _ -> do
      place <- readIORef (elliePendingPlace state)
      let said = if T.null place then "Okay, I won't." else "Okay, we'll stay right here."
      writeIORef (ellieStatus state) EllieProviderReady
      writeIORef (ellieResult state) said
      appendLine state EllieSpeaker Refusal said

processEllieEvents :: CommandSurface -> EllieState -> [UIEvent] -> IO ()
processEllieEvents surface state events = do
  drainEllieIngress surface state
  mapM_ handle events
  where
    submitCurrentInput = do
      text <- getInputBuf (fromIntegral WidgetIds.ellieInput)
      let ownerText = T.strip (T.pack text)
      busy <- readIORef (ellieInFlight state)
      unless (T.null ownerText) $ if busy then submitEllieText surface state ownerText else do
        -- While she is busy nothing is sent, so the words stay in the box.
        -- InputTextPersist reports TextChanged only when Enter is pressed.
        -- Clear both the engine-owned buffer and the mirrored state before the
        -- asynchronous turn starts so Enter and the Send button are identical.
        setInputBuf (fromIntegral WidgetIds.ellieInput) ""
        writeIORef (ellieInput state) ""
        submitEllieText surface state ownerText
    handle (TextChanged eid) | eid == fromIntegral WidgetIds.ellieInput =
      submitCurrentInput
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieSend =
      submitCurrentInput
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieConfirm =
      confirmEllieProposal surface state
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieReject =
      rejectEllieProposal state
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieNoticeOk =
      acceptEllieNotice surface state
    -- "Not now": the question goes back into her box. Not "nothing was sent": after a switch in
    -- mid look-up the first company already has it
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieNoticeNo = do
      held <- atomicModifyIORef' (ellieHeld state) (\value -> (Nothing, value))
      forM_ held $ \(EllieHeld question _) -> do
        setInputBuf (fromIntegral WidgetIds.ellieInput) (T.unpack question)
        writeIORef (ellieStatus state) EllieProviderReady
        writeIORef (ellieResult state) "Okay, I won't send it."
        writeIORef (ellieScrollBottom state) True   -- the chat is back in the pane, at its newest line
    -- [ELLIE-LOOK] a "try asking me" button sends its text exactly as if typed, through
    -- the ACTIVE provider (Envy 2026-12-07: never a silent provider switch).
    handle (ButtonClicked eid)
      | Just prompt <- tryAskPrompt eid = submitEllieText surface state prompt
    handle (ButtonClicked eid) | eid == fromIntegral WidgetIds.ellieProvidersToggle = do
      modifyIORef' (ellieProvidersOpen state) not
      writeIORef (ellieScrollBottom state) True   -- the list takes room: her last line stays in sight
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
