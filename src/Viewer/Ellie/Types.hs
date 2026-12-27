{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Capability-free data owned by the Ellie panel and provider worker.
-- This module deliberately cannot see GUI state, command handlers, sockets, or
-- viewer actions.
module Viewer.Ellie.Types
  ( RequestId(..)
  , ConversationId(..)
  , ReplySemantic(..)
  , ProposedArg(..)
  , ProposedCommand(..)
  , ProposedQuery(..)
  , CompletionMessageRole(..)
  , CompletionMessage(..)
  , CompletionRequest(..)
  , CompletionReply(..)
  , ProviderError(..)
  , CompletionProvider(..)
  , OutboundRequest
  , outboundRequest
  , unsafeSealOutbound
  , EllieIngress(..)
  , EllieSpeaker(..)
  , EllieLine(..)
  , EllieProviderStatus(..)
  , ellieProviderStatusLabel
  , EllieProviderEntry(..)
  , EllieAuthState(..)
  , ellieProviderEntryStatusLine
  , ellieProvidersListing
  , ellieHeaderStatus
  , ellieHeaderActiveEntry
  , withAuthProbe
  , ellieTurnAuthOverlay
  , EllieFailClass(..)
  , EllieLight(..)
  , ellieLightColour
  , ellieTurnFaultLight
  , ellieChatHelp
  , ellieTypedProvider
  , ellieOffLine
  , ellieProviderErrorLine
  , ellieProviderErrorDetail
  , ellieEntryClosed
  , EllieClosedWhy(..)
  , ellieEntryClosedWhy
  , ellieClosedLine
  , ellieClosedTag
  , ellieGoogleEndedLine
  , ellieEntryNeedsSignIn
  , ellieEntryUsable
  , ellieProviderRowStatus
  , EllieRowButton(..)
  , ellieProviderRowButton
  , ellieStatusLight
  , EllieOffer(..)
  , ellieSignInOffer
  , ellieOfferLine
  , ellieNothingSignedInLine
  , ellieNothingUsableLine
  , epeRuntimeReady
  , ellieGreeting
  , ellieBusyLine
  , ellieResultLine
  , ellieCannotLine
  , ellieMixedUpLine
  , ellieWithoutDetail
  , ellieReadyLine
  , ellieTryAgainLine
  , ellieNothingAnswered
  , ellieTryAsking
  , EllieState(..)
  , newEllieState
  , AvatarHandles
  , emptyAvatarHandles
  , avatarHandleFor
  , avatarHandleText
  , avatarHandleCount
  , displayWithAvatarNames
  , setSelfHandle
  , withTypedNames
  ) where

import Control.Concurrent.MVar (MVar, newMVar)
import Control.Concurrent.STM (TBQueue, newTBQueueIO)
import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isDigit, toLower)
import Data.IORef (IORef, newIORef)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import qualified Data.Set as Set
import GHC.Generics (Generic)
import System.Environment (lookupEnv)  -- [ELLIE-AUTH r7]: the scripted-seam flag, once per state

import Viewer.Ellie.Notice (EllieHeld, EllieNotice)


newtype RequestId = RequestId Int
  deriving (Eq, Ord, Show, Generic, NFData)

newtype ConversationId = ConversationId Int
  deriving (Eq, Ord, Show, Generic, NFData)

data ReplySemantic
  = Neutral
  | Proposal
  | NeedsConfirmation
  | ActionAccepted
  | ActionFailed
  | Refusal
  deriving (Eq, Ord, Show, Generic, NFData)

data ProposedArg
  = ProposedText !Text !Text
  | ProposedInt !Text !Int
  | ProposedFloat !Text !Double
  | ProposedBool !Text !Bool
  deriving (Eq, Show, Generic, NFData)

data ProposedCommand = ProposedCommand
  { proposedName :: !Text
  , proposedArgs :: ![ProposedArg]
  } deriving (Eq, Show, Generic, NFData)

data ProposedQuery = ProposedQuery
  { proposedQueryName :: !Text
  , proposedQueryArgs :: ![ProposedArg]
  } deriving (Eq, Show, Generic, NFData)

data CompletionMessageRole
  = CompletionOwner
  | CompletionEllie
  | CompletionQueryResult
  deriving (Eq, Show, Generic, NFData)

data CompletionMessage = CompletionMessage
  { completionMessageRole :: !CompletionMessageRole
  , completionMessageText :: !Text
  } deriving (Eq, Show, Generic, NFData)

data CompletionRequest = CompletionRequest
  { completionRequestId :: !RequestId
  , completionConversation :: !ConversationId
  , completionOwnerText :: !Text
  , completionHistory :: ![CompletionMessage]
  , completionRegistryJSON :: !ByteString
  } deriving (Eq, Show, Generic, NFData)

data CompletionReply
  = ReplyText !ReplySemantic !Text
  | ReplyCommand !ReplySemantic !Text !(Maybe ProposedCommand)
  | ReplyQuery !ReplySemantic !Text !(Maybe ProposedQuery)
  deriving (Eq, Show, Generic, NFData)

data ProviderError
  = ProviderUnavailable !Text
  | ProviderTimeout
  | ProviderTransport !Text
  | ProviderMalformed !Text
  | ProviderLimitExceeded
    -- | [ELLIE-AUTH] the provider refused the sign-in (expired / missing).
  | ProviderAuth !Text
    -- | [ELLIE-CLASS] a NAMED turn failure (usage limit, model, busy, network): the
    -- text is the whole on-screen line, diag numbers included. Not "transport".
    -- [ELLIE-LOOK] the class rides along for the status light ('ellieTurnFaultLight').
  | ProviderFailed !EllieFailClass !Text
  deriving (Eq, Show, Generic, NFData)

-- | [ELLIE-LOOK] Which named failure a turn hit: the bridge's classes (bug 1,
-- CliOAuth 'bridgeError'). Only the status light reads it; the line is the Text.
data EllieFailClass
  = EllieFailQuota
  | EllieFailModel
  | EllieFailBusy
  | EllieFailNetwork
  | EllieFailKey      -- ^ the user's own API key was refused: no sign-in helps
  deriving (Eq, Show, Enum, Bounded, Generic, NFData)

-- | A provider has exactly one effect: produce completion data. It receives no
-- registry runner, GUI state, environment, socket, or executable callback.
--
-- It takes an 'OutboundRequest' only, so nothing reaches a provider unsealed.
newtype CompletionProvider = CompletionProvider
  { complete :: OutboundRequest -> IO (Either ProviderError CompletionReply)
  }

-- | A request that went through 'Viewer.Ellie.Outbound.sealOutbound', the only caller of
-- 'unsafeSealOutbound' (ellie-privacy-selftest reads the source for a second one). The
-- constructor stays in this module.
newtype OutboundRequest = OutboundRequest CompletionRequest
  deriving (Eq, Show, Generic, NFData)

outboundRequest :: OutboundRequest -> CompletionRequest
outboundRequest (OutboundRequest request) = request

unsafeSealOutbound :: CompletionRequest -> OutboundRequest
unsafeSealOutbound = OutboundRequest

data EllieIngress = EllieIngress
  { ingressGeneration :: !Int
  , ingressRequestId :: !RequestId
  , ingressReply :: !(Either ProviderError CompletionReply)
  } deriving (Eq, Show, Generic, NFData)

data EllieSpeaker = OwnerSpeaker | EllieSpeaker
  deriving (Eq, Show, Generic, NFData)

data EllieLine = EllieLine
  { ellieLineSpeaker :: !EllieSpeaker
  , ellieLineSemantic :: !ReplySemantic
  , ellieLineText :: !Text
    -- | the line may repeat text other residents wrote (item, landmark or parcel data):
    -- a teleport asked for while such a line is in the request needs a click
  , ellieLineForeign :: !Bool
  } deriving (Eq, Show, Generic, NFData)

-- | Truthful, finite panel status.  The UI renders this state instead of
-- accepting unrelated free-form labels from startup, transport, and command
-- paths.
data EllieProviderStatus
  = EllieProviderNotConfigured
  | EllieProviderStarting
  | EllieProviderReady
  | EllieProviderWorking
  | EllieProviderAnswering
  | EllieProviderUnavailable
  | EllieConfirmationRequired
  | EllieCommandFailed
  | EllieTurnFailed
  deriving (Eq, Ord, Show, Generic, NFData)

ellieProviderStatusLabel :: EllieProviderStatus -> Text
ellieProviderStatusLabel status = case status of
  EllieProviderNotConfigured -> "Provider: not configured"
  EllieProviderStarting -> "Provider: starting"
  EllieProviderReady -> "Provider: ready"
  EllieProviderWorking -> "Provider: working"
  EllieProviderAnswering -> "Provider: answering from viewer state"
  EllieProviderUnavailable -> "Provider: unavailable"
  EllieConfirmationRequired -> "Confirmation required"
  EllieCommandFailed -> "Command failed"
  EllieTurnFailed -> "The last question got no answer"

-- | One switchable provider, as the panel, the Esc-menu Ellie tab, the chat
-- command and the login tile all render it.
--
-- Sign-in is detected from the presence of the provider's own credential file
-- inside its private auth home. The viewer never opens that file: whether it
-- exists is the entire signal.
data EllieProviderEntry = EllieProviderEntry
  { epeName :: !Text             -- ^ config key, e.g. @anthropic@
  , epeLabel :: !Text            -- ^ display name, e.g. @Anthropic (Claude)@
  , epeCliName :: !Text          -- ^ CLI the provider drives, e.g. @claude@
  , epeSetupScript :: !FilePath  -- ^ browser sign-in script beside the viewer
  , epeMissing :: ![Text]        -- ^ the programs it needs that this PC does not have, by name
  , epeSignedIn :: !Bool         -- ^ the provider's credential file exists
  , epeAuth :: !EllieAuthState   -- ^ [ELLIE-AUTH] what a probe / real call observed
  } deriving (Eq, Show, Generic, NFData)

-- | Every program the provider needs is on this PC.
epeRuntimeReady :: EllieProviderEntry -> Bool
epeRuntimeReady = null . epeMissing
{-# INLINE epeRuntimeReady #-}

-- | "needs Node.js and OpenAI's program": which one is missing, never just "not installed".
ellieNeeds :: EllieProviderEntry -> Text
ellieNeeds entry = "needs " <> T.intercalate " and " (epeMissing entry)
{-# INLINE ellieNeeds #-}

-- | [ELLIE-AUTH] What was actually observed about a sign-in. A credential file
-- existing is NOT a sign-in: only a probe or a real call can say Verified.
data EllieAuthState
  = EllieAuthUnknown       -- ^ no probe round has answered for it yet ([r7] a CLI provider
                           --   WITHOUT a probe now gets Unverifiable from a finished round)
  | EllieAuthVerified      -- ^ probe said logged in (a turn's success only lifts a turn's Rejected)
  | EllieAuthRejected      -- ^ probe said logged out, or a real turn got "auth" ([K] 'ellieTurnAuthOverlay')
  | EllieAuthUnverifiable  -- ^ the probe could not answer (old CLI, no node, timeout, or
                           --   [r7] the provider's bridge has no probe: Codex)
  | EllieAuthClosed !EllieClosedWhy -- ^ [ELLIE-CLOSED] this way in is closed here: never usable,
                           --   whatever credential files exist ('Config.providerKindClosed')
  deriving (Eq, Show, Generic, NFData)

-- | [ELLIE-CLOSED] Why a provider's row is grey.
data EllieClosedWhy
  = EllieClosedEnded       -- ^ the company itself ended the sign-in (Google, June 18, 2026)
  | EllieClosedNotYet      -- ^ we do not offer it yet (Anthropic)
  deriving (Eq, Show, Generic, NFData)

-- | Truthful one-line status. Never claims a sign-in it did not observe, and
-- never describes a provider that has no browser sign-in as "not set up".
ellieProviderEntryStatusLine :: EllieProviderEntry -> Text
ellieProviderEntryStatusLine entry
  | Just why <- ellieEntryClosedWhy entry = ellieClosedLine why
  | not (epeRuntimeReady entry) = epeLabel entry <> ": " <> ellieNeeds entry <> " - press Install"
  | null (epeSetupScript entry) =
      epeLabel entry <> ": API key from OPENGIRL_ELLIE_PROVIDER_TOKEN"
  | not (epeSignedIn entry) = epeLabel entry <> ": not set up"
  | otherwise = case epeAuth entry of
      EllieAuthVerified -> epeLabel entry <> ": signed in"
      EllieAuthRejected -> epeLabel entry <> ": sign-in expired - press Sign in"
      _ -> epeLabel entry <> ": sign-in found, not checked yet"

-- | [ELLIE-AUTH K] What @/ellie providers@ prints, one line per roster entry (active
-- marked "* "): the word @/ellie use@ takes, then the name it stands for, "codex (ChatGPT)".
-- The roster menu holds entries built from the RAW probe cache, so the
-- command used to print "signed in" while the panel's header and selector (which read
-- 'ellieTurnAuthOverlay') said the sign-in was refused. It now applies the same overlay.
-- Pure; the caller (the chat command) is PIN_RENDER. QC ellieProvidersListing_overlay.
ellieProvidersListing :: [(Text, EllieAuthState, a)] -> Text -> [EllieProviderEntry] -> [Text]
ellieProvidersListing probes active entries =
  [ (if epeName e == active then "* " else "  ") <> epeName e <> " (" <> epeLabel e <> ") \x2014 "
      <> withoutLabel e (ellieProviderEntryStatusLine e)
  | e <- map (withAuthProbe probes) entries ]
  where
    withoutLabel e line = fromMaybe line (T.stripPrefix (epeLabel e <> ": ") line)
{-# INLINE ellieProvidersListing #-}

-- | [ELLIE-AUTH r3] The panel header (Ellie and Ellie Controls), with its colour.
-- "Provider: ready" used to mean only "the bridge was built", so it sat green above
-- a red "sign-in expired" row (BoxName smoke 2026-12-05, bad1_2). While the bridge is up
-- (EllieProviderReady), the ACTIVE provider's observed sign-in now decides it:
-- missing credentials or a rejected sign-in = "sign-in needed"; no probe answer yet =
-- "checking sign-in"; a probe that cannot answer = "ready (sign-in not verified)";
-- verified, or a provider without a browser sign-in = "ready". [r7] "checking sign-in"
-- is only ever the time before a round's answer: a finished round leaves no
-- browser-sign-in provider at 'EllieAuthUnknown' (Config.providerAuthWithoutProbe;
-- QC ellieHeader_noProbeRound). @Nothing@ = no roster
-- entry for the active provider (e.g. an installed scripted provider): the plain label.
-- Every other status keeps its own label. NEVER "Provider: ready" over a rejected sign-in.
ellieHeaderStatus :: EllieProviderStatus -> Maybe EllieProviderEntry -> (Text, (Float, Float, Float))
ellieHeaderStatus EllieProviderReady (Just entry)
  | ellieEntryClosed entry = closed
  | null (epeSetupScript entry) = ("Provider: ready", headerOk)
  | not (epeSignedIn entry) = ("Provider: sign-in needed", headerBad)
  | otherwise = case epeAuth entry of
      EllieAuthRejected -> ("Provider: sign-in needed", headerBad)
      EllieAuthVerified -> ("Provider: ready", headerOk)
      EllieAuthUnknown -> ("Provider: checking sign-in", headerWarn)
      EllieAuthUnverifiable -> ("Provider: ready (sign-in not checked yet)", headerWarn)
      EllieAuthClosed{} -> closed
  where
    closed = (ellieProviderStatusLabel EllieProviderUnavailable, headerBad)
ellieHeaderStatus status _ = (ellieProviderStatusLabel status, statusColour)
  where
    -- [ELLIE-AUTH r5] a failure label is never drawn in "ready" green (BoxName row cmd on r4,
    -- shot cmd4_1: a green "Ellie turn failed" above the sign-in error).
    statusColour = case status of
      EllieProviderUnavailable -> headerBad
      EllieCommandFailed -> headerBad
      EllieTurnFailed -> headerBad
      _ -> headerOk

-- | [ELLIE-AUTH r5] Which roster entry the header reads: the one the active choice
-- names, with the probe cache overlaid. The offline scripted seam
-- (OPENGIRL_ELLIE_SCRIPTED_PROVIDER=1, passed in as @scriptedSeam@ from
-- 'ellieScriptedSeam') and an active name the roster does not list give @Nothing@
-- (the plain label).
-- Deliberately NOT keyed on 'ellieProviderOverride': every real provider is installed
-- there too (Providers.buildActiveEllieProvider), so r3's "override present = scripted"
-- test hid every real provider and drew "Provider: ready" over a rejected sign-in
-- (BoxName row cmd on r4 273dda350, shot cmd1_2, 2026-12-06).
ellieHeaderActiveEntry
  :: Bool -> [(Text, EllieAuthState, a)] -> Text -> [EllieProviderEntry] -> Maybe EllieProviderEntry
ellieHeaderActiveEntry scriptedSeam probes active entries
  | scriptedSeam = Nothing
  | otherwise = case [entry | entry <- entries, epeName entry == active] of
      (entry : _) -> Just (withAuthProbe probes entry)
      [] -> Nothing

-- | [ELLIE-AUTH] Overlay the probe cache's answer for this entry, if it has one.
-- (Moved here from Viewer.Ellie.Providers in r5 so the header's selection is pure and
-- QC-checked; Providers re-exports it unchanged.)
withAuthProbe :: [(Text, EllieAuthState, a)] -> EllieProviderEntry -> EllieProviderEntry
withAuthProbe probes entry
  | ellieEntryClosed entry = entry   -- [ELLIE-CLOSED] no probe or turn reopens it
  | otherwise = case [s | (n, s, _) <- probes, n == epeName entry] of
    (s : _) -> entry { epeAuth = s }
    [] -> entry

-- | [ELLIE-AUTH K] A real turn's "auth" outranks the probe. `claude auth status` is
-- local, so it can still say logged in while the API refuses the sign-in; until the
-- owner presses Refresh or a turn on that provider succeeds, the provider reads
-- Rejected. Put in front of the probe cache, so 'withAuthProbe' (first match wins)
-- and 'ellieHeaderActiveEntry' see it. Stamp 0: the probe cadence reads the raw
-- cache, never this list.
ellieTurnAuthOverlay :: [Text] -> [(Text, EllieAuthState, Word64)] -> [(Text, EllieAuthState, Word64)]
ellieTurnAuthOverlay rejected probes = [(n, EllieAuthRejected, 0) | n <- rejected] ++ probes
{-# INLINE ellieTurnAuthOverlay #-}

-- | [ELLIE-LOOK] The Ellie panel's status light (bug 3, mockup r2 approved by Envy
-- 2026-12-07). Five lights; each has its own colour ('ellieLightColour', QC'd distinct).
data EllieLight
  = EllieLightReady
  | EllieLightThinking
  | EllieLightBusy      -- ^ usage limit or a busy provider: try again soon
  | EllieLightSignIn
  | EllieLightOffline   -- ^ cannot reach / unavailable / model / any other failure
  deriving (Eq, Show, Enum, Bounded, Generic, NFData)

ellieLightColour :: EllieLight -> (Float, Float, Float)
ellieLightColour light = case light of
  EllieLightReady -> (0.37, 0.83, 0.55)
  EllieLightThinking -> (0.78, 0.58, 0.92)   -- Ellie's lilac
  EllieLightBusy -> (0.91, 0.71, 0.30)
  EllieLightSignIn -> (0.88, 0.44, 0.48)
  EllieLightOffline -> (0.54, 0.54, 0.59)
{-# INLINE ellieLightColour #-}

-- | [ELLIE-LOOK] The light and its words after a failed turn. Bug 1's classes decide it:
-- a usage limit or a busy provider is amber (try again), a sign-in is red, the rest grey.
ellieTurnFaultLight :: ProviderError -> (EllieLight, Text)
ellieTurnFaultLight err = case err of
  ProviderAuth _ -> (EllieLightSignIn, "Sign-in needed")
  ProviderFailed EllieFailQuota _ -> (EllieLightBusy, "Usage limit reached - try later")
  ProviderFailed EllieFailBusy _ -> (EllieLightBusy, "Busy - try again in a minute")
  ProviderLimitExceeded -> (EllieLightOffline, "The answer was too long")
  ProviderFailed EllieFailModel _ -> (EllieLightOffline, "Model not available")
  ProviderFailed EllieFailKey _ -> (EllieLightSignIn, "API key refused")
  ProviderFailed EllieFailNetwork _ -> (EllieLightOffline, "Can't reach the provider")
  ProviderTimeout -> (EllieLightOffline, "No answer in time")
  ProviderUnavailable _ -> (EllieLightOffline, "Can't answer right now")
  ProviderTransport _ -> (EllieLightOffline, "No answer - ask me again")
  ProviderMalformed _ -> (EllieLightOffline, "No answer - ask me again")
{-# INLINE ellieTurnFaultLight #-}

-- | The provider a typed name means: the word in the list, in any letters, or the name it stands
-- for ("ChatGPT"). Anything else stays as typed.
ellieTypedProvider :: [EllieProviderEntry] -> Text -> Text
ellieTypedProvider entries typed =
  case [ epeName e | said <- [epeName, epeLabel], e <- entries, T.toCaseFold (said e) == T.toCaseFold typed ] of
    _ | typed `elem` map epeName entries -> typed
    name : _ -> name
    [] -> typed

-- | What @/ellie help@ prints, and any @/ellie@ command that is not known.
ellieChatHelp :: [Text]
ellieChatHelp =
  [ "/ellie opens Ellie's window. Ask her there, in your own words."
  , "/ellie providers shows who can answer her. /ellie use codex picks one of them."
  , "/ellie signin codex signs you in. /ellie signout takes your sign-in off this PC."
  , "/ellie off closes her windows."
  ]

-- | What @/ellie off@ says after it closed her windows. True = a question is still out: she
-- finishes that one, look-ups included.
ellieOffLine :: Bool -> Text
ellieOffLine asking = "Ellie's window is closed. "
  <> (if asking then "She finishes your last question, then she" else "She")
  <> " sends nothing until you ask her something. /ellie signout takes your sign-in off this PC as well."

-- | What she says when a question gets no answer: what happened and what to do, in plain
-- words. The line joins the chat, and the chat goes to the company with the next question, so
-- the technical reason stays out of it ('ellieProviderErrorDetail' puts that in the log).
ellieProviderErrorLine :: ProviderError -> Text
ellieProviderErrorLine err = case err of
  ProviderUnavailable reason -> reason
  ProviderAuth reason -> reason
  ProviderFailed _ reason -> reason
  ProviderTimeout -> "No answer came in time, so I stopped waiting. Please ask me again."
  ProviderLimitExceeded -> "The answer was too long for me to read. Please ask for a little less at a time."
  ProviderTransport _ -> "I couldn't get an answer just now. Please ask me again in a minute."
  ProviderMalformed _ -> "I got an answer I couldn't read, so I did nothing with it. Please ask me again."
{-# INLINE ellieProviderErrorLine #-}

-- | The technical reason, for the log.
ellieProviderErrorDetail :: ProviderError -> Text
ellieProviderErrorDetail err = case err of
  ProviderUnavailable reason -> "unavailable: " <> reason
  ProviderAuth reason -> "sign-in: " <> reason
  ProviderFailed _ reason -> "failed: " <> reason
  ProviderTimeout -> "timeout"
  ProviderLimitExceeded -> "answer over the size limit"
  ProviderTransport reason -> "transport: " <> reason
  ProviderMalformed reason -> "unreadable answer: " <> reason
{-# INLINE ellieProviderErrorDetail #-}

-- | [ELLIE-CLOSED] (2026-12-21) This way in is closed ('EllieClosedWhy'), so the row is grey, has no
-- button, is never offered, and no request is ever sent through it.
ellieEntryClosed :: EllieProviderEntry -> Bool
ellieEntryClosed entry = maybe False (const True) (ellieEntryClosedWhy entry)
{-# INLINE ellieEntryClosed #-}

ellieEntryClosedWhy :: EllieProviderEntry -> Maybe EllieClosedWhy
ellieEntryClosedWhy entry = case epeAuth entry of
  EllieAuthClosed why -> Just why
  _ -> Nothing
{-# INLINE ellieEntryClosedWhy #-}

-- | [ELLIE-CLOSED] The full sentence: the row's status line, the refusal, the offer.
ellieClosedLine :: EllieClosedWhy -> Text
ellieClosedLine why = case why of
  EllieClosedEnded -> ellieGoogleEndedLine
  EllieClosedNotYet ->
    "Claude is not available in OpenGirl yet. Nothing is wrong with your Claude account."
{-# INLINE ellieClosedLine #-}

-- | The short form, after the provider's label: "Google ended this sign-in".
ellieClosedTag :: EllieClosedWhy -> Text
ellieClosedTag why = case why of
  EllieClosedEnded -> " ended this sign-in"
  EllieClosedNotYet -> " is not available yet"
{-# INLINE ellieClosedTag #-}

-- | [ELLIE-CLOSED] Why Google is grey, in one honest sentence. Google's own page, read
-- 2026-12-21: "you can no longer use the Login with Google option to access the IDE
-- extensions or Gemini CLI" (from June 18, 2026; free, AI Pro and AI Ultra accounts):
-- https://developers.google.com/gemini-code-assist/docs/deprecations/code-assist-individuals
ellieGoogleEndedLine :: Text
ellieGoogleEndedLine =
  "Google ended this sign-in for personal accounts on June 18, 2026, so it no longer works here."

-- | [ELLIE-LOOK] A browser-sign-in provider whose credentials are missing or whose
-- sign-in was refused (probe or a real turn). Same rule as 'ellieHeaderStatus'.
ellieEntryNeedsSignIn :: EllieProviderEntry -> Bool
ellieEntryNeedsSignIn entry =
  not (ellieEntryClosed entry)
    && not (null (epeSetupScript entry))
    && (not (epeSignedIn entry) || epeAuth entry == EllieAuthRejected)
{-# INLINE ellieEntryNeedsSignIn #-}

-- | [ELLIE-LOOK] A provider Ellie can talk through right now: installed, and not
-- needing a sign-in. Unverified credentials count (only a refusal does not).
ellieEntryUsable :: EllieProviderEntry -> Bool
ellieEntryUsable entry =
  epeRuntimeReady entry && not (ellieEntryNeedsSignIn entry) && not (ellieEntryClosed entry)
{-# INLINE ellieEntryUsable #-}

-- | [ELLIE-LOOK] design A (mockup r2, approved 2026-12-07): a provider row's short status
-- word and its colour, drawn beside the provider's name (the name is no longer repeated in
-- the line). Red = it cannot talk until something is done (not installed, not signed in, a
-- refused sign-in or key); green = a sign-in was observed; amber = nothing has confirmed it
-- yet. A provider without a browser sign-in reads "API key": its old line named the
-- environment variable (OPENGIRL_ELLIE_PROVIDER_TOKEN), which design A drops. The full line
-- ('ellieProviderEntryStatusLine') stays for @/ellie providers@. The colours are the status
-- light's own. QC ellieProviderRow_rules.
ellieProviderRowStatus :: EllieProviderEntry -> (Text, (Float, Float, Float))
ellieProviderRowStatus entry
  | ellieEntryClosed entry = closed
  | not (epeRuntimeReady entry) = (ellieNeeds entry, bad)
  | null (epeSetupScript entry) =
      if epeAuth entry == EllieAuthRejected then ("API key refused", bad) else ("API key", warn)
  | not (epeSignedIn entry) = ("not signed in", bad)
  | otherwise = case epeAuth entry of
      EllieAuthVerified -> ("signed in", ok)
      EllieAuthRejected -> ("sign-in expired", bad)
      EllieAuthUnknown -> ("checking...", warn)
      EllieAuthUnverifiable -> ("sign-in found", warn)
      EllieAuthClosed{} -> closed
  where
    closed = ( epeLabel entry <> maybe "" ellieClosedTag (ellieEntryClosedWhy entry)
             , ellieLightColour EllieLightOffline )
    ok = ellieLightColour EllieLightReady
    bad = ellieLightColour EllieLightSignIn
    warn = ellieLightColour EllieLightBusy
{-# INLINE ellieProviderRowStatus #-}

-- | [ELLIE-LOOK] design A: the ONE right-aligned button a provider row carries.
data EllieRowButton = EllieRowNoButton | EllieRowUse | EllieRowSignIn | EllieRowInstall
  deriving (Eq, Show)

-- | Install when a program is missing (the sign-in window offers to install it, so this
-- comes first), Sign in when the provider needs one (same rule as the light and the offer), else Use
-- when it is not the active provider, else nothing (mockup r2 A3 / A4).
ellieProviderRowButton :: Text -> EllieProviderEntry -> EllieRowButton
ellieProviderRowButton active entry
  | ellieEntryClosed entry = EllieRowNoButton
  | not (epeRuntimeReady entry), not (null (epeSetupScript entry)) = EllieRowInstall
  | ellieEntryNeedsSignIn entry = EllieRowSignIn
  | epeName entry /= active = EllieRowUse
  | otherwise = EllieRowNoButton
{-# INLINE ellieProviderRowButton #-}

-- | [ELLIE-LOOK] The status light and its words. Inputs: the provider status, the ACTIVE
-- roster entry with the probe + turn overlay ('ellieHeaderActiveEntry'), and the last
-- failed turn ('ellieTurnFault'). NEVER Ready over a sign-in the active provider lacks
-- (QC ellieLight_neverReadyOverSignIn), the rule the header learned in r3 / K.
-- [r4] The active entry's own reason (not installed / not signed in) outranks
-- 'EllieProviderUnavailable': a not-signed-in CLI provider can never be built
-- ('mkCliOAuthCompletionProvider' refuses it), so mockup A3 / A4 ALWAYS arrive with
-- that status. Checked after it, the light read a grey "Provider unavailable" in exactly
-- the states the red "not signed in" light was drawn for (read 2026-12-07, before the
-- BoxName leg; QC ellieLight_rules "Unavailable + missing sign-in").
ellieStatusLight :: EllieProviderStatus -> Maybe EllieProviderEntry -> Maybe (EllieLight, Text)
                 -> (EllieLight, Text)
ellieStatusLight status entry fault = case status of
  EllieProviderWorking -> thinking
  EllieProviderAnswering -> thinking
  EllieProviderStarting -> (EllieLightThinking, "Starting...")
  _ | Just e <- entry, Just why <- ellieEntryClosedWhy e ->
        (EllieLightOffline, epeLabel e <> ellieClosedTag why)
    | Just e <- entry, not (epeRuntimeReady e) ->
        (EllieLightOffline, epeLabel e <> " " <> ellieNeeds e)
    | Just e <- entry, ellieEntryNeedsSignIn e -> (EllieLightSignIn, epeLabel e <> " not signed in")
  EllieProviderNotConfigured -> (EllieLightOffline, "No provider set up")
  EllieProviderUnavailable -> (EllieLightOffline, "Can't answer right now")
  EllieTurnFailed -> maybe (EllieLightOffline, "No answer - ask me again") id fault
  EllieConfirmationRequired -> (EllieLightReady, "Waiting for your OK")
  _ -> case entry of
    Just e
      | not (null (epeSetupScript e)) && epeAuth e == EllieAuthUnknown ->
          (EllieLightThinking, "Checking sign-in...")
      | otherwise -> (EllieLightReady, "Ready \x00B7 " <> epeLabel e)
    Nothing -> (EllieLightReady, "Ready")
  where
    thinking = (EllieLightThinking, "Thinking...")
{-# INLINE ellieStatusLight #-}

-- | [ELLIE-LOOK] What the panel offers when the active provider cannot talk.
data EllieOffer
  = EllieOfferNone
    -- ^ the active provider can talk (or the roster does not list it): no offer
  | EllieOfferSwitch !Int !EllieProviderEntry !Int !EllieProviderEntry
    -- ^ active (slot, entry) cannot talk; the first other usable (slot, entry). Mockup A3.
  | EllieOfferNoneUsable
    -- ^ nothing can talk: the one dimmed state. Mockup A4.
  deriving (Eq, Show)

-- | [ELLIE-LOOK] Slots are positions in the list given, so pass the same list the
-- provider selector numbers its Use / Sign in buttons by (QC ellieOffer_*).
ellieSignInOffer :: Text -> [EllieProviderEntry] -> EllieOffer
ellieSignInOffer active entries =
  case [ ie | ie@(_, e) <- indexed, epeName e == active ] of
    [] -> EllieOfferNone
    ((ia, a) : _)
      | ellieEntryUsable a -> EllieOfferNone
      | otherwise ->
          case [ ie | ie@(_, e) <- indexed, epeName e /= active, ellieEntryUsable e ] of
            ((ib, b) : _) -> EllieOfferSwitch ia a ib b
            [] -> EllieOfferNoneUsable
  where
    indexed = zip [0 ..] entries
{-# INLINE ellieSignInOffer #-}

-- | [ELLIE-LOOK] Ellie's line for a switch offer (mockup A3). Plain words (Envy 12-08): a
-- provider that signs in is offered as "ChatGPT, which is signed in"; a key provider (no sign-in
-- script) as "your OpenAI API key" -- not its label with "(signed in)" pasted on. The active
-- one is never a key provider: a key provider never needs a sign-in, so it is always usable
-- and 'ellieSignInOffer' makes no offer for it.
ellieOfferLine :: EllieProviderEntry -> EllieProviderEntry -> Text
ellieOfferLine active other
  | Just why <- ellieEntryClosedWhy active = ellieClosedLine why <> " Use " <> useOther <> "."
  | not (epeRuntimeReady active) =
      epeLabel active <> " " <> ellieNeeds active <> " on this PC first. Press Install, or use " <> useOther <> "."
  | otherwise =
      epeLabel active <> " isn't signed in. Sign in, or use " <> useOther <> "."
  where
    useOther
      | null (epeSetupScript other) =     -- a server of the user's own goes by its plain name
          maybe (epeLabel other) (\who -> "your " <> who <> " API key") (T.stripSuffix " (API key)" (epeLabel other))
      | otherwise = epeLabel other <> ", which is signed in"
{-# INLINE ellieOfferLine #-}

-- | [ELLIE-LOOK] Ellie's line when nothing can talk (mockup A4) and only the sign-in is missing.
ellieNothingSignedInLine :: Text
ellieNothingSignedInLine =
  "I need a sign-in before I can talk. Press Sign in, it opens your browser."

-- | The same, when a program has to be installed first.
ellieNothingInstalledLine :: EllieProviderEntry -> Text
ellieNothingInstalledLine entry =
  "I need " <> T.intercalate " and " (epeMissing entry) <> " on this PC before I can talk. Press Install next to "
    <> epeLabel entry <> ": a window opens, says what it would install, from whom and how big it is, asks you first, and then signs you in."

-- | [ELLIE-DEFAULT] The same, for the provider that is picked. A closed one has no Sign in button,
-- so she says why it stopped, and which button to press instead. A provider that lacks only the
-- sign-in is the short way; when none is left, she says what has to be installed, for the picked
-- provider if it is one of them. A closed provider's programs do not count.
ellieNothingUsableLine :: Text -> [EllieProviderEntry] -> Text
ellieNothingUsableLine active entries =
  case [why | entry <- entries, epeName entry == active, Just why <- [ellieEntryClosedWhy entry]] of
    why : _ -> ellieClosedLine why <> case open of
      entry : _
        | not (epeRuntimeReady entry) -> " " <> ellieNothingInstalledLine entry
        | ellieEntryNeedsSignIn entry ->
            " Press Sign in next to " <> epeLabel entry <> ", it opens your browser."
        | otherwise -> " Press Use next to " <> epeLabel entry <> "."
      [] -> " Nothing else in the list works yet, so I can't talk for now."
    [] -> case open of
      entry : _ | not (epeRuntimeReady entry) -> ellieNothingInstalledLine entry
      _ -> ellieNothingSignedInLine
  where
    open = sortOn (\entry -> (not (epeRuntimeReady entry), epeName entry /= active))
      (filter (not . ellieEntryClosed) entries)
{-# INLINE ellieNothingUsableLine #-}

-- | What she says when she could not answer and now can: after a sign-in, an install or a switch;
-- the other one after Refresh on a sign-in the company had refused (nobody has checked the new one).
ellieReadyLine, ellieTryAgainLine :: Text
ellieReadyLine = "I'm ready now. What would you like to do?"
ellieTryAgainLine = "Let's try again. What would you like to do?"

-- | She has not answered anything yet: the "try asking me" buttons stay that long.
ellieNothingAnswered :: [EllieLine] -> Bool
ellieNothingAnswered chat = and
  [ ellieLineSemantic l == ActionFailed || ellieLineText l `elem` [ellieReadyLine, ellieTryAgainLine]
  | l <- chat, ellieLineSpeaker l == EllieSpeaker ]

-- | Two lines that carry a detail in brackets ("ui.dance"). The chat keeps it, so with the next
-- question the model reads what went wrong; the screen leaves it out ('ellieWithoutDetail').
ellieCannotLine, ellieMixedUpLine :: Text
ellieCannotLine = "I can't do that in the viewer."
ellieMixedUpLine = "Sorry, I mixed something up there. Please ask me again."

ellieWithoutDetail :: Text -> Text
ellieWithoutDetail text =
  case [ plain | plain <- [ellieCannotLine, ellieMixedUpLine], (plain <> " (") `T.isPrefixOf` text ] of
    plain : _ -> plain
    [] -> text

-- | The line at her box: nothing while her offer says it (True), and nothing the chat has already.
ellieResultLine :: Bool -> [EllieLine] -> Text -> Text
ellieResultLine offering chat result
  | offering || or [ ellieLineText l == result | l <- chat, ellieLineSpeaker l == EllieSpeaker ] = ""
  | otherwise = result

-- | A question typed while she still works on the last one stays in her box.
ellieBusyLine :: Text
ellieBusyLine = "I'm still on your last question. Yours is in the box: press Enter again once I've answered."

-- | [ELLIE-LOOK] Her first line, drawn while the transcript is empty (not stored in it).
-- No string gap ("...\ <newline> \..."): the library compiles with -cpp, which splices the
-- backslash-newline and breaks the literal (BoxName build d4125bda, Types.hs:418 GHC-21231).
ellieGreeting :: Text
ellieGreeting =
  "Hi! I'm Ellie. I can find things in your inventory, take you places, and tell you "
    <> "who's around. What would you like to do?"

-- | [ELLIE-LOOK] The "try asking me" buttons, in order; slot i = WidgetIds.ellieTryAskBase + i.
-- A press sends the text exactly as if typed, through the ACTIVE provider (never a silent switch).
ellieTryAsking :: [Text]
ellieTryAsking = ["Take me home", "Find my jeans", "Who's nearby?", "What can you do?"]

headerOk, headerWarn, headerBad :: (Float, Float, Float)
headerOk = (0.34, 0.78, 0.66)     -- the header's long-standing green
headerWarn = (0.82, 0.72, 0.48)   -- the provider rows' "not verified" amber
headerBad = (0.86, 0.52, 0.56)    -- the provider rows' "expired" red

-- | Memory-only conversation state. Panel open/dock persistence stays in the
-- M36 manifest; no chat text is written to disk.
data EllieState = EllieState
  { ellieInput :: !(IORef Text)
  , ellieLines :: !(IORef (Seq EllieLine))
  , elliePending :: !(IORef (Maybe ProposedCommand))
  , ellieStatus :: !(IORef EllieProviderStatus)
  , ellieResult :: !(IORef Text)
  , ellieScrollBottom :: !(IORef Bool)
  , ellieGeneration :: !(IORef Int)
  , ellieNextRequest :: !(IORef Int)
  , ellieInFlight :: !(IORef Bool)
  , ellieTurnQueryCount :: !(IORef Int)
  , ellieTurnQueryResults :: !(IORef [CompletionMessage])
  , ellieTeleportAckCursor :: !(IORef Int)
  , ellieCalls :: !(IORef Int)
  , ellieNetworkAttempts :: !(IORef Int)
  , ellieRegistrySnapshot :: !(IORef ByteString)
  , ellieProviderOverride :: !(IORef (Maybe CompletionProvider))
  , ellieProviderInitError :: !(IORef (Maybe ProviderError))
    -- the installed provider comes from the built-in list, not from the file. PIN_RENDER.
  , ellieFromBuiltIn :: !(IORef Bool)
  , ellieProviderMenu :: !(IORef [EllieProviderEntry])
  , ellieActiveProvider :: !(IORef Text)
  , ellieProviderNotice :: !(IORef Text)
  , ellieIngressQueue :: !(TBQueue EllieIngress)
    -- [ELLIE-AUTH] probe cache: (provider name, state, monotonic ns at probe).
    -- Written only by the probe thread, as a fully forced list.
  , ellieAuthProbes :: !(IORef [(Text, EllieAuthState, Word64)])
    -- [ELLIE-AUTH] held while a probe runs (tryTakeMVar = at most one in flight).
  , ellieAuthProbeLock :: !(MVar ())
    -- [ELLIE-AUTH] monotonic ns of the last frame the Ellie window drew; a gap
    -- over 1 s means the window has just opened.
  , ellieAuthPanelSeenNs :: !(IORef Word64)
    -- [ELLIE-AUTH K] providers whose last real turn came back "auth" (Types.hs
    -- 'ellieTurnAuthOverlay'). PIN_RENDER: written and read on the render thread only
    -- (the ingress drain, the Refresh button, the panels), never by the probe thread.
  , ellieTurnAuthRejected :: !(IORef [Text])
    -- [ELLIE-LOOK] the last failed turn's light + words ('ellieTurnFaultLight'); a turn
    -- that answers clears it. PIN_RENDER: the ingress drain and the panel, render thread only.
  , ellieTurnFault :: !(IORef (Maybe (EllieLight, Text)))
    -- [ELLIE-LOOK] the Providers button's fold. PIN_RENDER: the panel and its click, render thread.
  , ellieProvidersOpen :: !(IORef Bool)
    -- [ELLIE-AUTH r7] OPENGIRL_ELLIE_SCRIPTED_PROVIDER=1, read ONCE when this state is
    -- made (r5 / r6 looked the variable up on every frame a panel drew its header).
    -- Only the header reads this copy; choosing a provider (Viewer.Ellie, at startup
    -- and on a submission with none installed) still asks the environment itself.
  , ellieScriptedSeam :: !Bool
    -- [TPV-2e] the LOCAL avatar handle table ('AvatarHandles'): written by the query
    -- boundary in Viewer.Ellie, read by the panel. Memory only, never sent to a provider.
    -- PIN_RENDER: the ingress drain and the panel, render thread only.
  , ellieAvatarHandles :: !(IORef AvatarHandles)
    -- Text other residents wrote is in the request in flight. PIN_RENDER, as below.
  , ellieTurnForeign :: !(IORef Bool)
    -- The names the owner typed in this turn, by handle number, so an argument Ellie
    -- sends back reads as typed. PIN_RENDER.
  , ellieTurnTyped :: !(IORef [(Int, Text)])
    -- Rows left out of this turn's lookups ('Viewer.Ellie.Outbound'). PIN_RENDER.
  , ellieTurnLeftOut :: !(IORef Int)
    -- Inventory folders not read yet when this turn looked into the inventory. PIN_RENDER.
  , ellieTurnUnread :: !(IORef Int)
    -- Where the teleport in 'elliePending' really goes; "" = not a teleport. PIN_RENDER.
  , elliePendingPlace :: !(IORef Text)
    -- | the installed provider's notice (Nothing = the offline scripted provider)
  , ellieNoticeFor :: !(IORef (Maybe EllieNotice))
    -- | 'Viewer.Ellie.Notice.ellieNoticeKey's the user pressed OK on. PIN_RENDER writes it
    -- forced; the completion worker only reads it.
  , ellieNoticeOk :: !(IORef (Set.Set Text))
    -- | the question that waits for that OK
  , ellieHeld :: !(IORef (Maybe EllieHeld))
  }

-- | [TPV-2e] Second Life TPV policy 2.e: no feature may transmit an SL username (or
-- password) anywhere except to Linden Lab. So no avatar name and no avatar UUID leaves for
-- an AI provider: a query row that names an avatar goes out as a HANDLE ("you" for the
-- owner, "avatar N" for anyone else). This table is the local half: handle number ->
-- (avatar UUID, the name the viewer shows), so Ellie's reply reads with real names on
-- screen and an avatar-targeted action can resolve its handle here. A UUID keeps its
-- number for the whole session (numbers are never reused).
data AvatarHandles = AvatarHandles
  { ahNext   :: !Int
  , ahByUUID :: !(Map.Map Text Int)          -- ^ avatar UUID (lower-cased) -> handle number
  , ahByNum  :: !(Map.Map Int (Text, Text))  -- ^ handle number -> (avatar UUID, name on screen)
  }

emptyAvatarHandles :: AvatarHandles
emptyAvatarHandles = AvatarHandles 1 Map.empty Map.empty

-- | The handle number of an avatar (by UUID), giving it the next number on first sight.
-- The name on screen is refreshed (a name that resolves later replaces the UUID text).
avatarHandleFor :: Text -> Text -> AvatarHandles -> (Int, AvatarHandles)
avatarHandleFor uuid name ah = case Map.lookup key (ahByUUID ah) of
  Just n -> (n, ah { ahByNum = Map.insert n (uuid, name) (ahByNum ah) })
  Nothing ->
    let n = ahNext ah
    in ( n
       , AvatarHandles
           { ahNext = n + 1
           , ahByUUID = Map.insert key n (ahByUUID ah)
           , ahByNum = Map.insert n (uuid, name) (ahByNum ah)
           } )
  where
    key = T.toLower (T.strip uuid)

-- | What the provider sees for handle number @n@.
avatarHandleText :: Int -> Text
avatarHandleText n = "avatar " <> T.pack (show n)

avatarHandleCount :: AvatarHandles -> Int
avatarHandleCount = Map.size . ahByNum

-- | Handle 0 is the owner ("avatar 0"): numbers given out start at 1.
setSelfHandle :: Text -> Text -> AvatarHandles -> AvatarHandles
setSelfHandle uuid name ah = ah { ahByNum = Map.insert 0 (uuid, name) (ahByNum ah) }

-- | The table with the owner's own words for some handles, for the arguments of a command
-- or query: "find Zeph's gift" must search for "Zeph", not for the whole name.
withTypedNames :: [(Int, Text)] -> AvatarHandles -> AvatarHandles
withTypedNames typed ah = ah { ahByNum = foldr put (ahByNum ah) typed }
  where put (n, name) = Map.insertWith (\_ (uuid, _) -> (uuid, name)) n ("", name)

-- | Ellie's text as the owner SEES it: every "avatar N" (any case, a whole word) whose
-- number the table holds reads as that avatar's name. Screen only: the text Ellie keeps
-- (and resends as history) is the handle text.
displayWithAvatarNames :: AvatarHandles -> Text -> Text
displayWithAvatarNames ah txt
  | Map.null (ahByNum ah) || not ("avatar " `T.isInfixOf` T.toLower txt) = txt
  | otherwise = T.pack (go False (T.unpack txt))
  where
    go _ [] = []
    go afterWord s@(c : rest)
      | not afterWord
      , Just (n, after) <- handleAt s
      , Just (_, name) <- Map.lookup n (ahByNum ah)
      , not (T.null name) = T.unpack name ++ go True after
      | otherwise = c : go (isAlphaNum c) rest
    handleAt s =
      let (pre, post) = splitAt 7 s
          (digits, after) = span isDigit post
      in if map toLower pre == "avatar " && not (null digits) && length digits <= 9
              && not (startsAlnum after)
           then Just (read digits :: Int, after)
           else Nothing
    startsAlnum (x : _) = isAlphaNum x
    startsAlnum [] = False

newEllieState :: IO EllieState
newEllieState = do
  inputRef <- newIORef ""
  linesRef <- newIORef Seq.empty
  pendingRef <- newIORef Nothing
  statusRef <- newIORef EllieProviderNotConfigured
  resultRef <- newIORef ""
  scrollRef <- newIORef False
  generationRef <- newIORef 0
  requestRef <- newIORef 1
  inFlightRef <- newIORef False
  queryCountRef <- newIORef 0
  queryResultsRef <- newIORef []
  teleportAckCursorRef <- newIORef 0
  callsRef <- newIORef 0
  networkRef <- newIORef 0
  registryRef <- newIORef mempty
  providerRef <- newIORef Nothing
  providerErrorRef <- newIORef Nothing
  fromBuiltInRef <- newIORef False
  providerMenuRef <- newIORef []
  activeProviderRef <- newIORef ""
  providerNoticeRef <- newIORef ""
  queue <- newTBQueueIO 4
  authProbesRef <- newIORef []
  authProbeLock <- newMVar ()
  authPanelSeenRef <- newIORef 0
  turnAuthRejectedRef <- newIORef []
  turnFaultRef <- newIORef Nothing
  providersOpenRef <- newIORef False
  scriptedSeam <- (== Just "1") <$> lookupEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"
  avatarHandlesRef <- newIORef emptyAvatarHandles
  turnForeignRef <- newIORef False
  turnTypedRef <- newIORef []
  turnLeftOutRef <- newIORef 0
  turnUnreadRef <- newIORef 0
  pendingPlaceRef <- newIORef ""
  noticeForRef <- newIORef Nothing
  noticeOkRef <- newIORef Set.empty
  heldRef <- newIORef Nothing
  pure EllieState
    { ellieInput = inputRef
    , ellieLines = linesRef
    , elliePending = pendingRef
    , ellieStatus = statusRef
    , ellieResult = resultRef
    , ellieScrollBottom = scrollRef
    , ellieGeneration = generationRef
    , ellieNextRequest = requestRef
    , ellieInFlight = inFlightRef
    , ellieTurnQueryCount = queryCountRef
    , ellieTurnQueryResults = queryResultsRef
    , ellieTeleportAckCursor = teleportAckCursorRef
    , ellieCalls = callsRef
    , ellieNetworkAttempts = networkRef
    , ellieRegistrySnapshot = registryRef
    , ellieProviderOverride = providerRef
    , ellieProviderInitError = providerErrorRef
    , ellieFromBuiltIn = fromBuiltInRef
    , ellieProviderMenu = providerMenuRef
    , ellieActiveProvider = activeProviderRef
    , ellieProviderNotice = providerNoticeRef
    , ellieIngressQueue = queue
    , ellieAuthProbes = authProbesRef
    , ellieAuthProbeLock = authProbeLock
    , ellieAuthPanelSeenNs = authPanelSeenRef
    , ellieTurnAuthRejected = turnAuthRejectedRef
    , ellieTurnFault = turnFaultRef
    , ellieProvidersOpen = providersOpenRef
    , ellieScriptedSeam = scriptedSeam
    , ellieAvatarHandles = avatarHandlesRef
    , ellieTurnForeign = turnForeignRef
    , ellieTurnTyped = turnTypedRef
    , ellieTurnLeftOut = turnLeftOutRef
    , ellieTurnUnread = turnUnreadRef
    , elliePendingPlace = pendingPlaceRef
    , ellieNoticeFor = noticeForRef
    , ellieNoticeOk = noticeOkRef
    , ellieHeld = heldRef
    }
