-- | ImprovedInstantMessage dialog routing (lane-ALPHA 2026-11-02, fix #3) — the PURE half.
--
-- An inbound ImprovedInstantMessage (Low 254) carries a Dialog byte that says what the IM is:
-- a chat line, an inventory offer, a group invitation, a typing notice, ... The GUI switch in
-- "Viewer.GUI.MessageWiring" used to match hand-written numbers that agreed with no published
-- numbering (it went unnoticed while the decoder read Offline as Dialog, so every IM arrived as
-- dialog 0): a group invitation (3) showed "declined your inventory offer", an acceptance
-- notice (5) showed an Accept / Decline toast, and an object's alert IM (31) removed a group
-- chat session.
--
-- This module holds the ONE wire -> route table. Every row is keyed by an 'EInstantMessage'
-- constructor NAME ("LLMessage.InstantMessage", which matches the public protocol docs: SL wiki
-- page ImprovedInstantMessage, Dialog table), never by a literal. A number no row names routes
-- to 'RouteUnhandled' (logged, nothing shown).
--
-- Rows that keep their old meaning where the docs and our code disagree (named, not settled here):
--   * 12: the docs call it a default IM for offline tools; we keep it as the region restart
--     notice, the only feeder of the restart countdown.
--   * 33 / 37: the docs call 33 "Group notice requested" and 37 "Unknown"; our enum calls 37
--     GROUP_NOTICE_REQUESTED, and the Groups "Read" button's text reply is handled on 37. Both
--     keep the handling they had.
--
-- Nothing here sends anything. A group invitation (3) is shown without buttons: answering it
-- (IM 35 / 36) is a later change, and the docs we can read do not place the invitation's join fee.
--
-- An object's offer (9) is answered (lane-ALPHA 2026-11-02, object offer): an "Object Offer"
-- toast whose Accept / Decline send dialog 10 / 11 back. The docs name the two dialogs but say
-- nothing about the reply's fields, so the reply copies the offer's sender into ToAgentID and the
-- offer's ID into ID, with an empty BinaryBucket; the live grid legs decide whether that is enough.
-- 'taskOfferReply' is the pure half; the send is the existing ImprovedInstantMessage path.
-- The offer also waits in the pending-notification queue (like a teleport offer), so a toast that
-- times out or is dismissed still leaves a way to answer; either answer clears both, and local
-- chat gets the outcome line ('objectOfferOutcome').
--
-- Leaf module (LLMessage.InstantMessage + bytestring only) so the test binary's link graph is
-- unchanged. All exports carry @{-# INLINE #-}@ per the CLAUDE.md extraction rule.
module Viewer.IMDialog
  ( IMRoute(..)
  , imRouteTable
  , imRoute
  , imRouteMutable
  , TaskOfferAnswer(..)
  , TaskOfferReply(..)
  , objectOfferTitle
  , objectOfferParse
  , objectOfferName
  , objectOfferPlace
  , objectOfferText
  , objectOfferPayload
  , objectOfferSender
  , objectOfferDeclineNote
  , objectOfferOutcome
  , taskOfferReply
  , nextAutoShown
  , alertsClick
  ) where

import qualified Data.ByteString as BS
import Data.Char (chr, digitToInt, isHexDigit, isSpace)
import Data.List (isPrefixOf, tails)
import Data.Maybe (listToMaybe)
import Data.Word (Word32)
import LLMessage.InstantMessage (EInstantMessage(..))

-- | What the GUI does with an inbound IM.
data IMRoute
  = RouteP2P                -- ^ a regular IM from an avatar: IM panel + toast
  | RouteMessageBox         -- ^ a system notification: local chat as [System]
  | RouteGroupInvite        -- ^ group invitation: a toast without buttons
  | RouteInventoryOffer     -- ^ an avatar offers an item: Accept / Decline toast
  | RouteInventoryAccepted  -- ^ the recipient accepted our offer: local chat note
  | RouteInventoryDeclined  -- ^ the recipient declined our offer: short toast
  | RouteObjectOffer        -- ^ an object offers an item: Accept / Decline toast + pending notif + chat line
  | RouteRegionRestart      -- ^ kept on 12 (see the module header)
  | RouteSessionSend        -- ^ a group / conference chat line
  | RouteObjectIM           -- ^ an object's IM (19) or alert IM (31): local chat
  | RouteBusyReply          -- ^ an auto-response from a busy avatar: IM panel
  | RouteConsole            -- ^ console + chat history: local chat as [System]
  | RouteLureOffer          -- ^ teleport offer
  | RouteLureAccepted       -- ^ our teleport offer was accepted
  | RouteLureDeclined       -- ^ our teleport offer was declined
  | RouteTeleportRequest    -- ^ someone asks us for a teleport offer
  | RouteGotoURL            -- ^ "go to this URL": local chat line, never opened by itself
  | RouteGroupNotice        -- ^ a group notice
  | RouteGroupNotice33      -- ^ kept on 33 (see the module header): local chat as [Group]
  | RouteNoticeText         -- ^ kept on 37: the text of a notice the Groups panel asked for
  | RouteFriendOffer        -- ^ friendship offered
  | RouteFriendAccepted     -- ^ our friendship offer was accepted
  | RouteFriendDeclined     -- ^ our friendship offer was declined
  | RouteTypingStart
  | RouteTypingStop
  | RouteUnhandled          -- ^ logged only (replies we send, deprecated and unused types)
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The one table: dialog (by constructor name) -> route. Types we only ever SEND
-- (accept / decline replies, session starts, group invitation replies) and deprecated ones
-- have no row and fall to 'RouteUnhandled'.
{-# INLINE imRouteTable #-}
imRouteTable :: [(EInstantMessage, IMRoute)]
imRouteTable =
  [ (IM_NOTHING_SPECIAL,                 RouteP2P)
  , (IM_MESSAGEBOX,                      RouteMessageBox)
  , (IM_GROUP_INVITATION,                RouteGroupInvite)
  , (IM_INVENTORY_OFFERED,               RouteInventoryOffer)
  , (IM_INVENTORY_ACCEPTED,              RouteInventoryAccepted)
  , (IM_INVENTORY_DECLINED,              RouteInventoryDeclined)
  , (IM_TASK_INVENTORY_OFFERED,          RouteObjectOffer)
  , (IM_NEW_USER_DEFAULT,                RouteRegionRestart)
  , (IM_SESSION_SEND,                    RouteSessionSend)
  , (IM_FROM_TASK,                       RouteObjectIM)
  , (IM_DO_NOT_DISTURB_AUTO_RESPONSE,    RouteBusyReply)
  , (IM_CONSOLE_AND_CHAT_HISTORY,        RouteConsole)
  , (IM_LURE_USER,                       RouteLureOffer)
  , (IM_LURE_ACCEPTED,                   RouteLureAccepted)
  , (IM_LURE_DECLINED,                   RouteLureDeclined)
  , (IM_TELEPORT_REQUEST,                RouteTeleportRequest)
  , (IM_GOTO_URL,                        RouteGotoURL)
  , (IM_FROM_TASK_AS_ALERT,              RouteObjectIM)
  , (IM_GROUP_NOTICE,                    RouteGroupNotice)
  , (IM_GROUP_NOTICE_INVENTORY_ACCEPTED, RouteGroupNotice33)
  , (IM_GROUP_NOTICE_REQUESTED,          RouteNoticeText)
  , (IM_FRIENDSHIP_OFFERED,              RouteFriendOffer)
  , (IM_FRIENDSHIP_ACCEPTED,             RouteFriendAccepted)
  , (IM_FRIENDSHIP_DECLINED_DEPRECATED,  RouteFriendDeclined)
  , (IM_TYPING_START,                    RouteTypingStart)
  , (IM_TYPING_STOP,                     RouteTypingStop)
  ]

-- | The wire Dialog byte -> route.
{-# INLINE imRoute #-}
imRoute :: Int -> IMRoute
imRoute d = case [ r | (c, r) <- imRouteTable, fromEnum c == d ] of
  (r:_) -> r
  []    -> RouteUnhandled

-- | Routes a muted sender's IM is dropped on: chat-like lines (an avatar's IM, a session line,
-- an object's IM or alert IM). Offers, invitations and notices still show.
{-# INLINE imRouteMutable #-}
imRouteMutable :: IMRoute -> Bool
imRouteMutable r = r `elem` [RouteP2P, RouteSessionSend, RouteObjectIM]

-- | The user's answer to an object's offer (9).
data TaskOfferAnswer = TaskOfferAccept | TaskOfferDecline
  deriving (Show, Eq, Enum, Bounded)

-- | What goes back for an answer: ToAgentID, ID (16 bytes each) and the Dialog, by name.
data TaskOfferReply = TaskOfferReply
  { torToAgent :: !BS.ByteString
  , torId      :: !BS.ByteString
  , torDialog  :: !EInstantMessage
  } deriving (Show, Eq)

-- | The toast title an object's offer shows under. Its own title: the Accept handler matches
-- it, so it can never reach another toast's Accept (an avatar's "Inventory Offer" sends 5).
{-# INLINE objectOfferTitle #-}
objectOfferTitle :: String
objectOfferTitle = "Object Offer"

-- | An object's offer as a store / gift object sends it. The IM's Message is then not a bare item
-- name: our own live capture (lane-ALPHA L1, 11-03) reads
--   'PUREC- Sia lipstik V2 / GIFT AV'  ( http://slurl.com/secondlife/Ayuda%20Virtual/105/46/24 )
-- = the item's name in single quotes, then the object's place as a SLURL in parentheses. This takes
-- exactly that shape apart (Envy 11-03): the message, trimmed, ends in ")"; the LAST "(" followed by
-- spaces and "http" opens the SLURL; before it, trimmed, is 'NAME', where NAME (not blank) is
-- everything between the first and the last quote, so "Bob's Hat" survives. The region is the
-- %-decoded path segment after "/secondlife/" (Nothing when the URL has none). Any other message is
-- Nothing, and the raw message is shown unchanged.
{-# INLINE objectOfferParse #-}
objectOfferParse :: String -> Maybe (String, Maybe String)
objectOfferParse msg = case reverse (trimSpace msg) of
  (')' : rInner) ->
    let inner = reverse rInner
        opens = [ (take j inner, drop (j + 1) inner)
                | (j, c) <- zip [0 ..] inner, c == '('
                , "http" `isPrefixOf` dropWhile isSpace (drop (j + 1) inner) ]
    in case reverse opens of
         ((pre, url) : _) -> case trimSpace pre of
           ('\'' : rest)
             | ('\'' : rName) <- reverse rest
             , let name = reverse rName
             , not (all isSpace name) -> Just (name, slurlRegion (trimSpace url))
           _ -> Nothing
         [] -> Nothing
  _ -> Nothing

-- | The item's name an object's offer shows: the parsed NAME, else the raw message.
{-# INLINE objectOfferName #-}
objectOfferName :: String -> String
objectOfferName msg = maybe msg fst (objectOfferParse msg)

-- | The object's place, when the offer's message carries a SLURL with a region: "at <region>".
{-# INLINE objectOfferPlace #-}
objectOfferPlace :: String -> Maybe String
objectOfferPlace msg = ("at " ++) <$> (snd =<< objectOfferParse msg)

-- | The region of a SLURL ("http://slurl.com/secondlife/<Region>/x/y/z", any host): the segment
-- after "/secondlife/", %-decoded. Escapes of bytes >= 0x80 stay as written (a UTF-8 name would
-- otherwise turn into Latin-1 junk); a blank segment is no region.
slurlRegion :: String -> Maybe String
slurlRegion url = do
  after <- listToMaybe [ drop (length marker) t | t <- tails url, marker `isPrefixOf` t ]
  let region = pctDecode (takeWhile (/= '/') after)
  if all isSpace region then Nothing else Just region
  where
    marker = "/secondlife/"
    pctDecode ('%' : a : b : rest)
      | isHexDigit a, isHexDigit b, digitToInt a < 8 = chr (16 * digitToInt a + digitToInt b) : pctDecode rest
    pctDecode (c : rest) = c : pctDecode rest
    pctDecode [] = []

trimSpace :: String -> String
trimSpace = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | The line shown for an object's offer, after the object's name: the item's name in quotes
-- ('objectOfferName': a store object's quoted name + SLURL shows as the name alone).
{-# INLINE objectOfferText #-}
objectOfferText :: String -> String
objectOfferText msg = "offers you \"" ++ objectOfferName msg ++ "\""

-- | The toast payload: the offer's sender (AgentData.AgentID) then its ID, 16 bytes each.
{-# INLINE objectOfferPayload #-}
objectOfferPayload :: BS.ByteString -> BS.ByteString -> BS.ByteString
objectOfferPayload sender offerId = BS.take 16 sender <> BS.take 16 offerId

-- | The local-chat sender for an object's offer: marked as an object, so the line does not read
-- like an avatar speaking.
{-# INLINE objectOfferSender #-}
objectOfferSender :: String -> String
objectOfferSender object = "[Object] " ++ object

-- | What a Decline does to the item (the LSL docs: a refused give is deleted, not trashed).
{-# INLINE objectOfferDeclineNote #-}
objectOfferDeclineNote :: String
objectOfferDeclineNote = "A declined item is deleted (it does not go to Trash)."

-- | The local-chat outcome line for an answer, from the object's name and the offer's message
-- (shown as 'objectOfferName'). It says what was answered, not where the item went: delivery is
-- the server's.
{-# INLINE objectOfferOutcome #-}
objectOfferOutcome :: TaskOfferAnswer -> String -> String -> String
objectOfferOutcome answer object msg = let item = objectOfferName msg in case answer of
  TaskOfferAccept  -> "Accepted \"" ++ item ++ "\" from " ++ object ++ "."
  TaskOfferDecline -> "Declined \"" ++ item ++ "\" from " ++ object ++ ". " ++ objectOfferDeclineNote

-- | The reply to an object's offer from the toast payload: Accept = 10, Decline = 11, to the
-- offer's sender, with the offer's ID. A payload shorter than 32 bytes answers nothing.
{-# INLINE taskOfferReply #-}
taskOfferReply :: TaskOfferAnswer -> BS.ByteString -> Maybe TaskOfferReply
taskOfferReply answer payload
  | BS.length payload < 32 = Nothing
  | otherwise = Just TaskOfferReply
      { torToAgent = BS.take 16 payload
      , torId      = BS.take 16 (BS.drop 16 payload)
      , torDialog  = case answer of
          TaskOfferAccept  -> IM_TASK_INVENTORY_ACCEPTED
          TaskOfferDecline -> IM_TASK_INVENTORY_DECLINED
      }

-- | Which pending notification the modal opens next BY ITSELF: the oldest whose kind auto-shows
-- (Envy 11-03: an object's offer never does; its toast is the first place, the Alerts button the
-- second). Generic in the kind so the rule is QC-able here, without the GUI state module
-- ('Viewer.GUI.PanelState.nextAutoModal' is this with its 'pendingAutoShows').
{-# INLINE nextAutoShown #-}
nextAutoShown :: (k -> Bool) -> [(Word32, k)] -> Maybe Word32
nextAutoShown autoShows ns = case [ i | (i, k) <- ns, autoShows k ] of
  (i : _) -> Just i
  []      -> Nothing

-- | The Alerts button, from (pending count, history open) to (open the oldest pending item in the
-- modal?, history open after). Envy 11-03, after the OB4 shots: with something pending ONLY the
-- modal opens and the history stays as it is (opened together, the history drew over the modal's
-- Accept button; the modal's History link is its door then). With nothing pending: toggle the history.
{-# INLINE alertsClick #-}
alertsClick :: Int -> Bool -> (Bool, Bool)
alertsClick pending histOpen
  | pending > 0 = (True, histOpen)
  | otherwise   = (False, not histOpen)
