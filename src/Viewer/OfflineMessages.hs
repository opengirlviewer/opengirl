-- | Messages people sent while this account was offline (lane-NET 2026-12-22, IMC-0). The grid keeps them until the
-- viewer asks (RetrieveInstantMessages, Low 255) and then sends each as an ordinary ImprovedInstantMessage with
-- Offline = 1 and the time it was written. A LIVE message can carry Offline = 1 too (the sender's viewer thought we
-- were away), but no time: only both together mean "stored".
--
-- Nobody may get a message from somebody they blocked, so the request goes out only after the account's block list has
-- loaded ("Viewer.AccountBlockList"); one that the grid sends before that is held here until then.
--
-- A sender whom only this PC's file blocks (all its accounts share it) is not shown, but that raw copy stays (12-24).
--
-- Rules (Envy 2026-12-22): blocked = dropped, whatever its type; the same message twice = shown once; what has no
-- meaning any more (teleport offers and requests, typing, busy replies, restarts) = one plain line; no toast each.
-- Behaviour read from the Second Life Viewer (LGPL 2.1, Linden Research, Inc.; commit 6ecec638:
-- newview/llimprocessing.cpp); written new here, no code copied.
--
-- The raw copy: the grid's store is empty after one pickup, so a message is acknowledged only once its packet is in a
-- file of its own ('RawBook'). Until then the grid still has it and sends it again. The file leaves when the message is
-- in the normal history (or was never to be shown); one still there after a clean logout was never shown. Group notices,
-- friend requests, invitations and item offers are in no history: their files go at a clean logout all the same, answered
-- or not. Nothing reads the files back yet.
--
-- PIN class FREE. The inbox is one IORef: the receive thread puts in and takes out, the render thread only opens it. The
-- book is one IORef too: receive thread, one waiter thread per file, and the logout reads it.
module Viewer.OfflineMessages
  ( StoredIM(..)
  , isStored
  , Inbox
  , inboxClosed
  , inboxIsOpen
  , inboxOpen
  , inboxArrive
  , inboxDouble
  , inboxTake
  , StoredFate(..)
  , storedFate
  , staleLine
    -- * The raw copy
  , Leave(..)
  , RawBook
  , rawEmpty
  , rawName
  , rawArrive
  , rawSaved
  , rawShown
  , rawAtLogout
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word8)

import LLCommon.UUID (LLUUID, generateDeterministic, uuidToString)
import Viewer.IMDialog (IMRoute(..))

data StoredIM = StoredIM
  { siFrom   :: !LLUUID
  , siName   :: !String
  , siText   :: !String
  , siDialog :: !Int
  , siId     :: !LLUUID
  , siTime   :: !Word32      -- ^ when it was written, unix seconds
  , siRaw    :: !String      -- ^ 'rawName' of its packet
  } deriving (Eq, Show)

-- | The packet's Offline and Timestamp fields.
isStored :: Word8 -> Word32 -> Bool
isStored offline time = offline /= 0 && time /= 0

type Key = (LLUUID, Int, LLUUID, Word32, String)

data Inbox = Inbox
  { ibOpen :: !Bool
  , ibHeld :: [StoredIM]          -- ^ newest first
  , ibSeen :: !(Map.Map Key String)  -- ^ of this login, with the 'siRaw' of the first copy
  }

-- | At login: closed until the block list has loaded.
inboxClosed :: Inbox
inboxClosed = Inbox False [] Map.empty

inboxIsOpen :: Inbox -> Bool
inboxIsOpen = ibOpen

inboxOpen :: Inbox -> Inbox
inboxOpen ib = ib { ibOpen = True }

-- | One has come: what to show now. A second copy of the same message is dropped.
inboxArrive :: StoredIM -> Inbox -> (Inbox, [StoredIM])
inboxArrive m ib
  | key `Map.member` ibSeen ib = (ib, [])
  | ibOpen ib = (ib', [m])
  | otherwise = (ib' { ibHeld = m : ibHeld ib }, [])
  where
    key = keyOf m
    ib' = ib { ibSeen = Map.insert key (siRaw m) (ibSeen ib) }

keyOf :: StoredIM -> Key
keyOf m = (siFrom m, siDialog m, siId m, siTime m, siText m)

-- | A second copy whose packet had other bytes, so it has a raw file of its own, which nobody will ever show. Not so for
-- a copy with the same bytes: its file is the first one's, and that one may still be held.
inboxDouble :: StoredIM -> Inbox -> Bool
inboxDouble m ib = maybe False (/= siRaw m) (Map.lookup (keyOf m) (ibSeen ib))

-- | The held ones in the order they came, once it is open.
inboxTake :: Inbox -> (Inbox, [StoredIM])
inboxTake ib
  | ibOpen ib && not (null (ibHeld ib)) = (ib { ibHeld = [] }, reverse (ibHeld ib))
  | otherwise = (ib, [])

data StoredFate
  = StoredDrop       -- ^ from a blocked person
  | StoredStale      -- ^ one plain line ('staleLine'), nothing to click
  | StoredText       -- ^ a private message: into its conversation with its own time
  | StoredChatLine   -- ^ an object's or the grid's line: as today, with its own time in front
  | StoredNotice     -- ^ a group notice: into the notices with its own time
  | StoredAsUsual    -- ^ can still be answered (friend request, item offer)
  deriving (Eq, Show)

-- | First argument: the sender is blocked.
storedFate :: Bool -> IMRoute -> StoredFate
storedFate True _ = StoredDrop
storedFate False route = case route of
  RouteP2P             -> StoredText
  RouteObjectIM        -> StoredChatLine
  RouteMessageBox      -> StoredChatLine
  RouteConsole         -> StoredChatLine
  RouteGotoURL         -> StoredChatLine
  RouteLureOffer       -> StoredStale
  RouteLureAccepted    -> StoredStale
  RouteLureDeclined    -> StoredStale
  RouteTeleportRequest -> StoredStale
  RouteBusyReply       -> StoredStale
  -- The login's friend list has this friend already, with the real online state and rights.
  RouteFriendAccepted  -> StoredStale
  RouteGroupNotice     -> StoredNotice
  RouteRegionRestart   -> StoredStale
  RouteTypingStart     -> StoredStale
  RouteTypingStop      -> StoredStale
  _                    -> StoredAsUsual

-- | Time (as shown), route, sender, text.
staleLine :: String -> IMRoute -> String -> String -> String
staleLine time route name text = "(" ++ time ++ ", while you were away) " ++ what ++ said
  where
    said = if null text || route == RouteFriendAccepted then "" else ": " ++ text
    what = case route of
      RouteLureOffer       -> name ++ " offered you a teleport"
      RouteLureAccepted    -> name ++ " accepted your teleport offer"
      RouteLureDeclined    -> name ++ " declined your teleport offer"
      RouteTeleportRequest -> name ++ " asked you for a teleport"
      RouteBusyReply       -> name ++ " was busy"
      RouteFriendAccepted  -> name ++ " accepted your friend request"
      RouteRegionRestart   -> "A region restart was announced"
      _                    -> name ++ " started or stopped typing"

-- | When the raw copy of a message may go. @c@ = how the write of its history line ended.
data Leave c
  = LeaveNot         -- ^ not shown (yet)
  | LeaveAtLogout    -- ^ shown: once the logout has written the histories
  | LeaveNow         -- ^ never to be shown (somebody this account blocks)
  | LeaveAfter !c    -- ^ shown: once this line is on the disk (else at logout)

-- | @a@ = one acknowledge that is owed.
data RawState a c
  = RawSaving [a] !(Leave c)    -- ^ the file is being written; the acknowledges wait, newest first
  | RawSaved !(Leave c)         -- ^ it was written (and may be gone again)
  | RawFailed !(Leave c)        -- ^ it could not be written: nothing acknowledged, the next copy tries again

-- | The raw copies of this login, by file name.
type RawBook a c = Map.Map String (RawState a c)

rawEmpty :: RawBook a c
rawEmpty = Map.empty

-- | The file name (without ending) for a message packet: its time and a hash of all of it.
rawName :: Word32 -> BS.ByteString -> String
rawName time payload = show time ++ "_" ++ uuidToString (generateDeterministic payload)

-- | A copy came, with the acknowledge it asks for: write the file now? And which acknowledges may go at once.
rawArrive :: String -> [a] -> RawBook a c -> (RawBook a c, (Bool, [a]))
rawArrive name acks book = case Map.lookup name book of
  Nothing                   -> (put (RawSaving acks LeaveNot), (True, []))
  Just (RawFailed leave)    -> (put (RawSaving acks leave), (True, []))
  Just (RawSaving as leave) -> (put (RawSaving (acks ++ as) leave), (False, []))
  Just (RawSaved _)         -> (book, (False, acks))
  where put s = Map.insert name s book

-- | The write ended, well or not: the acknowledges to send, and when the file goes.
rawSaved :: String -> Bool -> RawBook a c -> (RawBook a c, ([a], Leave c))
rawSaved name ok book = case Map.lookup name book of
  Just (RawSaving as leave)
    | ok        -> (Map.insert name (RawSaved leave) book, (reverse as, leave))
    | otherwise -> (Map.insert name (RawFailed leave) book, ([], LeaveNot))
  _ -> (book, ([], LeaveNot))

-- | The message was shown (or dropped): when its file goes, if it is on the disk already.
rawShown :: String -> Leave c -> RawBook a c -> (RawBook a c, Leave c)
rawShown name leave book = case Map.lookup name book of
  Just (RawSaved _)     -> (put (RawSaved leave), leave)
  Just (RawSaving as _) -> (put (RawSaving as leave), LeaveNot)
  Just (RawFailed _)    -> (put (RawFailed leave), LeaveNot)
  Nothing               -> (book, LeaveNot)
  where put s = Map.insert name s book

-- | The files that go once the logout has written the histories: of every message that was shown or dropped.
rawAtLogout :: RawBook a c -> [String]
rawAtLogout book = [ name | (name, s) <- Map.toList book, shown (leaveOf s) ]
  where
    leaveOf s = case s of { RawSaving _ l -> l; RawSaved l -> l; RawFailed l -> l }
    shown l = case l of { LeaveNot -> False; _ -> True }
