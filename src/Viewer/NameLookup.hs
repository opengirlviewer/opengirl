{-# LANGUAGE OverloadedStrings #-}
-- | Names for the parties About Land shows (parcel owner, parcel group): the pure half.
--
-- Built from the public message template and our own code (clean party). A person's
-- name comes over UUIDNameRequest/Reply (Low 235/236, already wired); a group's over
-- UUIDGroupNameRequest (Low 237: UUIDNameBlock Variable { ID LLUUID }, Unencoded) and
-- UUIDGroupNameReply (Low 238: UUIDNameBlock Variable { ID LLUUID, GroupName Variable 1 }).
-- Requests are message-driven: 'wireParcelProperties' asks for the UUIDs still unknown
-- when the parcel data arrives, at most once per UUID per session ('claimLookups').
-- The panel only reads the caches; an answer that never arrives leaves the UUID showing.
-- Prereg: memory/lanes/AMD2A_NAMES_PREREG_2026-10-24.md.
module Viewer.NameLookup
  ( LookupKind(..)
  , lookupKey
  , encodeUUIDGroupNameRequest
  , decodeUUIDGroupNameReply
  , claimLookups
  , parcelLookups
  , PartyLabel(..)
  , ownerLabel
  , groupLabel
  , standInName
  , nearbyNames
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Bits (shiftR)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word32)
import LLCommon.UUID (LLUUID(..), uuidFromBytes, uuidToString, isNull)
import Viewer.ParcelMusicCore (ParcelGeneral(..))

-- | Which name service answers for a UUID.
data LookupKind = AgentName | GroupName
  deriving (Eq, Ord, Show)

-- | The key a sent request is remembered by ("a:" / "g:" + UUID string).
{-# INLINE lookupKey #-}
lookupKey :: LookupKind -> LLUUID -> String
lookupKey AgentName u = "a:" ++ uuidToString u
lookupKey GroupName u = "g:" ++ uuidToString u

-- | One whole UUIDGroupNameRequest packet: reliable flag, sequence (BE), no extra
-- header, Low 237 (FF FF 00 ED), block count, then each UUID's 16 raw bytes.
-- Callers keep a batch at or under 255 UUIDs (one U8 count).
{-# INLINE encodeUUIDGroupNameRequest #-}
encodeUUIDGroupNameRequest :: Word32 -> [LLUUID] -> ByteString
encodeUUIDGroupNameRequest seq_ uuids = BS.concat $
  [ BS.pack [0x40]
  , BS.pack [fromIntegral (seq_ `shiftR` s) | s <- [24, 16, 8, 0]]
  , BS.pack [0, 0xFF, 0xFF, 0x00, 0xED]
  , BS.pack [fromIntegral (length uuids)]
  ] ++ [bs | LLUUID bs <- uuids]

-- | UUIDGroupNameReply body (after the message number): count, then per block the
-- ID (16) and GroupName (Variable 1: one length byte, then bytes, NUL-terminated).
-- A truncated body yields the blocks read before the cut, never an error.
{-# INLINE decodeUUIDGroupNameReply #-}
decodeUUIDGroupNameReply :: ByteString -> [(LLUUID, String)]
decodeUUIDGroupNameReply payload = case BS.uncons payload of
  Nothing -> []
  Just (c, rest) -> go (fromIntegral c :: Int) rest
  where
    go 0 _ = []
    go n bs
      | BS.length bs < 17 = []
      | otherwise =
          let (idBytes, afterId) = BS.splitAt 16 bs
              nameLen = fromIntegral (BS.index afterId 0)
              body = BS.drop 1 afterId
          in if BS.length body < nameLen then []
             else case uuidFromBytes idBytes of
               Nothing -> []
               Just u ->
                 let name = T.unpack (TE.decodeUtf8With TEE.lenientDecode (BS.takeWhile (/= 0) (BS.take nameLen body)))
                 in (u, name) : go (n - 1) (BS.drop nameLen body)

-- | Which of @wanted@ to request now, and the sent set after. Never a null UUID, never
-- one @known@ answers for, never one already sent (in flight or answered), never twice
-- in one batch.
{-# INLINE claimLookups #-}
claimLookups :: (LookupKind -> LLUUID -> Bool) -> Set String -> [(LookupKind, LLUUID)]
             -> ([(LookupKind, LLUUID)], Set String)
claimLookups known = go []
  where
    go acc sent [] = (reverse acc, sent)
    go acc sent (w@(k, u) : ws)
      | isNull u || known k u || Set.member key sent = go acc sent ws
      | otherwise = go (w : acc) (Set.insert key sent) ws
      where key = lookupKey k u

-- | The name of a person in a shared recording. An id there is a number behind ten fixed bytes, and the names in the recording are
-- made of that number; this is the same name. Any other id has none.
{-# INLINE standInName #-}
standInName :: LLUUID -> Maybe (String, String)
standInName (LLUUID b)
  | BS.length b == 16, BS.take 10 b == BS.pack [0xB9, 0xB9, 0xB9, 0xB9, 0, 0, 0x40, 0, 0x80, 0] =
      let n = show (BS.foldl' (\a x -> a * 256 + toInteger x) 0 (BS.drop 10 b))
      in Just ("Avatar", 'P' : drop (length n) "0000" ++ n)
  | otherwise = Nothing

-- | Of the people nearby whose name is not known: whom to ask the server about, and who has a name without asking. That can only
-- be while a recording is replayed (True); in a live session everybody is asked for.
{-# INLINE nearbyNames #-}
nearbyNames :: Bool -> [LLUUID] -> ([LLUUID], [(LLUUID, (String, String))])
nearbyNames replaying unknown
  | replaying = ([ u | u <- unknown, isNothing (standInName u) ], [ (u, n) | u <- unknown, Just n <- [standInName u] ])
  | otherwise = (unknown, [])

-- | The parties a parcel names: its owner (a group when group-owned) and its group.
{-# INLINE parcelLookups #-}
parcelLookups :: ParcelGeneral -> [(LookupKind, LLUUID)]
parcelLookups pg = owner ++ grp
  where
    owner = case pgOwner pg of
      Nothing -> []
      Just o | pgGroupOwned pg == Just True -> [(GroupName, fromMaybe o (pgGroup pg))]
             | otherwise -> [(AgentName, o)]
    grp = maybe [] (\g -> [(GroupName, g)]) (pgGroup pg)

-- | One About Land row: the text, the UUID behind it (for hover + Copy), and whether
-- its name is still unknown.
data PartyLabel = PartyLabel
  { plText    :: !Text
  , plUUID    :: !(Maybe String)
  , plPending :: !Bool
  } deriving (Eq, Show)

-- | A name when @resolve@ has one, else the UUID itself.
party :: (LookupKind -> LLUUID -> Maybe String) -> LookupKind -> LLUUID -> Text -> PartyLabel
party resolve k u suffix = case resolve k u of
  Just n  -> PartyLabel (T.pack n <> suffix) (Just s) False
  Nothing -> PartyLabel (T.pack s <> suffix) (Just s) True
  where s = uuidToString u

-- | Owner row: "(unknown)" before any data; a group-owned parcel shows its group + " (group)".
{-# INLINE ownerLabel #-}
ownerLabel :: (LookupKind -> LLUUID -> Maybe String) -> ParcelGeneral -> PartyLabel
ownerLabel resolve pg = case pgOwner pg of
  Nothing -> PartyLabel "(unknown)" Nothing False
  Just o | pgGroupOwned pg == Just True -> party resolve GroupName (fromMaybe o (pgGroup pg)) " (group)"
         | otherwise -> party resolve AgentName o ""

-- | Group row: "(unknown)" before any data, "(none)" for the null group.
{-# INLINE groupLabel #-}
groupLabel :: (LookupKind -> LLUUID -> Maybe String) -> ParcelGeneral -> PartyLabel
groupLabel resolve pg = case pgGroup pg of
  Nothing -> PartyLabel "(unknown)" Nothing False
  Just g | isNull g  -> PartyLabel "(none)" Nothing False
         | otherwise -> party resolve GroupName g ""
