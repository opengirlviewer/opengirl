-- | Group notice TEXT (BoxName-A 2026-10-24) — the PURE half.
--
-- GroupNoticesListReply (template line 1231) carries subject/sender/time but no body,
-- so the Groups list showed every notice without its text. A viewer asks for one
-- notice with GroupNoticeRequest (template line 1253: @Low 60 NotTrusted Unencoded@,
-- AgentData {AgentID, SessionID}, Data {GroupNoticeID}) and the text comes back as an
-- ImprovedInstantMessage, dialog 37 (IM_GROUP_NOTICE_REQUESTED), Message = "subject|body"
-- (public docs, untested live).
--
-- Rules kept here so QuickCheck can hold them (Viewer.Properties):
--   * the request bytes are exactly the template layout;
--   * "subject|body" splits at the FIRST '|' (a body may itself hold '|');
--   * each notice is requested at most once per session (a sent set);
--   * a reply attaches to a notice only when it is unambiguously that notice's —
--     never "the newest"; otherwise it is dropped and logged by the caller.
--
-- Leaf module (bytestring/containers/text only) so the test binary's link graph is
-- unchanged. All exports carry @{-# INLINE #-}@ per the CLAUDE.md extraction rule.
module Viewer.GroupNoticeBody
  ( NoticeBodies(..)
  , emptyNoticeBodies
  , lowReliablePacket
  , groupNoticeRequestBytes
  , splitNoticeMessage
  , claimNoticeRequest
  , matchNoticeReply
  , applyNoticeReply
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits (shiftR)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32)

-- | Session state, keyed by the raw 16-byte notice id.
data NoticeBodies = NoticeBodies
  { nbSent    :: !(Set.Set BS.ByteString)        -- ^ every notice id ever requested this session
  , nbPending :: !(Map.Map BS.ByteString Text)   -- ^ requested, unanswered: id -> subject
  , nbBodies  :: !(Map.Map BS.ByteString Text)   -- ^ answered: id -> body (refills a re-fetched list)
  } deriving (Show, Eq)

{-# INLINE emptyNoticeBodies #-}
emptyNoticeBodies :: NoticeBodies
emptyNoticeBodies = NoticeBodies Set.empty Map.empty Map.empty

-- | A reliable, unencoded Low-frequency packet: flags 0x40, sequence (U32 BE), extra 0,
-- @FF FF@ + message number (U16 BE), then the block bytes in template order.
{-# INLINE lowReliablePacket #-}
lowReliablePacket :: Word16 -> Word32 -> [BS.ByteString] -> BS.ByteString
lowReliablePacket msgNum seqNo blocks = BS.concat (header : blocks)
  where
    header = BS.pack
      [ 0x40
      , fromIntegral (seqNo `shiftR` 24), fromIntegral (seqNo `shiftR` 16)
      , fromIntegral (seqNo `shiftR` 8),  fromIntegral seqNo
      , 0
      , 0xFF, 0xFF, fromIntegral (msgNum `shiftR` 8), fromIntegral msgNum ]

-- | GroupNoticeRequest (Low 60): AgentID, SessionID, GroupNoticeID — each 16 raw bytes.
{-# INLINE groupNoticeRequestBytes #-}
groupNoticeRequestBytes :: Word32 -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
groupNoticeRequestBytes seqNo agentId sessionId noticeId =
  lowReliablePacket 60 seqNo [agentId, sessionId, noticeId]

-- | "subject|body" -> (subject, body), split at the FIRST '|'; no '|' -> (whole, "").
{-# INLINE splitNoticeMessage #-}
splitNoticeMessage :: Text -> (Text, Text)
splitNoticeMessage msg = case T.breakOn (T.singleton '|') msg of
  (s, rest) | T.null rest -> (s, T.empty)
            | otherwise   -> (s, T.drop 1 rest)

-- | A click on a notice's "Read": send iff the id is a real 16-byte id never sent before.
-- Records the subject so the reply can be matched even after the list is re-fetched.
{-# INLINE claimNoticeRequest #-}
claimNoticeRequest :: BS.ByteString -> Text -> NoticeBodies -> (Bool, NoticeBodies)
claimNoticeRequest nid subj nb
  | BS.length nid /= 16 || Set.member nid (nbSent nb) = (False, nb)
  | otherwise = (True, nb { nbSent    = Set.insert nid (nbSent nb)
                          , nbPending = Map.insert nid subj (nbPending nb) })

-- | Which pending notice a dialog-37 reply belongs to, and its body.
-- A row fits the message when the message is its subject alone or starts with @subject|@.
--   1. the IM's ID equals a pending id whose subject fits -> that notice;
--   2. else exactly one pending notice fits -> that one;
--   3. else Left (unmatched / ambiguous): the caller drops the text and logs it.
{-# INLINE matchNoticeReply #-}
matchNoticeReply :: Map.Map BS.ByteString Text -> BS.ByteString -> Text
                 -> Either String (BS.ByteString, Text)
matchNoticeReply pending imId msg =
  case Map.lookup imId pending >>= bodyFor of
    Just b -> Right (imId, b)
    Nothing -> case [ (nid, b) | (nid, subj) <- Map.toList pending, Just b <- [bodyFor subj] ] of
      [hit] -> Right hit
      []    -> Left "unmatched"
      hits  -> Left ("ambiguous (" ++ show (length hits) ++ " notices fit)")
  where
    bodyFor subj
      | msg == subj = Just T.empty
      | otherwise   = T.stripPrefix (subj <> T.singleton '|') msg

-- | Match a reply and, on a hit, move the notice from pending to answered.
{-# INLINE applyNoticeReply #-}
applyNoticeReply :: BS.ByteString -> Text -> NoticeBodies
                 -> (Either String (BS.ByteString, Text), NoticeBodies)
applyNoticeReply imId msg nb = case matchNoticeReply (nbPending nb) imId msg of
  r@(Right (nid, body)) -> (r, nb { nbPending = Map.delete nid (nbPending nb)
                                  , nbBodies  = Map.insert nid body (nbBodies nb) })
  l -> (l, nb)
