{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Record-time privacy filter for the network capture writer (Duet item 69, 2026-12-13).
--
-- 'Viewer.NetworkCapture' passes every record through this module before it reaches the
-- .nrpcap file. Default ON in the dev flavor; @OPENGIRL_NETCAP_PRIVACY=0@ opts out.
--
-- What it does, per record, in file order (the caller holds the capture write lock, so the
-- state below advances in exactly the order the records are written):
--
--   1. LEARN agent UUIDs from fields that are known to carry them (UDP message fields listed
--      in 'layoutFor', LLSD keys in 'idKeys', bake-texture URL paths, @ids=@ query params).
--      Each new UUID gets the next stand-in index; the stand-in is 'standInBytes'.
--   2. REDACT text: chat and IM text become empty, name fields become stand-in names
--      ('standInFirst' / 'standInLast' / 'standInFull') derived from the same index, so a
--      replay sees one consistent "Avatar P0003" everywhere that agent appears.
--   3. SUBSTITUTE every learned UUID wherever it occurs in the record, in 16-byte binary
--      form and in 36-character text form (either case), not only in the field it was learned
--      from. That is what keeps a replay consistent: AgentMovementComplete, CoarseLocation,
--      ObjectUpdate, the bake URL the viewer rebuilds, the LLSD the event queue delivers all
--      carry the same stand-in.
--
-- FAIL CLOSED: a UDP message whose layout carries text that cannot be parsed is DROPPED
-- (counted in 'psDropped'); an LLSD-looking HTTP body that does not parse is written EMPTY
-- (counted in 'psBodiesCleared') -- the viewer's own LLSD parser is this one, so it could not
-- have used that body either.
--
-- LIMITS (stated, not hidden; see archive/2026-12/_DUET69_NETCAP_PRIVACY_FINDINGS_2026-12-13.md):
--   * Only known carriers are redacted. Free text elsewhere (object names, hover text, notecards,
--     group names, inventory names, JSON bodies) is NOT inspected.
--   * Record-time cannot look ahead: a UUID that first appears in an unknown field, before any
--     known carrier has taught it, is written as-is.
--   * Stand-ins change UUID order and hashes, so a filtered replay is consistent but not
--     byte-identical in behaviour to the unfiltered session (UUID-ordered ties, hash buckets).
--
-- RELEASE (Duet item 77): the @*Release@ filters belong to the shippable recorder and DENY BY
-- DEFAULT. The internal filters above are unchanged by them.
--   * UDP ('filterUdpRelease'): a message is written only if it has a layout or is on
--     'releaseNoLayoutAllow', and is not on 'releaseUdpDropTypes'; anything else is dropped. Kept
--     text becomes a stable per-capture token @txt#N@ (same text, same token, UDP and LLSD alike;
--     no hash of the text is written), hover text becomes empty, ObjectUpdateCompressed blobs are parsed and rewritten or dropped.
--     An ObjectUpdate NameValue is an ALLOWLIST: FirstName / LastName / DisplayName -> stand-ins,
--     Title empty, AttachItemID kept, any other line removed (2026-12-19, 'releaseNameValueKeep').
--   * Event queue ('filterEqgReleaseM'): an ALLOW-LIST by event name ('releaseEqgAllowNames' = the events
--     the viewer's dispatcher acts on, plus the child-region record names); any other event is DROPPED,
--     its ids learned first (2026-12-20). 'releaseEqgDropNames' stay dropped even if listed.
--   * LLSD ('filterEqgRelease', and LLSD HTTP bodies): every string / URI value becomes its token
--     unless its key is on 'releaseLlsdKeepKeys' (capability names, routing, material overrides)
--     or is a name / text / id key (rewritten as above), or the value is empty or a UUID.
--   * HTTP bodies ('filterHttpBodyRelease'): LLSD -> the walk above; an asset content type ->
--     written EMPTY ('psAssetsStripped'); anything else -> written EMPTY ('psBodiesCleared').
--   * OWN-INVENTORY ASSET IDS ([ASSET-ID] 2026-12-21): in the LLSD walk a UUID under a
--     'releaseAssetIdKeys' key (inventory @asset_id@, BulkUpdateInventory @AssetID@, @new_asset@) is
--     ZEROED, except a link's (its target item id); a request URL's @landmark_id=@ value is tokened
--     ('filterHttpUrlRelease'). Asset ids of what the world draws or plays (UDP object / avatar /
--     sound / animation traffic, texture / mesh / material URLs, the recorder's own HUDs) are kept.
--   Release limits: bytes past a layout's last field pass through; URL query strings other than
--   'releaseUrlTokenParams', LLSD map keys and LLSD binaries are not tokened; dropped no-layout sends
--   are inert in replay.
--
-- EXTRA HEADER (both flavours): byte 5 counts extra-header bytes after the message number. They
-- are skipped before the layout is read, and the datagram is written WITHOUT them (byte 5 = 0;
-- 'joinUdp'): the receiver skips them unread, so a replay reads the same message. A byte 5 that
-- runs past the datagram: Release drops it, Internal writes it with ids substituted only.
--
-- Pure: no IO. Clean-room: built from our own decoders in Viewer.UdpCircuit / PeopleProtocol /
-- ScriptPrompts and the public message template field order already quoted there.
module Viewer.NetCapPrivacy
  ( -- * State
    PrivState
  , emptyPrivState
  , psDropped, psRedacted, psBodiesCleared, psLearned
  , privacyOnFromEnvValue
    -- * Stand-ins
  , standInBytes, isStandIn, standInIndexOf, lookupStandIn
  , standInFirst, standInLast, standInFull, standInUser
  , uuidTextLower
    -- * Filters (one per record kind)
  , filterUdp
  , filterEqg
  , filterHttpUrl
  , filterHttpBody
    -- * Release recorder (Duet item 77): deny by default, kept text -> stable tokens
  , filterUdpRelease
  , filterEqgRelease
  , filterEqgReleaseM
  , filterHttpBodyRelease
  , releaseNoLayoutAllow
  , releaseLlsdKeepKeys
  , releaseGroupIdKeys
  , releaseEqgDropNames
  , releaseEqgAllowNames
  , psTokensIssued
  , psAssetsStripped
    -- * [ASSET-ID] own-inventory asset ids (12-21)
  , releaseAssetIdKeys
  , releaseUrlTokenParams
  , filterHttpUrlRelease
  , filterEqgReleaseWith
  , filterHttpBodyReleaseWith
  , psAssetIdsZeroed
    -- * Child-region records (both flavours)
  , childRecordNames
  , filterChildRecordWith
    -- * UDP framing helpers (also used by the selftest)
  , UdpParts(..), splitUdp, joinUdp
  , MsgNum(..), decodeMsgNum
    -- * Capture-file reader + offline scrubber
  , CapRec(..), parseCapture, renderRecord, scrubCapture
  ) where

import Control.Monad (foldM, guard)
import Data.Bits (testBit, shiftR, (.&.))
import Data.Char (toLower, isHexDigit, isUpper)
import Data.List (foldl', isPrefixOf)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V

import LLCommon.LLSD (LLSD(..))
import LLCommon.UUID (LLUUID(..))
import qualified LLCommon.LLSDSerialize as LLSDS
import LLMessage.ZeroCoding (zeroCodeEncode)
import LLMessage.PacketHeader (decodeAfterAcks, extraHeaderLen)

-- ============================================================
-- State
-- ============================================================

data PrivState = PrivState
  { psIds           :: !(Map.Map BS.ByteString Int)  -- real 16-byte id -> stand-in index (1-based)
  , psTexts         :: !(Map.Map BS.ByteString Int)  -- lower-case 36-char text form -> index
  , psPfx           :: !IntSet.IntSet                -- first two bytes of every learned id (scan prefilter)
  , psNext          :: !Int
  , psDropped       :: !Int   -- UDP records dropped because a text-carrying message would not parse
  , psRedacted      :: !Int   -- text / name values rewritten
  , psBodiesCleared :: !Int   -- LLSD-looking HTTP bodies that would not parse, written empty
  , psTokens        :: !(Map.Map BS.ByteString Int)  -- RELEASE only: kept text (UTF-8) -> token number
  , psNextTok       :: !Int
  , psAssetsStripped :: !Int  -- RELEASE only: asset HTTP bodies written empty
  , psAssetIdsZeroed :: !Int  -- RELEASE only: own-inventory asset ids zeroed ([ASSET-ID] 12-21)
  }

emptyPrivState :: PrivState
emptyPrivState = PrivState Map.empty Map.empty IntSet.empty 1 0 0 0 Map.empty 1 0 0

-- | Number of distinct text values replaced by a token (release filters only; 0 internally).
psTokensIssued :: PrivState -> Int
psTokensIssued st = psNextTok st - 1

-- | Number of distinct UUIDs that have a stand-in.
psLearned :: PrivState -> Int
psLearned st = psNext st - 1

-- | The filter is ON unless the env var says exactly "0" (opt-OUT, project rule: features ship
-- default-on). Any other value, or unset, keeps it on.
privacyOnFromEnvValue :: Maybe String -> Bool
privacyOnFromEnvValue (Just "0") = False
privacyOnFromEnvValue _          = True

-- ============================================================
-- Stand-ins
-- ============================================================

-- | b9b9b9b9-0000-4000-8000-<48-bit index>. Recognisable in a hex dump, never null, and the
-- 10-byte prefix makes 'isStandIn' exact so a stand-in is never itself learned (idempotent:
-- scrubbing an already-filtered capture changes nothing).
standInPrefix :: BS.ByteString
standInPrefix = BS.pack [0xB9, 0xB9, 0xB9, 0xB9, 0x00, 0x00, 0x40, 0x00, 0x80, 0x00]

standInBytes :: Int -> BS.ByteString
standInBytes k = standInPrefix <> BS.pack [ fromIntegral (k `shiftR` s) | s <- [40, 32, 24, 16, 8, 0] ]

isStandIn :: BS.ByteString -> Bool
isStandIn b = BS.length b == 16 && BS.take 10 b == standInPrefix

-- | Index of a stand-in, or Nothing if the bytes are not one.
standInIndexOf :: BS.ByteString -> Maybe Int
standInIndexOf b
  | isStandIn b = Just (BS.foldl' (\a w -> a * 256 + fromIntegral w) 0 (BS.drop 10 b))
  | otherwise   = Nothing

-- | Stand-in index of an id: a learned real id, or an id that already IS a stand-in (scrubbing an
-- already-filtered capture keeps "Avatar P0003" instead of turning it into "Avatar Unknown").
idIndex :: PrivState -> BS.ByteString -> Maybe Int
idIndex st b = case Map.lookup b (psIds st) of
  Just k  -> Just k
  Nothing -> standInIndexOf b

-- | The stand-in a real id has been given so far, if any.
lookupStandIn :: PrivState -> BS.ByteString -> Maybe BS.ByteString
lookupStandIn st b = standInBytes <$> Map.lookup b (psIds st)

pad4 :: Int -> String
pad4 k = let s = show k in replicate (4 - length s) '0' ++ s

-- | Stand-in names. Width is fixed below index 10000, so a name's byte length does not depend
-- on which avatar it stands for.
standInFirst :: Maybe Int -> String
standInFirst _ = "Avatar"

standInLast :: Maybe Int -> String
standInLast (Just k) = 'P' : pad4 k
standInLast Nothing  = "Unknown"

standInFull :: Maybe Int -> String
standInFull mk = standInFirst mk ++ " " ++ standInLast mk

standInUser :: Maybe Int -> String
standInUser mk = map toLower (standInFirst mk ++ "." ++ standInLast mk)

-- ============================================================
-- UUID text / learning / substitution
-- ============================================================

uuidTextLower :: BS.ByteString -> BS.ByteString
uuidTextLower b = BS8.pack (go 0 (BS.unpack b))
  where
    go :: Int -> [Word8] -> String
    go _ [] = []
    go i (w : ws) = dash i ++ [hex (w `shiftR` 4), hex (w .&. 15)] ++ go (i + 1) ws
    dash i = if i == 4 || i == 6 || i == 8 || i == 10 then "-" else ""
    hex n = "0123456789abcdef" !! fromIntegral n

-- | 36-char dashed hex -> 16 bytes.
uuidFromText :: BS.ByteString -> Maybe BS.ByteString
uuidFromText t
  | BS.length t /= 36 = Nothing
  | any (\i -> BS8.index t i /= '-') [8, 13, 18, 23] = Nothing
  | not (BS8.all isHexDigit hexs) || BS.length hexs /= 32 = Nothing
  | otherwise = Just (BS.pack [ fromIntegral (hv (BS8.index hexs (2 * i)) * 16 + hv (BS8.index hexs (2 * i + 1))) | i <- [0 .. 15] ])
  where
    hexs = BS8.filter (/= '-') t
    hv c | c >= '0' && c <= '9' = fromEnum c - 48
         | c >= 'a' && c <= 'f' = fromEnum c - 87
         | otherwise            = fromEnum c - 55

learn :: BS.ByteString -> PrivState -> PrivState
learn b st
  | BS.length b /= 16           = st
  | BS.all (== 0) b             = st   -- null UUID means "none"; it stays null
  | isStandIn b                 = st
  | Map.member b (psIds st)     = st
  | otherwise =
      -- BS.copy: b is usually a 16-byte slice of the packet or body being filtered (the
      -- fixed-id parser, the TLearnAt offsets, LLSD ids). Kept as a Map key as-is, it would
      -- pin that whole buffer for the rest of the capture (the 10-27 heap-creep class).
      -- One 16-byte copy per NEW id only; lookups keep using slices.
      let k  = psNext st
          b' = BS.copy b
      in st { psIds   = Map.insert b' k (psIds st)
            , psTexts = Map.insert (uuidTextLower b') k (psTexts st)
            , psPfx   = IntSet.insert (pfx2 b' 0) (psPfx st)
            , psNext  = k + 1
            }

learnText :: BS.ByteString -> PrivState -> PrivState
learnText t st = maybe st (`learn` st) (uuidFromText t)

pfx2 :: BS.ByteString -> Int -> Int
pfx2 bs i = fromIntegral (BSU.unsafeIndex bs i) * 256 + fromIntegral (BSU.unsafeIndex bs (i + 1))
{-# INLINE pfx2 #-}

-- | Replace every learned id, binary form then text form.
subst :: PrivState -> BS.ByteString -> BS.ByteString
subst st bs
  | Map.null (psIds st) = bs
  | otherwise           = substText st (substBin st bs)

substBin :: PrivState -> BS.ByteString -> BS.ByteString
substBin st bs = splice bs 16 hits
  where
    n = BS.length bs
    hits = go 0
    go !i
      | i + 16 > n = []
      | IntSet.member (pfx2 bs i) (psPfx st)
      , Just k <- Map.lookup (BS.take 16 (BS.drop i bs)) (psIds st)
      = (i, standInBytes k) : go (i + 16)
      | otherwise = go (i + 1)

substText :: PrivState -> BS.ByteString -> BS.ByteString
substText st bs = splice bs 36 hits
  where
    n = BS.length bs
    dashAt i = BSU.unsafeIndex bs i == 45
    hits = go 0
    go !i
      | i + 36 > n = []
      | dashAt (i + 8) && dashAt (i + 13) && dashAt (i + 18) && dashAt (i + 23)
      , let w = BS.take 36 (BS.drop i bs)
      , Just k <- Map.lookup (BS8.map toLower w) (psTexts st)
      = let rep = uuidTextLower (standInBytes k)
            rep' = if BS8.any isUpper w then BS8.map toUpperHex rep else rep
        in (i, rep') : go (i + 36)
      | otherwise = go (i + 1)
    toUpperHex c = if c >= 'a' && c <= 'f' then toEnum (fromEnum c - 32) else c

-- | Replace fixed-width windows at the given offsets (non-overlapping, ascending).
splice :: BS.ByteString -> Int -> [(Int, BS.ByteString)] -> BS.ByteString
splice bs _ [] = bs
splice bs w hits = LBS.toStrict (B.toLazyByteString (go 0 hits))
  where
    go p [] = B.byteString (BS.drop p bs)
    go p ((i, r) : rest) = B.byteString (BS.take (i - p) (BS.drop p bs)) <> B.byteString r <> go (i + w) rest

substString :: PrivState -> String -> String
substString st s
  | Map.null (psIds st) || length s < 36 = s
  | otherwise =
      let b  = TE.encodeUtf8 (T.pack s)
          b' = substText st b
      in if b' == b then s else T.unpack (TE.decodeUtf8With TEE.lenientDecode b')

-- ============================================================
-- UDP framing
-- ============================================================

-- | A datagram split the way 'Viewer.UdpCircuit.handlePacket' splits it: appended acks off the
-- end of the RAW packet, then zero-decode, then the 6-byte header, then the extra header that
-- byte 5 counts after the message number ('LLMessage.PacketHeader.decodeAfterAcks', the same
-- function the receive path calls).
data UdpParts = UdpParts
  { upFlags   :: !Word8
  , upHeader  :: !BS.ByteString   -- 6 bytes, never zero-coded
  , upBody    :: !BS.ByteString   -- decoded: message number + payload (extra header taken out)
  , upExtra   :: !(Maybe BS.ByteString)
      -- ^ the extra header taken out of upBody ("" when byte 5 is 0). Nothing: byte 5 runs past
      --   the datagram (the receiver drops it); upBody is then every decoded byte after the header.
  , upAckTail :: !BS.ByteString   -- raw appended-ack bytes incl. the count byte ("" if none)
  }

splitUdp :: BS.ByteString -> Maybe UdpParts
splitUdp raw
  | BS.length raw < 6 = Nothing
  | otherwise =
      let flags = BS.index raw 0
          (stripped, ackTail) = splitAcks flags raw
          hdr = BS.take 6 raw
      in Just $ case decodeAfterAcks flags (extraHeaderLen raw) stripped of
           Right (extra, body) -> UdpParts flags hdr body (Just extra) ackTail
           Left _ -> UdpParts flags hdr (either (const BS.empty) snd (decodeAfterAcks flags 0 stripped))
                              Nothing ackTail

-- | True when 'splitUdp' took a non-empty extra header out of the body.
upExtraTaken :: UdpParts -> Bool
upExtraTaken p = maybe False (not . BS.null) (upExtra p)

-- | Same arithmetic as UdpCircuit.stripAppendedAcks / NetworkReplay.stripAcks.
splitAcks :: Word8 -> BS.ByteString -> (BS.ByteString, BS.ByteString)
splitAcks flags pkt
  | (flags .&. 0x10) == 0 = (pkt, BS.empty)
  | BS.length pkt < 7     = (pkt, BS.empty)
  | otherwise =
      let len = BS.length pkt
          ackCount = fromIntegral (BS.index pkt (len - 1)) :: Int
          ackStart = len - 1 - ackCount * 4
      in if ackStart < 6 then (pkt, BS.empty) else BS.splitAt ackStart pkt

-- | Put a (filtered) body back into its datagram. A datagram whose extra header was taken out is
-- written WITHOUT it (byte 5 = 0): the filter never writes bytes it did not parse there, and the
-- receiver skips them unread, so the message a replay reads is the same.
joinUdp :: UdpParts -> BS.ByteString -> BS.ByteString
joinUdp p body =
  let hdr = if upExtraTaken p then BS.take 5 (upHeader p) <> BS.singleton 0 else upHeader p
      pkt = hdr <> body
      enc = if testBit (upFlags p) 7 then zeroCodeEncode pkt else pkt
  in enc <> upAckTail p

data MsgNum = High !Int | Medium !Int | Low !Int
  deriving (Eq, Ord, Show)

-- | Message number and its width in bytes (1 / 2 / 4), as in UdpCircuit.dispatchMessage.
decodeMsgNum :: BS.ByteString -> Maybe (MsgNum, Int)
decodeMsgNum b
  | BS.null b = Nothing
  | b0 /= 0xFF = Just (High b0, 1)
  | BS.length b < 2 = Nothing
  | b1 /= 0xFF = Just (Medium b1, 2)
  | BS.length b < 4 = Nothing
  | otherwise = Just (Low (b2 * 256 + b3), 4)
  where
    b0 = fromIntegral (BS.index b 0)
    b1 = fromIntegral (BS.index b 1)
    b2 = fromIntegral (BS.index b 2)
    b3 = fromIntegral (BS.index b 3)

-- ============================================================
-- Message layouts (field order from our own decoders, see each comment)
-- ============================================================

data F = FU8 | FFix !Int | FId !IdRole | FV1 !TxtRole | FV2 !TxtRole
-- | IdLearnRel: learned by the RELEASE filters only (a group id). [GROUP-ID] 2026-12-19 (lane-SUITE; Envy's
-- 23:3x ruling on the privacy paper, change #1): a group id resolves publicly to a group name, so a
-- recording that keeps them shows whose groups were around (and, in AgentGroupDataUpdate, the recorder's
-- own memberships). The internal filter keeps them as before (fleet recordings unchanged; it is also
-- the selftest's NEG = the pre-fix path).
data IdRole = IdLearn | IdLearnIfU8 !Int !Word8 | IdLearnRel
data TxtRole
  = TKeep
  | TBlank                 -- chat / IM / free text -> empty
  | TFirst !Ref | TLast !Ref | TFull !Ref
  | TChatFrom !Int !Int    -- ChatFromSimulator FromName: (SourceID field, SourceType field)
  | TNameFixed             -- a name with no id beside it -> "Avatar"
  | TNameValue !Ref        -- ObjectUpdate NameValue blob: FirstName / LastName / Title lines
  | TLearnAt !Int          -- opaque blob carrying an agent id at a fixed offset (compressed OwnerID)
  -- Duet item 77. Internally these three behave EXACTLY like TKeep / TLearnAt 68, so the internal
  -- filter's output is unchanged; only the release filters treat them differently.
  | TText                  -- person-writable text the internal filter keeps (release: stable token)
  | THover                 -- ObjectUpdate hover text (release: empty; a token would draw over prims)
  | TObjBlob               -- ObjectUpdateCompressed data blob (release: parsed + rewritten, or dropped)
data Ref = Same !Int | Abs !Int !Int   -- field in the same instance / (block, field) of the block's first instance
data Blk = One [F] | Many [F]

-- | Which recorder a filter runs for. The *Release filters are called by the capture-only build's
-- writer (Viewer.NetworkCapture writerFilter*, chosen at compile time: BG_CAPTURE without
-- BG_DEV_TOOLS; 2026-12-19) and by the stripped release copy (tools/release_recorder). There is no
-- run-time switch.
data Mode = Internal | Release
  deriving Eq

isSensitiveRoleIn :: Mode -> TxtRole -> Bool
isSensitiveRoleIn mode r = case r of
  TKeep      -> False
  TLearnAt _ -> False
  TText      -> mode == Release
  THover     -> mode == Release
  TObjBlob   -> mode == Release
  _          -> True

layoutSensitiveIn :: Mode -> [Blk] -> Bool
layoutSensitiveIn mode = any (any sens . fields)
  where
    fields (One fs)  = fs
    fields (Many fs) = fs
    sens (FV1 r) = isSensitiveRoleIn mode r
    sens (FV2 r) = isSensitiveRoleIn mode r
    sens _       = False

idL :: F
idL = FId IdLearn

-- | A group id: learned (and so swapped everywhere) by the release filters only.
gidL :: F
gidL = FId IdLearnRel

fix16 :: F
fix16 = FFix 16

layoutFor :: MsgNum -> Maybe [Blk]
layoutFor mn = case mn of
  -- ChatFromSimulator: FromName V1, SourceID, OwnerID, SourceType, ChatType, Audible, Position, Message V2
  Low 139 -> Just [One [FV1 (TChatFrom 1 3), FId (IdLearnIfU8 3 1), idL, FU8, FU8, FU8, FFix 12, FV2 TBlank]]
  -- [SESSION-ID] 2026-12-19 (lane-SUITE; Envy GO 23:1x): the SessionID is a live credential while the
  -- session runs. Every kept message that carries it LEARNS it (idL), so it is swapped for a stand-in
  -- wherever it occurs, in every record (sealG2b: clear in 1705 AgentUpdate sends). Both modes.
  -- ChatFromViewer: AgentData{AgentID, SessionID}, ChatData{Message V2, Type, Channel}
  Low 80  -> Just [One [idL, idL], One [FV2 TBlank, FU8, FFix 4]]
  -- ImprovedInstantMessage (both directions): AgentData{AgentID, SessionID}, MessageBlock{FromGroup,
  -- ToAgentID, ParentEstateID, RegionID, Position, Offline, Dialog, ID, Timestamp, FromAgentName V1,
  -- Message V2, BinaryBucket V2}. ID is learned too: a person-to-person session id is the XOR of the two
  -- agent ids, so leaving it would let anyone who knows one agent recover the other.
  -- [DUET-153 row 2] 2026-12-20 (lane-SUITE; Envy GO): then EstateBlock{EstateID} and MetaData[Data V2].
  -- The metadata blob is opaque to the template, so it is EMPTIED (it was written as is). MetaData is a
  -- Variable block: a count byte, then 0..n entries; an absent EstateBlock / MetaData still parses.
  Low 254 -> Just [ One [idL, idL]
                  , One [FU8, idL, FFix 4, fix16, FFix 12, FU8, FU8, idL, FFix 4
                        , FV1 (TFull (Abs 0 0)), FV2 TBlank, FV2 TBlank]
                  , One [FFix 4]
                  , Many [FV2 TBlank] ]
  -- UUIDNameRequest / UUIDNameReply
  Low 235 -> Just [Many [idL]]
  Low 236 -> Just [Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0))]]
  -- AgentDataUpdate: AgentID, FirstName, LastName, GroupTitle, ActiveGroupID, GroupPowers, GroupName
  -- [GROUP-ID] 12-19: ActiveGroupID here and GroupID in ObjectPropertiesFamily / ObjectProperties = gidL.
  Low 387 -> Just [One [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0)), FV1 TBlank, gidL, FFix 8, FV1 TText]]
  -- AvatarPropertiesReply: {AgentID, AvatarID}, {ImageID, FLImageID, PartnerID, AboutText V2,
  -- FLAboutText V1, BornOn V1, ProfileURL V1, CharterMember V1, Flags}. [PROFILE-IMAGES] 2026-12-20: release
  -- DROPS it ('releaseUdpDropTypes'): ImageID / FLImageID are fix16 (profile photo, real-life photo).
  Low 171 -> Just [ One [idL, idL]
                  , One [fix16, fix16, idL, FV2 TBlank, FV1 TBlank, FV1 TText, FV1 TBlank, FV1 TText, FFix 4] ]
  -- AvatarPickerRequest {AgentID, SessionID, QueryID} / AvatarPickerReply (the typed search text is a name)
  Low 26  -> Just [One [idL, idL, fix16], One [FV1 TBlank]]
  Low 28  -> Just [One [idL, fix16], Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0))]]
  -- DirFindQuery (typed people search) / DirPeopleReply (PeopleProtocol.decodePeopleReply)
  Low 31  -> Just [One [idL, idL], One [fix16, FV1 TBlank, FFix 4, FFix 4]]   -- AgentData{AgentID, SessionID}
  Low 36  -> Just [ One [idL], One [fix16]
                  , Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0)), FV1 TText, FU8, FFix 4] ]
  -- GroupMembersReply: AgentID, {GroupID, RequestID, MemberCount}, [AgentID, Contribution, OnlineStatus V1,
  -- AgentPowers, Title V1, IsOwner]. [GROUP-ID M1] release DROPS it ('releaseUdpDropTypes'); its GroupID is
  -- gidL so the drop learns it first.
  Low 367 -> Just [One [idL], One [gidL, fix16, FFix 4], Many [idL, FFix 4, FV1 TText, FFix 8, FV1 TBlank, FU8]]
  -- ScriptDialog: {ObjectID, FirstName, LastName, ObjectName, Message V2, ChatChannel, ImageID},
  -- [ButtonLabel], [OwnerID]
  Low 190 -> Just [ One [fix16, FV1 (TFirst (Abs 2 0)), FV1 (TLast (Abs 2 0)), FV1 TText, FV2 TBlank, FFix 4, fix16]
                  , Many [FV1 TText], Many [idL] ]
  -- LoadURL (ScriptPrompts.parseLoadURL): ObjectName, ObjectID, OwnerID, OwnerIsGroup, Message, URL
  Low 194 -> Just [One [FV1 TText, fix16, idL, FU8, FV1 TBlank, FV1 TText]]
  -- ScriptQuestion: TaskID, ItemID, ObjectName, ObjectOwner (a NAME, no id), Questions, then
  -- Experience{ExperienceID}. [DUET-153 row 4] 2026-12-20 (lane-SUITE; Envy GO): the experience id is
  -- LEARNED (swapped everywhere): replay needs nothing from it, and its public page names the owner, a
  -- person or a group. An absent Experience block still parses.
  Low 188 -> Just [One [fix16, fix16, FV1 TText, FV1 TNameFixed, FFix 4], One [idL]]
  -- GroupNoticesListReply: {AgentID, GroupID}, [NoticeID, Timestamp, FromName V2, Subject V2, HasAttachment, AssetType]
  -- [GROUP-ID M1] release DROPS it ('releaseUdpDropTypes'); GroupID gidL, learned before the drop.
  Low 59  -> Just [One [idL, gidL], Many [fix16, FFix 4, FV2 TNameFixed, FV2 TBlank, FU8, FU8]]
  -- Online / OfflineNotification: [AgentID]
  Low 322 -> Just [Many [idL]]
  Low 323 -> Just [Many [idL]]
  -- Learn-only messages (no text): failure to parse never drops these.
  Low 250 -> Just [One [idL, idL]]            -- AgentMovementComplete: AgentData{AgentID, SessionID}
  Low 249 -> Just [One [idL, idL]]            -- CompleteAgentMovement (send): AgentID, SessionID, CircuitCode
  Low 3   -> Just [One [FFix 4, idL, idL]]    -- UseCircuitCode (send): Code, SessionID, ID
  Low 158 -> Just [One [idL]]                 -- AvatarAppearance: Sender.ID first
  High 20 -> Just [One [idL]]                 -- AvatarAnimation: Sender.ID first
  High 4  -> Just [One [idL, idL]]            -- AgentUpdate (send): AgentID, SessionID
  -- [TP-AGENTID] 2026-12-20 (lane-SUITE; Duet item 147 Lean model counterexamples, Envy GO): these two had no
  -- layout (they were on 'releaseNoLayoutAllow'), so their AgentID (the recorder's own) was written clear
  -- unless an EARLIER record had taught it. Learn-only, both modes: the AgentID is learned and swapped, the rest
  -- stays raw (TeleportFinish's seed capability URL included: replay needs it). A payload too short for the
  -- AgentID does not parse: Release drops it (FAIL-CLOSED R4).
  Low 69  -> Just [One [idL]]                 -- TeleportFinish: Info{AgentID, LocationID, SimIP, SimPort, ...}
  Low 64  -> Just [One [idL]]                 -- TeleportLocal: Info{AgentID, LocationID, Position, LookAt, ...}
  -- [SESSION-ID] these two had no layout (they were on 'releaseNoLayoutAllow'); both start with
  -- AgentData{AgentID, SessionID}. RegionHandshakeReply (send): + RegionInfo{Flags}. LogoutReply:
  -- + [InventoryData{ItemID}].
  Low 149 -> Just [One [idL, idL], One [FFix 4]]
  Low 253 -> Just [One [idL, idL], Many [fix16]]
  -- CoarseLocationUpdate: [X,Y,Z], {You, Prey}, [AgentID]
  Medium 6  -> Just [Many [FU8, FU8, FU8], One [FFix 4], Many [idL]]
  -- ObjectPropertiesFamily: RequestFlags, ObjectID, OwnerID, GroupID, 5 masks, OwnershipCost, SaleType,
  -- SalePrice, Category, LastOwnerID, Name, Description
  Medium 10 -> Just [One [FFix 4, fix16, idL, gidL, FFix 20, FFix 4, FU8, FFix 4, FFix 4, idL, FV1 TText, FV1 TText]]
  -- ObjectProperties (template order; not decoded by the viewer, learn-only)
  Medium 9  -> Just [Many [ fix16, idL, idL, gidL, FFix 8, FFix 20, FFix 4, FU8, FFix 4, FU8, FU8, FU8, FFix 4
                          , FFix 2, fix16, fix16, fix16, idL, FV1 TText, FV1 TText, FV1 TText, FV1 TText, FV1 TKeep ]]
  -- AttachedSound: SoundID, ObjectID, OwnerID, Gain, Flags
  Medium 13 -> Just [One [fix16, fix16, idL, FFix 4, FU8]]
  -- SoundTrigger: SoundID, OwnerID, ...
  High 29 -> Just [One [fix16, idL]]
  -- ObjectUpdate (UdpCircuit.parseOneObjectBlockTol): an avatar (PCode 47) carries its legacy name in
  -- NameValue; every prim carries OwnerID.
  High 12 -> Just [ One [FFix 8, FFix 2]
                  , Many [ FFix 4, FU8, FId (IdLearnIfU8 4 47), FFix 4, FU8, FU8, FU8, FFix 12, FV1 TKeep
                         , FFix 4, FFix 4, FFix 23, FV2 TKeep, FV1 TKeep, FV2 (TNameValue (Same 2)), FV2 TKeep
                         , FV1 THover, FFix 4, FV1 TText, FV1 TKeep, FV1 TKeep
                         , fix16, idL, FFix 4, FU8, FFix 4, FU8, FFix 12, FFix 12 ] ]
  -- ObjectUpdateCompressed: blob carries OwnerID at bytes 68..83
  High 13 -> Just [One [FFix 8, FFix 2], Many [FFix 4, FV2 TObjBlob]]
  -- RegionHandshake, PARTIAL (learn-only): RegionInfo{RegionFlags, SimAccess, SimName V1, SimOwner, ...};
  -- the bytes past SimOwner are the raw tail, kept as they are. SimOwner is the estate owner, a PERSON
  -- on a private estate. [RELEASE-FILTER B2] 2026-12-19 (DEVTOOLS RELFILTER_REVIEW_a48e659c5): it had
  -- no layout, so it was never learned and stayed clear unless another message taught it. Both modes.
  Low 148 -> Just [One [FFix 4, FU8, FV1 TKeep, idL]]
  _ -> Nothing

-- ============================================================
-- Generic block parser / serializer
-- ============================================================

data Val = VU8 !Word8 | VFix !BS.ByteString | VVar1 !BS.ByteString | VVar2 !BS.ByteString

data PBlk = PBlk !Bool [[Val]]   -- isMany, instances

isVarF :: F -> Bool
isVarF (FV1 _) = True
isVarF (FV2 _) = True
isVarF _       = False

-- | Parse a payload. Trailing bytes the layout does not describe are returned raw (newer template
-- fields, Experience blocks, ...). Trailing BLOCKS absent from the payload are simply absent. The
-- final instance of the final block may end early inside a run of FIXED fields (the ObjectUpdate
-- short tail, UdpCircuit 'parseOneObjectBlockTol'); the short remainder is then the raw tail.
parseLayout :: [Blk] -> BS.ByteString -> Maybe ([PBlk], BS.ByteString)
parseLayout blks0 inp0 = goB blks0 inp0 []
  where
    goB [] rest acc = Just (reverse acc, rest)
    goB (b : bs) rest acc
      | BS.null rest = Just (reverse acc, rest)
      | otherwise = case b of
          One fs -> case inst fs rest (null bs) of
            Nothing -> Nothing
            Just (vs, rest', short)
              | short     -> Just (reverse (PBlk False [vs] : acc), rest')
              | otherwise -> goB bs rest' (PBlk False [vs] : acc)
          Many fs ->
            let cnt = fromIntegral (BS.index rest 0) :: Int
            in goI fs cnt (BS.drop 1 rest) [] (null bs) >>= \(insts, rest', short) ->
                 if short then Just (reverse (PBlk True insts : acc), rest')
                          else goB bs rest' (PBlk True insts : acc)
    goI _ 0 rest acc _ = Just (reverse acc, rest, False)
    goI fs n rest acc lastBlk = case inst fs rest (lastBlk && n == 1) of
      Nothing -> Nothing
      Just (vs, rest', short)
        | short     -> Just (reverse (vs : acc), rest', True)
        | otherwise -> goI fs (n - 1) rest' (vs : acc) lastBlk
    -- returns (values, remaining input, endedShort)
    inst fs inp mayShort = go fs inp []
      where
        go [] r acc = Just (reverse acc, r, False)
        go (f : more) r acc =
          let short = if mayShort && not (any isVarF (f : more)) then Just (reverse acc, r, True) else Nothing
              need k = BS.length r >= k
          in case f of
            FU8      -> if need 1  then go more (BS.drop 1 r) (VU8 (BS.index r 0) : acc) else short
            FFix k   -> if need k  then go more (BS.drop k r) (VFix (BS.take k r) : acc) else short
            FId _    -> if need 16 then go more (BS.drop 16 r) (VFix (BS.take 16 r) : acc) else short
            FV1 _    -> if need 1 then let l = fromIntegral (BS.index r 0)
                                       in if need (1 + l) then go more (BS.drop (1 + l) r) (VVar1 (BS.take l (BS.drop 1 r)) : acc) else Nothing
                        else Nothing
            FV2 _    -> if need 2 then let l = fromIntegral (BS.index r 0) + 256 * fromIntegral (BS.index r 1)
                                       in if need (2 + l) then go more (BS.drop (2 + l) r) (VVar2 (BS.take l (BS.drop 2 r)) : acc) else Nothing
                        else Nothing

serLayout :: [PBlk] -> BS.ByteString -> BS.ByteString
serLayout pbs tl = LBS.toStrict (B.toLazyByteString (foldMap blk pbs <> B.byteString tl))
  where
    blk (PBlk many insts) = (if many then B.word8 (fromIntegral (length insts)) else mempty) <> foldMap (foldMap val) insts
    val (VU8 w)   = B.word8 w
    val (VFix b)  = B.byteString b
    val (VVar1 b) = B.word8 (fromIntegral (BS.length b)) <> B.byteString b
    val (VVar2 b) = B.word16LE (fromIntegral (BS.length b)) <> B.byteString b

blkFields :: Blk -> [F]
blkFields (One fs)  = fs
blkFields (Many fs) = fs

valBytes :: Val -> BS.ByteString
valBytes (VU8 w)   = BS.singleton w
valBytes (VFix b)  = b
valBytes (VVar1 b) = b
valBytes (VVar2 b) = b

atIx :: Int -> [a] -> Maybe a
atIx i xs = case drop i xs of
  (x : _) | i >= 0 -> Just x
  _                -> Nothing

learnParsed :: Mode -> [Blk] -> [PBlk] -> PrivState -> PrivState
learnParsed mode blks pbs st0 = foldl' blkL st0 (zip blks pbs)
  where
    blkL st (b, PBlk _ insts) = foldl' (instL (blkFields b)) st insts
    instL fs st vs = foldl' (fieldL vs) st (zip fs vs)
    fieldL vs st (f, v) = case (f, v) of
      (FId IdLearn, VFix b) -> learn b st
      (FId IdLearnRel, VFix b) | mode == Release -> learn b st
      (FId (IdLearnIfU8 j w), VFix b) | Just (VU8 w') <- atIx j vs, w' == w -> learn b st
      (FV1 (TLearnAt off), VVar1 b) | BS.length b >= off + 16 -> learn (BS.take 16 (BS.drop off b)) st
      (FV2 (TLearnAt off), VVar2 b) | BS.length b >= off + 16 -> learn (BS.take 16 (BS.drop off b)) st
      (FV2 TObjBlob, VVar2 b) | BS.length b >= 84 -> learn (BS.take 16 (BS.drop 68 b)) st   -- = TLearnAt 68
      _ -> st

-- | Rewrite text fields. Returns the new blocks and how many values changed.
rewriteParsed :: PrivState -> [Blk] -> [PBlk] -> ([PBlk], Int)
rewriteParsed st blks pbs = case rewriteParsedIn Internal st blks pbs of
  Just (_, out, n) -> (out, n)
  Nothing          -> (pbs, 0)   -- unreachable: the internal rewrite never fails

-- | Mode-aware rewrite. The state is threaded field by field in record order, so a release token
-- number depends only on the capture (internally the state never changes). Release may FAIL
-- (Nothing) when an ObjectUpdateCompressed blob does not parse; the caller then drops the record.
rewriteParsedIn :: Mode -> PrivState -> [Blk] -> [PBlk] -> Maybe (PrivState, [PBlk], Int)
rewriteParsedIn mode st0 blks pbs = do
  (stF, outRev) <- foldM blkR (st0, []) (zip blks pbs)
  let out = reverse outRev
      changed = length [ () | (PBlk _ i0, PBlk _ i1) <- zip pbs out
                            , (v0, v1) <- zip (concat i0) (concat i1), valBytes v0 /= valBytes v1 ]
  pure (stF, out ++ drop (length out) pbs, changed)
  where
    blkR (st, acc) (b, PBlk m insts) = do
      (st', isRev) <- foldM (\(s, a) vs -> fmap (\(s', vs') -> (s', vs' : a)) (instR (blkFields b) s vs)) (st, []) insts
      pure (st', PBlk m (reverse isRev) : acc)
    instR fs st vs = do
      (st', vsRev) <- foldM (\(s, a) (f, v) -> fmap (\(s', v') -> (s', v' : a)) (fieldR vs s f v)) (st, []) (zip (fs ++ repeat FU8) vs)
      pure (st', reverse vsRev)
    firstInst bi = case atIx bi pbs of
      Just (PBlk _ (i0 : _)) -> Just i0
      _                      -> Nothing
    resolve vs (Same j)  = atIx j vs >>= fixB
    resolve _  (Abs bi j) = firstInst bi >>= atIx j >>= fixB
    fixB (VFix b) = Just b
    fixB _        = Nothing
    fieldR vs s f v = case f of
      FV1 r -> onVar VVar1 r vs s v
      FV2 r -> onVar VVar2 r vs s v
      _     -> Just (s, v)
    onVar mk r vs s v =
      let orig = valBytes v
          idxOf mb = mb >>= \b -> if BS.all (== 0) b then Nothing else idIndex s b
          same x = Just (s, x)
          name t = same (mk (nameVar orig t))
          rel = mode == Release
      in case r of
        TKeep      -> same v
        TLearnAt _ -> same v
        TText    | rel       -> let (s', t) = tokenVar s orig in Just (s', mk t)
                 | otherwise -> same v
        THover   | rel       -> same (mk (blankVar orig))
                 | otherwise -> same v
        TObjBlob | rel       -> fmap (fmap mk) (rewriteObjBlob s orig)
                 | otherwise -> same v
        TBlank     -> same (mk (blankVar orig))
        TFirst ref -> name (standInFirst (idxOf (resolve vs ref)))
        TLast ref  -> name (standInLast  (idxOf (resolve vs ref)))
        TFull ref  -> name (standInFull  (idxOf (resolve vs ref)))
        TNameFixed -> name "Avatar"
        TChatFrom si ti ->
          let isAgent = case atIx ti vs of { Just (VU8 1) -> True; _ -> False }
          in if isAgent then name (standInFull (idxOf (resolve vs (Same si)))) else name "Object"
        TNameValue ref -> same (mk (rewriteNameValue mode (idxOf (resolve vs ref)) orig))

-- | RELEASE: a text value -> its stable per-capture token @txt#N@, keeping the NUL convention.
-- The same text gets the same token for the whole capture (UDP and LLSD share the table), so
-- equality, list rows and UI layout still replay. No hash of the text is ever written. Empty
-- text stays empty.
tokenVar :: PrivState -> BS.ByteString -> (PrivState, BS.ByteString)
tokenVar st orig
  | BS.null core = (st, orig)
  | otherwise    = let (st', t) = tokenOf st core in (st', nameVar orig t)
  where core = fst (BS.spanEnd (== 0) orig)

tokenOf :: PrivState -> BS.ByteString -> (PrivState, String)
tokenOf st core = case Map.lookup core (psTokens st) of
  Just k  -> (st, tokenText k)
  Nothing -> let k = psNextTok st
             in (st { psTokens = Map.insert core k (psTokens st), psNextTok = k + 1 }, tokenText k)

tokenText :: Int -> String
tokenText k = "txt#" ++ show k

-- | RELEASE: rewrite one ObjectUpdateCompressed data blob. Offsets follow OUR decoder,
-- Viewer.UdpCircuit.parseCompressedBlob (master 66a563b03 :3615-3791): 84 fixed bytes (FullID ..
-- OwnerID; PCode at 20, SpecialCode flags at 64), then by flag bit: 7 AngularVelocity 12, 5 ParentID
-- 4, 1 tree byte else 0 ScratchPad Var1, 2 Text NUL-string + TextColor 4, 9 MediaURL NUL-string,
-- 3 particles 86, ExtraParams (count, then [type 2, size 4, data]), 4 Sound 25, 8 NameValue
-- NUL-string, then the binary tail (path 16 + profile 7 + TextureEntry U32-length ...) unchanged.
-- Hover text -> empty, MediaURL -> token, NameValue -> stand-in names ('rewriteNameValue'; an
-- avatar's FullID is learned first, as the full ObjectUpdate does). STRICTER than the decoder:
-- anything that does not fit is Nothing, and the record is dropped (fail closed).
rewriteObjBlob :: PrivState -> BS.ByteString -> Maybe (PrivState, BS.ByteString)
rewriteObjBlob st0 b = do
  guard (len >= 84)
  let flags  = u32At 64
      bit    = testBit flags
      fullId = BS.take 16 b
      st1    = if BS.index b 20 == 47 then learn fullId st0 else st0
  off1 <- fixedIf (bit 7) 12 84
  off2 <- fixedIf (bit 5) 4 off1
  off3 <- if bit 1 then fixedIf True 1 off2 else if bit 0 then var1 off2 else pure off2
  (textOut, off4) <-
    if bit 2 then do e <- nulEnd off3
                     guard (len >= e + 4)
                     pure (blankVar (slice off3 (e - off3)) <> slice e 4, e + 4)
             else pure (BS.empty, off3)
  (st2, urlOut, off5) <-
    if bit 9 then do e <- nulEnd off4
                     let (s', t) = tokenVar st1 (slice off4 (e - off4))
                     pure (s', t, e)
             else pure (st1, BS.empty, off4)
  off6 <- fixedIf (bit 3) 86 off5
  guard (len > off6)
  off7 <- extraParams (off6 + 1) (fromIntegral (BS.index b off6) :: Int)
  off8 <- fixedIf (bit 4) 25 off7
  (nvOut, off9) <-
    if bit 8 then do e <- nulEnd off8
                     let ix = if BS.all (== 0) fullId then Nothing else idIndex st2 fullId
                     pure (rewriteNameValue Release ix (slice off8 (e - off8)), e)
             else pure (BS.empty, off8)
  guard (len >= off9 + 27)
  let teLen = fromIntegral (u32At (off9 + 23)) :: Int
  guard (len >= off9 + 27 + teLen)
  pure (st2, BS.concat [ BS.take off3 b, textOut, urlOut, slice off5 (off8 - off5), nvOut, BS.drop off9 b ])
  where
    len = BS.length b
    slice o n = BS.take n (BS.drop o b)
    u32At :: Int -> Word32
    u32At o = foldr (\i a -> a * 256 + fromIntegral (BS.index b (o + i))) 0 [0 .. 3]
    fixedIf c n o = if c then guard (len >= o + n) >> pure (o + n) else pure o
    var1 o = do guard (len > o)
                let n = fromIntegral (BS.index b o) :: Int
                guard (len >= o + 1 + n)
                pure (o + 1 + n)
    nulEnd o = fmap (\i -> o + i + 1) (BS.elemIndex 0 (BS.drop o b))
    extraParams o n
      | n <= 0    = pure o
      | otherwise = do guard (len >= o + 6)
                       let sz = fromIntegral (u32At (o + 2)) :: Int
                       guard (len >= o + 6 + sz)
                       extraParams (o + 6 + sz) (n - 1)

-- | Empty a text field, keeping a NUL terminator if the original had one.
blankVar :: BS.ByteString -> BS.ByteString
blankVar orig
  | BS.null orig        = orig
  | BS.last orig == 0   = BS.singleton 0
  | otherwise           = BS.empty

-- | Replace a name field's text, keeping the NUL convention. An empty field stays empty.
nameVar :: BS.ByteString -> String -> BS.ByteString
nameVar orig s
  | BS.null orig      = orig
  | BS.last orig == 0 = BS8.pack s <> BS.singleton 0
  | otherwise         = BS8.pack s

-- | NameValue lines are @Name TYPE CLASS SENDTO value@, separated by newlines, NUL-terminated.
-- FirstName / LastName get the stand-in, DisplayName the full stand-in, Title is emptied; every other
-- line is untouched. A FirstName / LastName / DisplayName / Title line too short to have a value is
-- rewritten whole (fail closed).
-- [G4] 2026-12-19 (lane-SUITE, sealG2 real recording): the sim sends @DisplayName STRING RW DS <name>@
-- ahead of FirstName / LastName on every avatar; it was passing through clear.
-- [RELEASE-FILTER] 2026-12-19 (DEVTOOLS G4_REVIEW_00a581cde L1): in RELEASE mode the NameValue is
-- an ALLOWLIST. A line whose key is not one of the four above and not on 'releaseNameValueKeep' is
-- REMOVED whole (key and value), so a key the sim adds later cannot carry a name through. Empty
-- lines stay. The internal mode keeps the denylist above (fleet recordings unchanged).
rewriteNameValue :: Mode -> Maybe Int -> BS.ByteString -> BS.ByteString
rewriteNameValue mode mk orig =
  let (core, nuls) = BS.spanEnd (== 0) orig
      ls = BS8.split '\n' core
      ls' = mapMaybe line ls
  in if ls' == ls then orig else BS8.intercalate "\n" ls' <> nuls
  where
    line l =
      let key = BS8.takeWhile (/= ' ') l
          newVal = case key of
            "FirstName"   -> Just (standInFirst mk)
            "LastName"    -> Just (standInLast mk)
            "DisplayName" -> Just (standInFull mk)
            "Title"       -> Just ""
            _           -> Nothing
      in case newVal of
           Nothing
             | mode == Release && not (BS.null l) && key `notElem` releaseNameValueKeep -> Nothing
             | otherwise -> Just l
           Just nv ->
             let parts = BS8.split ' ' l
             in Just $ if length parts >= 5
                  then BS8.unwords (take 4 parts) <> " " <> BS8.pack nv
                  else key <> " STRING RW SV " <> BS8.pack nv

-- | RELEASE: NameValue keys kept as they are. AttachItemID (an inventory item id, not a person)
-- is the only link replay has between an attachment prim and its item (UdpCircuit.parseAttachItemID).
releaseNameValueKeep :: [BS.ByteString]
releaseNameValueKeep = ["AttachItemID"]

-- ============================================================
-- UDP filter
-- ============================================================

-- | Filter one datagram (receive or send; layouts are direction-free). 'Nothing' = drop the record.
filterUdp :: PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdp = filterUdpIn Internal

-- | RELEASE recorder (Duet item 77): DENY BY DEFAULT. A datagram is written only when its message
-- has a layout (then filtered with the release roles: kept text -> tokens, hover text -> empty,
-- ObjectUpdateCompressed blobs parsed and rewritten, any parse failure of a text-bearing layout ->
-- drop) or is on 'releaseNoLayoutAllow' (text-free messages replay needs; ids still substituted).
-- Everything else -- no layout, undecodable message number -- is DROPPED (psDropped).
filterUdpRelease :: PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdpRelease = filterUdpIn Release

-- | Release: messages with NO layout that are still written (ids substituted). Each is text-free
-- per the public message template and is either dispatched by our viewer (UdpCircuit
-- dispatchMessage, master 66a563b03 :936-1050) and needed by replay, or is our own send (High 2
-- CompletePingCheck, Low 149 RegionHandshakeReply; sends are inert in replay). High 31
-- GenericStreamingMessage carries material override parameters. (Low 148 RegionHandshake left this
-- list for its partial layout, B2 12-19; Low 149 RegionHandshakeReply and Low 253 LogoutReply left it
-- for layouts that learn the SessionID, 12-19 late; Low 69 TeleportFinish and Low 64 TeleportLocal
-- left it for learn-only layouts that learn their AgentID, TP-AGENTID 12-20.)
releaseNoLayoutAllow :: [MsgNum]
releaseNoLayoutAllow =
  [ High 1, High 2, High 11, High 14, High 15, High 16, High 21, High 30, High 31
  , Medium 14
  , Low 73, Low 140, Low 150, Low 152, Low 0xFFFB ]

-- | [GROUP-ID M1] 2026-12-20 (lane-SUITE; DEVTOOLS review M1, Envy: DROP, deny is the safer default).
-- Messages that HAVE a layout but the release writer drops anyway: a group's member list (Low 367
-- GroupMembersReply: other people's agent ids) and its notices list (Low 59 GroupNoticesListReply).
-- The viewer reads them only to fill the Groups panel (UdpCircuit.hs dispatch, Low 367 / Low 59);
-- replay needs neither. When the layout parses, its ids (GroupID gidL, member AgentIDs) are LEARNED
-- first, so they are swapped wherever else they occur; the record is dropped whether it parses or not.
-- [PROFILE-IMAGES] 2026-12-20 (lane-SUITE; Fable privacy audit R2, Envy GO 08:4x): + Low 171
-- AvatarPropertiesReply. Its ImageID / FLImageID (a person's profile photo and "first life" photo) are
-- fix16, kept as received, and anyone can fetch a texture by id. The viewer reads it only for the profile
-- panel; replay needs none. AgentID / AvatarID / PartnerID are learned before the drop.
releaseUdpDropTypes :: [MsgNum]
releaseUdpDropTypes = [Low 367, Low 59, Low 171]

filterUdpIn :: Mode -> PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdpIn mode st raw = case splitUdp raw of
  Nothing -> (st, Just raw)   -- runt: header bytes only, nothing to carry
  -- Byte 5 runs past the datagram: the receiver drops it. Release: drop (deny by default).
  -- Internal: ids substituted, nothing parsed (as for an undecodable message number).
  Just parts | Nothing <- upExtra parts ->
    if mode == Release then dropIt st else finish st parts (upBody parts) (upBody parts)
  Just parts ->
    let body = upBody parts
    in case decodeMsgNum body of
      Nothing
        | mode == Release -> dropIt st
        | otherwise       -> finish st parts body body
      Just (mn, w)
        | mode == Release && mn `elem` releaseUdpDropTypes ->
            dropIt (case layoutFor mn of
                      Just blks | Just (pbs, _) <- parseLayout blks (BS.drop w body) -> learnParsed mode blks pbs st
                      _ -> st)
      Just (mn, w) -> case layoutFor mn of
        Nothing
          | mode == Release && mn `notElem` releaseNoLayoutAllow -> dropIt st
          | otherwise -> finish st parts body body
        Just blks ->
          let payload = BS.drop w body
          in case parseLayout blks payload of
            -- [FAIL-CLOSED] 2026-12-20 (lane-SUITE; Fable privacy audit R4, Envy GO 08:4x): in Release a layout
            -- that does not parse is DROPPED whatever its roles. A learn-only layout (CoarseLocationUpdate, ...)
            -- used to be written RAW, so ids it should have taught stayed clear. Internal: unchanged.
            Nothing
              | mode == Release || layoutSensitiveIn mode blks -> dropIt st
              | otherwise                                      -> finish st parts body body
            Just (pbs, tl) ->
              let st1 = learnParsed mode blks pbs st
              in case rewriteParsedIn mode st1 blks pbs of
                   Nothing -> dropIt st1
                   Just (st2, pbs', nred) ->
                     let body1 = if nred == 0 then body else BS.take w body <> serLayout pbs' tl
                     in finish st2 { psRedacted = psRedacted st2 + nred } parts body body1
  where
    dropIt s = (s { psDropped = psDropped s + 1 }, Nothing)
    finish st' parts body0 body1 =
      let body2 = subst st' body1
      in if body2 == body0 && not (upExtraTaken parts) then (st', Just raw) else (st', Just (joinUdp parts body2))

-- ============================================================
-- LLSD filter (event queue bodies, LLSD HTTP bodies)
-- ============================================================

lowerKey :: String -> String
lowerKey = map toLower

-- | Keys whose value is an agent (or an agent-derived session) id.
idKeys :: [String]
idKeys =
  [ "agent_id", "agentid", "avatar_id", "avatarid", "from_id", "fromid", "from_agent_id", "fromagentid"
  , "to_id", "toid", "to_agent_id", "toagentid", "owner_id", "ownerid", "creator_id", "creatorid"
  , "last_owner_id", "lastownerid", "sender_id", "senderid", "partner_id", "partnerid", "buddy_id"
  , "session_id", "sessionid", "agent_ids", "ids", "agents"
  , "authbuyerid", "auth_buyer_id" ]   -- ParcelProperties AuthBuyerID (DEVTOOLS B3, 12-19)

-- | [RELEASE-FILTER B1] 2026-12-19 (DEVTOOLS RELFILTER_REVIEW_a48e659c5): keys whose value is a MAP
-- keyed by agent ids. ChatterBoxSessionAgentListUpdates sends { session_id, agent_updates:
-- { <agent id>: { transition, info } } } (our parser: Viewer.EventQueue handleChatterBoxAgentList),
-- and (I think, legacy form) a sibling { updates: { <agent id>: "ENTER" } }. Every group-chat
-- participant's id is a KEY there, which neither the id keys nor the token walk ever see. ONLY these
-- maps: learning every UUID map key would swap object / material ids in every record and break replay.
-- "updates" counts only beside "agent_updates" (the word is too generic alone). Both modes.
idKeyedMaps :: Map.Map String LLSD -> [BS.ByteString]
idKeyedMaps m = concat [ mapMaybe (uuidFromText . BS8.pack) (Map.keys km)
                       | (k, LLSDMap km) <- Map.toList m
                       , lowerKey k == "agent_updates" || (lowerKey k == "updates" && hasAU) ]
  where hasAU = any ((== "agent_updates") . lowerKey) (Map.keys m)

-- | Keys whose string value is a person's name. The value class picks the stand-in form.
data NameForm = NFFirst | NFLast | NFFull | NFUser

nameKeys :: [(String, NameForm)]
nameKeys =
  [ ("legacy_first_name", NFFirst), ("first_name", NFFirst), ("firstname", NFFirst)
  , ("legacy_last_name", NFLast), ("last_name", NFLast), ("lastname", NFLast)
  , ("username", NFUser)
  , ("display_name", NFFull), ("from_name", NFFull), ("fromname", NFFull), ("from_agent_name", NFFull)
  , ("fromagentname", NFFull), ("agent_name", NFFull), ("avatar_name", NFFull), ("owner_name", NFFull)
  , ("full_name", NFFull), ("complete_name", NFFull), ("session_name", NFFull)
  , ("old_display_name", NFFull) ]

-- | Keys whose value is chat / IM / free text written by a person.
textKeys :: [String]
textKeys = [ "message", "binary_bucket", "binarybucket", "about_text", "abouttext", "sl_about_text"
           , "fl_about_text", "flabouttext", "title", "grouptitle", "group_title", "subject" ]

llsdIdBytes :: LLSD -> [BS.ByteString]
llsdIdBytes v = case v of
  LLSDUUID (LLUUID b) -> [b]
  LLSDString s        -> maybe [] pure (uuidFromText (BS8.pack s))
  LLSDArray a         -> concatMap llsdIdBytes (V.toList a)
  _                   -> []

learnLLSD :: LLSD -> PrivState -> PrivState
learnLLSD v st = case v of
  LLSDMap m ->
    let here = concat [ llsdIdBytes x | (k, x) <- Map.toList m, lowerKey k `elem` idKeys ]
        hasName = any (\k -> lowerKey k `elem` map fst nameKeys) (Map.keys m)
        idSib = if hasName then maybe [] llsdIdBytes (Map.lookup "id" m) else []
        st1 = foldl' (flip learn) st (here ++ idSib ++ idKeyedMaps m)   -- B1: agent ids as map keys
    in foldl' (flip learnLLSD) st1 (Map.elems m)
  LLSDArray a -> V.foldl' (flip learnLLSD) st a
  _ -> st

-- | Rewrite names / text and substitute learned ids. Returns how many name/text values changed.
rewriteLLSD :: PrivState -> LLSD -> (LLSD, Int)
rewriteLLSD st v = case v of
  LLSDMap m ->
    let agentIx = firstLearned ([ x | (k, x) <- Map.toList m, lowerKey k `elem` idKeys ] ++ maybe [] pure (Map.lookup "id" m))
        step (acc, n) (k, x) =
          let lk = lowerKey k
              k' = substString st k
          in case (lookup lk nameKeys, x) of
               (Just form, LLSDString s) ->
                 let s' = case form of
                            NFFirst -> standInFirst agentIx
                            NFLast  -> standInLast agentIx
                            NFFull  -> standInFull agentIx
                            NFUser  -> standInUser agentIx
                 in (Map.insert k' (LLSDString s') acc, n + (if s' /= s then 1 else 0))
               _ | lk `elem` textKeys, LLSDString s <- x ->
                     (Map.insert k' (LLSDString "") acc, n + (if null s then 0 else 1))
                 | lk `elem` textKeys, LLSDBinary b <- x ->
                     (Map.insert k' (LLSDBinary BS.empty) acc, n + (if BS.null b then 0 else 1))
                 | otherwise ->
                     let (x', n') = rewriteLLSD st x in (Map.insert k' x' acc, n + n')
        (m', cnt) = foldl' step (Map.empty, 0) (Map.toList m)
    in (LLSDMap m', cnt)
  LLSDArray a ->
    let rs = V.map (rewriteLLSD st) a
    in (LLSDArray (V.map fst rs), V.sum (V.map snd rs))
  LLSDUUID (LLUUID b) -> (LLSDUUID (LLUUID (fromMaybe b (lookupStandIn st b))), 0)
  LLSDString s -> (LLSDString (substString st s), 0)
  LLSDURI s    -> (LLSDURI (substString st s), 0)
  LLSDBinary b -> (LLSDBinary (subst st b), 0)
  _ -> (v, 0)
  where
    firstLearned xs = case mapMaybe (idIndex st) (concatMap llsdIdBytes xs) of
      (k : _) -> Just k
      []      -> Nothing

-- | Filter one event-queue event body.
filterEqg :: PrivState -> String -> LLSD -> (PrivState, LLSD)
filterEqg st _msgName v =
  let st1 = learnLLSD v st
      (v', n) = rewriteLLSD st1 v
  in (st1 { psRedacted = psRedacted st1 + n }, v')

-- | RELEASE: LLSD keys (lower-cased) whose string / URI values are written as they are. The
-- capability names are the ones our viewer requests from the seed capability (app/OpenGirl.hs
-- @capNames@; 39 at master 8e558e57f :4052, + FetchLibDescendents2 12-18 = the 40 below, checked by
-- DEVTOOLS 12-19 against capNames :4087): a seed response maps
-- each name to its URL. Then the
-- event-queue routing keys (seed capability, sim address, voice channel), small enum-like keys
-- replay branches on, the environment (EEP) frame reference @key_name@, and the glTF material
-- override fields. NOT kept on purpose: name, desc, music_url, Reason, password (-> tokens).
-- [VOICE-URI] 2026-12-20 (lane-SUITE; Fable privacy audit R5, Envy GO 08:4x): channel_uri and
-- voice_server_url left this list (-> tokens). A person-to-person voice URI carries the caller's agent id
-- in base64, which the id substitution cannot match. Replay never joins voice (password is a token already).
releaseLlsdKeepKeys :: [String]
releaseLlsdKeepKeys = map lowerKey $
  [ "EventQueueGet", "GetTexture", "GetMesh", "GetMesh2", "ViewerAsset", "SimulatorFeatures"
  , "AgentState", "ObjectMedia", "RenderMaterials", "ModifyMaterialParams"
  , "UpdateMaterialAgentInventory", "UpdateMaterialTaskInventory", "RegionObjects", "ViewerBenefits"
  , "LSLSyntax", "MapLayer", "ProductInfoRequest", "UntrustedSimulatorMessage", "InterestList"
  , "ObjectAnimation", "GetObjectCost", "GetObjectPhysicsData", "ResourceCostSelected"
  , "FetchInventoryDescendents2", "FetchLibDescendents2", "FetchInventory2", "CreateInventoryCategory"
  , "PurgeInventoryDescendents", "MoveInventoryItem", "NewFileAgentInventory", "UpdateInventoryItem"
  , "UpdateInventoryFolder", "InventoryAPIv3", "UpdateAvatarAppearance", "AgentPreferences"
  , "MapNameRequest", "EnvironmentSettings", "ExtEnvironment", "ParcelPropertiesUpdate"
  , "UpdateAgentInformation" ]  -- [MATURITY] Duet 139
  ++
  [ "seed-capability", "SeedCapability", "sim-ip-and-port"
  , "type", "action", "method", "transition", "version", "SimAccess", "key_name"
  , "od", "te", "tex", "am", "ac", "bc", "ec", "ds", "rf", "mf" ]

-- | Whether the release LLSD walk keeps a map child as it is (its value was left to
-- 'rewriteLLSD'). [L1] 2026-12-19 (DEVTOOLS RELFILTER_REVIEW_a48e659c5): a name / text key keeps
-- only a STRING, which 'rewriteLLSD' has already turned into a stand-in or emptied; any other
-- value under it (an array of strings, a URI) is walked and tokened like an unknown key's.
releaseKeptChild :: String -> LLSD -> Bool
releaseKeptChild lk x =
  lk `elem` releaseLlsdKeepKeys || lk `elem` idKeys
    || (isStr x && (lk `elem` map fst nameKeys || lk `elem` textKeys))
  where isStr (LLSDString _) = True
        isStr _              = False

-- | RELEASE: replace every string / URI value with its capture token, except under a kept key
-- (a map child is kept when 'releaseKeptChild' says so; array elements inherit), an empty
-- value, or a value that parses as a UUID (ids are substituted, not tokened). Returns the
-- number of values tokened. Map keys and binaries are not tokened (stated limit; agent ids as
-- map keys are learned by 'idKeyedMaps' and swapped by 'rewriteLLSD').
-- [ASSET-ID] 2026-12-21: the first argument is the asset-key list (the writer: 'releaseAssetIdKeys').
-- Under one of those keys every UUID is ZEROED instead ('zeroAssetIds'), unless the map is an inventory
-- LINK ('isInvLink'). The count includes the zeroed values, so a body whose only change is a zeroed id is
-- re-serialized, not kept byte-for-byte.
tokenLLSD :: [String] -> Bool -> PrivState -> LLSD -> (PrivState, LLSD, Int)
tokenLLSD aks kept st v = case v of
  LLSDMap m ->
    let link = isInvLink m
        step (s, acc, n) (k, x) =
          let lk = lowerKey k
              (s', x', n') | lk `elem` aks && not link = zeroAssetIds aks s x
                           | otherwise = tokenLLSD aks (releaseKeptChild lk x) s x
          in (s', Map.insert k x' acc, n + n')
        (st', m', cnt) = foldl' step (st, Map.empty, 0) (Map.toList m)
    in (st', LLSDMap m', cnt)
  LLSDArray a ->
    let step (s, acc, n) x = let (s', x', n') = tokenLLSD aks kept s x in (s', x' : acc, n + n')
        (st', xs, cnt) = V.foldl' step (st, [], 0) a
    in (st', LLSDArray (V.fromList (reverse xs)), cnt)
  LLSDString s -> tokStr LLSDString s
  LLSDURI s    -> tokStr LLSDURI s
  _            -> (st, v, 0)
  where
    tokStr mk s
      | kept || null s || isJust (uuidFromText (BS8.pack s)) = (st, v, 0)
      | otherwise = let (st', t) = tokenOf st (TE.encodeUtf8 (T.pack s)) in (st', mk t, 1)

-- | [ASSET-ID] 2026-12-21 (lane-SUITE; Envy GO 12-21 08:5x). RELEASE: LLSD keys (lower-cased) whose value
-- is an OWN-INVENTORY ASSET id: the inventory caps' @asset_id@ (FetchInventoryDescendents2 / FetchInventory2
-- / FetchLibDescendents2 / InventoryAPIv3 items and their thumbnails), the allow-listed EQ
-- BulkUpdateInventory's @AssetID@, and an upload / save reply's @new_asset@ (NewFileAgentInventory,
-- UpdateMaterialAgentInventory ...). Anyone can fetch an asset by its id, so an inventory listing that keeps
-- them hands out the recorder's whole inventory: notecards, landmarks, wearables, unworn textures. The
-- value is ZEROED (null UUID, same LLSD form), not swapped for a stand-in: replay never fetches by it.
-- Not in the internal filter (fleet recordings unchanged).
releaseAssetIdKeys :: [String]
releaseAssetIdKeys = ["asset_id", "assetid", "new_asset"]

-- | [ASSET-ID] An inventory LINK (asset type 24 = link, 25 = folder link; key @type@ / @Type@) points at
-- its target ITEM through @asset_id@ (Viewer.Inventory, Viewer.AttachmentRez): an inventory item id, not
-- an asset, and the same body writes every item's @item_id@ clear. Kept, so replay still resolves links
-- (the outfit's links name what is worn). A type that is absent or not an integer is not a link
-- (fail closed: the id is zeroed).
isInvLink :: Map.Map String LLSD -> Bool
isInvLink m = or [ t == 24 || t == 25 | (k, LLSDInteger t) <- Map.toList m, lowerKey k == "type" ]

-- | [ASSET-ID] Zero every UUID in a value under an asset key: an 'LLSDUUID' and a string that parses as a
-- UUID (either case) become the null UUID in the same form; an array is walked; anything else takes the
-- normal token walk (a non-UUID string is tokened). An id that is already null counts as no change.
zeroAssetIds :: [String] -> PrivState -> LLSD -> (PrivState, LLSD, Int)
zeroAssetIds aks st x = case x of
  LLSDUUID (LLUUID b)
    | b /= nullId -> (bump st, LLSDUUID (LLUUID nullId), 1)
  LLSDString s
    | Just b <- uuidFromText (BS8.pack s), b /= nullId -> (bump st, LLSDString nullText, 1)
  LLSDArray a ->
    let step (s, acc, n) y = let (s', y', n') = zeroAssetIds aks s y in (s', y' : acc, n + n')
        (st', ys, cnt) = V.foldl' step (st, [], 0) a
    in (st', LLSDArray (V.fromList (reverse ys)), cnt)
  _ -> tokenLLSD aks False st x
  where
    nullId   = BS.replicate 16 0
    nullText = "00000000-0000-0000-0000-000000000000"
    bump s   = s { psAssetIdsZeroed = psAssetIdsZeroed s + 1 }

-- | RELEASE: filter one event-queue event body (learn, rewrite names / text, then tokens).
filterEqgRelease :: PrivState -> String -> LLSD -> (PrivState, LLSD)
filterEqgRelease = filterEqgReleaseWith releaseAssetIdKeys

-- | [ASSET-ID] 'filterEqgRelease' with the asset-key list as an argument. The writer always uses
-- 'releaseAssetIdKeys'; capture-release-selftest passes [] for its strip-off NEG (the same walk, no zeroing).
filterEqgReleaseWith :: [String] -> PrivState -> String -> LLSD -> (PrivState, LLSD)
filterEqgReleaseWith aks st _msgName v =
  let st1 = learnLLSD v (learnGroupIdsLLSD v st)
      (v1, n) = rewriteLLSD st1 v
      (st2, v2, k) = tokenLLSD aks False st1 v1
  in (st2 { psRedacted = psRedacted st2 + n + k }, v2)

-- | [GROUP-ID] 2026-12-19 (lane-SUITE; Envy's 23:3x ruling, change #1). RELEASE: LLSD keys (lower-cased)
-- whose value is a GROUP id, learned (then swapped everywhere) by the release LLSD filters only:
-- ParcelProperties GroupID, inventory permissions group_id, ActiveGroupID. Not in 'idKeys' on purpose:
-- the internal filter keeps group ids (fleet recordings unchanged).
releaseGroupIdKeys :: [String]
releaseGroupIdKeys = ["groupid", "group_id", "activegroupid", "active_group_id"]

-- | Learn every id under a 'releaseGroupIdKeys' key, at any depth.
learnGroupIdsLLSD :: LLSD -> PrivState -> PrivState
learnGroupIdsLLSD v st = case v of
  LLSDMap m ->
    let here = concat [ llsdIdBytes x | (k, x) <- Map.toList m, lowerKey k `elem` releaseGroupIdKeys ]
        st1  = foldl' (flip learn) st here
    in foldl' (flip learnGroupIdsLLSD) st1 (Map.elems m)
  LLSDArray a -> V.foldl' (flip learnGroupIdsLLSD) st a
  _ -> st

-- | [GROUP-ID] RELEASE: event-queue events DROPPED whole. AgentGroupDataUpdate is the recorder's own
-- group list (GroupID, GroupInsigniaID, GroupPowers, GroupName); replay does not need it and its ids
-- name the recorder. (UDP AgentGroupDataUpdate, Low 389, has no layout and is already dropped.)
-- [EQ-ALLOW] 2026-12-20: + AvatarGroupsReply (a profile's group list; its GroupInsigniaID is never
-- learned; Envy YES 08:3x on the layout-audit correction). Neither is on 'releaseEqgAllowNames'; this list
-- keeps them dropped even if someone adds them there.
releaseEqgDropNames :: [String]
releaseEqgDropNames = ["AgentGroupDataUpdate", "AvatarGroupsReply"]

-- | [EQ-ALLOW] 2026-12-20 (lane-SUITE; Fable privacy audit R1, Envy GO 08:4x). RELEASE: the event-queue
-- events the writer KEEPS. Every other event is dropped (deny by default, like the UDP side), so a new
-- sim event, or a known one carrying an id under a key no list knows, cannot reach the file.
-- The list is EXACTLY the arms of the viewer's dispatcher that act (Viewer.EventQueue, the case after
-- NetCap.captureEqgEvent; replay feeds recorded events through the same dispatcher, OpenGirl.hs
-- registerReplayHandlers), minus AgentGroupDataUpdate (dropped above) and ParcelOverlay (an arm that
-- ignores it). The two child-region record names are arms too. An event the viewer does not act on changes
-- nothing in replay. Census 2026-12-20 (13 fleet + 3 sealed captures): every name seen is on this list,
-- deliberately out, or unhandled (AgentStateUpdate). KEEP IN SYNC with the dispatcher: the lane gate
-- eq_name_census.py --sync compares the two, and a missing name is a replay regression (fail closed).
releaseEqgAllowNames :: [String]
releaseEqgAllowNames =
  [ "ParcelProperties", "TeleportFinish", "EnableSimulator", "EstablishAgentCommunication"
  , "__OpenGirlChildRegionV1", "__BabygirlChildRegionV1"
  , "TeleportLocal", "TeleportFailed", "GenericMessage", "LargeGenericMessage"
  , "ChatterBoxInvitation", "ChatterBoxSessionStartReply", "ChatterBoxSessionAgentListUpdates"
  , "CrossedRegion", "ObjectAnimation", "BulkUpdateInventory"
  ]

-- | RELEASE writer form of 'filterEqgRelease': Nothing = drop the event. An event is kept only if it is
-- on 'releaseEqgAllowNames' and not on 'releaseEqgDropNames'. A dropped event's ids are still LEARNED
-- first, so the same ids are swapped wherever else they occur.
filterEqgReleaseM :: PrivState -> String -> LLSD -> (PrivState, Maybe LLSD)
filterEqgReleaseM st msgName v
  | msgName `elem` releaseEqgDropNames || msgName `notElem` releaseEqgAllowNames
              = (learnLLSD v (learnGroupIdsLLSD v st), Nothing)
  | otherwise = let (st', v') = filterEqgRelease st msgName v in (st', Just v')

-- ============================================================
-- Child-region records (a neighbour region's traffic, wrapped in one EQ record)
-- ============================================================

-- | [CHILD-REGION] 2026-12-19 (lane-SUITE; Envy GO 23:1x; G4 on sealG2b INCOMPLETE). The viewer records
-- each neighbour region's traffic as ONE event-queue record (Viewer.ChildRegions 'record', shape
-- LLMessage.ChildRegionCapture.encodeChildRecord): a map whose "payload" is a RAW datagram ("recv" /
-- "sent") or a binary-serialized {message, body} child event ("eqg"). The EQ filters only swap
-- already-learned ids inside an LLSD binary, so a neighbour's datagrams were written without the UDP
-- filter: names, unlearned agent ids, the session id and message types the UDP filter drops all came
-- through (sealG2b: 185 of 197 neighbour CoarseLocationUpdate agent ids clear).
-- The names are copied from LLMessage.ChildRegionCapture (childRecordName / legacyChildRecordName) so
-- this pure module needs no import.
childRecordNames :: [String]
childRecordNames = ["__OpenGirlChildRegionV1", "__BabygirlChildRegionV1"]

-- | Filter a child-region record's payload with the SAME filters the writer uses for top-level records,
-- before the record's own EQ filtering. "recv" / "sent": the UDP filter; its drop drops the whole record
-- (deny by default inside child records too). "eqg": the envelope's body through the EQ filter under the
-- envelope's message name; an envelope that does not parse or has another shape drops the record.
-- "open" / "close": unchanged (no payload). Any other action or shape drops the record (fail closed).
-- A record with another name is returned unchanged.
filterChildRecordWith
  :: (PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString))
  -> (PrivState -> String -> LLSD -> (PrivState, Maybe LLSD))   -- Nothing = drop ([GROUP-ID] 12-19)
  -> PrivState -> String -> LLSD -> (PrivState, Maybe LLSD)
filterChildRecordWith fUdp fEqg st name v
  | name `notElem` childRecordNames = (st, Just v)
  | LLSDMap m <- v
  , Just (LLSDString act) <- Map.lookup "action" m
  , Just (LLSDBinary pay) <- Map.lookup "payload" m
  = let withPayload p = Just (LLSDMap (Map.insert "payload" (LLSDBinary p) m))
    in if act `elem` ["open", "close"] then (st, Just v)
       else if act `elem` ["recv", "sent"] then
         case fUdp st pay of
           (st', Just p') -> (st', withPayload p')
           (st', Nothing) -> (st', Nothing)
       else if act == "eqg" then
         case LLSDS.deserialize pay of
           Right (LLSDMap env)
             | Just (LLSDString msg) <- Map.lookup "message" env
             , Just body <- Map.lookup "body" env ->
                 case fEqg st msg body of
                   (st', Just body') -> (st', withPayload (LLSDS.serializeBinary (LLSDMap (Map.insert "body" body' env))))
                   (st', Nothing)    -> (st', Nothing)   -- the event filter dropped it: drop the record
           _ -> (st, Nothing)
       else (st, Nothing)
  | otherwise = (st, Nothing)

-- ============================================================
-- HTTP filters
-- ============================================================

-- | Learn ids the URL itself names (bake-texture path agent segment, @ids=@ / @agent_id=@ query
-- params), then substitute every learned id in the URL.
filterHttpUrl :: PrivState -> String -> (PrivState, String)
filterHttpUrl st url =
  let st1 = foldl' (flip learnText) st (urlAgentIds url)
      b   = BS8.pack url
      b'  = substText st1 b
  in (st1, if b' == b then url else BS8.unpack b')

-- | [ASSET-ID] 2026-12-21 (lane-SUITE; Envy GO 12-21 08:5x). RELEASE: 'filterHttpUrl', then the value of
-- each 'releaseUrlTokenParams' query parameter becomes its capture token (same table as kept text; the
-- @#@ is written @%23@ so the URL stays a URL). A landmark is fetched by its ASSET id
-- (Viewer.LandmarkAsset @?landmark_id=@), which is own-inventory content: the inventory bodies zero it
-- ('releaseAssetIdKeys'), the request URL tokens it. Every other @?<kind>_id=@ our viewer issues
-- (texture, mesh, animatn, sound, asset, material) names an asset the world drew, played or rendered, and
-- is kept: replay finds a recorded response by its URL.
filterHttpUrlRelease :: PrivState -> String -> (PrivState, String)
filterHttpUrlRelease st url =
  let (st1, url1) = filterHttpUrl st url
      (path, query) = break (== '?') url1
  in if null query then (st1, url1) else
       let (st2, kvs) = foldl' tokKv (st1, []) (splitAmp (drop 1 query))
       in (st2, path ++ "?" ++ joinAmp (reverse kvs))
  where
    tokKv (s, acc) kv =
      let (k, v) = break (== '=') kv
          val = drop 1 v
      in if map toLower k `elem` releaseUrlTokenParams && not (null val)
           then let (s', t) = tokenOf s (BS8.pack (map toLower val))
                in (s', (k ++ "=" ++ concatMap (\c -> if c == '#' then "%23" else [c]) t) : acc)
           else (s, kv : acc)
    splitAmp s = case break (== '&') s of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitAmp rest
    joinAmp []       = ""
    joinAmp [x]      = x
    joinAmp (x : xs) = x ++ "&" ++ joinAmp xs

-- | [ASSET-ID] RELEASE: URL query parameters (lower-cased) whose value 'filterHttpUrlRelease' tokens.
releaseUrlTokenParams :: [String]
releaseUrlTokenParams = ["landmark_id"]

urlAgentIds :: String -> [BS.ByteString]
urlAgentIds url = bakeAgent ++ queryIds
  where
    (path, query) = break (== '?') url
    bakeAgent = go path
      where
        go [] = []
        go s@(_ : rest)
          | "/texture/" `isPrefixOf` s =
              let seg = takeWhile (/= '/') (drop 9 s)
              in [BS8.pack seg | length seg == 36] ++ go rest
          | otherwise = go rest
    queryIds =
      [ BS8.pack val
      | kv <- splitOn '&' (drop 1 query)
      , let (k, v) = break (== '=') kv, let val = drop 1 v
      , map toLower k `elem` ["ids", "agent_id", "agent_ids", "avatar_id"]
      , length val == 36 ]
    splitOn c s = case break (== c) s of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitOn c rest

-- | Filter an HTTP request or response body. Opaque asset bodies (images, meshes, sounds,
-- animations) are not scanned: an agent id inside a JPEG2000 stream is noise, and the scan
-- would cost the most on the largest records.
filterHttpBody :: PrivState -> BS.ByteString -> BS.ByteString -> (PrivState, BS.ByteString)
filterHttpBody st ctype body = case httpBodyClass ctype body of
  BodyEmpty -> (st, body)
  BodyLLSD ->
      case LLSDS.deserialize body of
        Left _ -> (st { psBodiesCleared = psBodiesCleared st + 1 }, BS.empty)
        Right v ->
          let st1 = learnLLSD v st
              (v', n) = rewriteLLSD st1 v
          in if n == 0
               then (st1, subst st1 body)          -- ids only: keep the exact bytes, swap ids in place
               else (st1 { psRedacted = psRedacted st1 + n }, reserLike body v')
  BodyAsset -> (st, body)
  BodyOther -> (st, subst st body)

-- | RELEASE: filter an HTTP body, DENY BY DEFAULT. LLSD -> learn, rewrite, tokens (exact bytes
-- with ids swapped when nothing else changed); an LLSD-looking body that will not parse, and any
-- body that is neither LLSD nor an asset -> EMPTY (psBodiesCleared); an asset body (texture, mesh,
-- sound, animation) -> EMPTY (psAssetsStripped): the release capture carries no asset bytes.
filterHttpBodyRelease :: PrivState -> BS.ByteString -> BS.ByteString -> (PrivState, BS.ByteString)
filterHttpBodyRelease = filterHttpBodyReleaseWith releaseAssetIdKeys

-- | [ASSET-ID] 'filterHttpBodyRelease' with the asset-key list as an argument (as 'filterEqgReleaseWith').
filterHttpBodyReleaseWith :: [String] -> PrivState -> BS.ByteString -> BS.ByteString -> (PrivState, BS.ByteString)
filterHttpBodyReleaseWith aks st ctype body = case httpBodyClass ctype body of
  BodyEmpty -> (st, body)
  BodyLLSD ->
      case LLSDS.deserialize body of
        Left _ -> (st { psBodiesCleared = psBodiesCleared st + 1 }, BS.empty)
        Right v ->
          let st1 = learnLLSD v (learnGroupIdsLLSD v st)   -- [GROUP-ID] inventory permissions group_id
              (v1, n) = rewriteLLSD st1 v
              (st2, v2, k) = tokenLLSD aks False st1 v1
              st3 = st2 { psRedacted = psRedacted st2 + n + k }
          in if n + k == 0
               then (st3, subst st3 body)
               else (st3, reserLike body v2)
  BodyAsset -> (st { psAssetsStripped = psAssetsStripped st + 1 }, BS.empty)
  BodyOther -> (st { psBodiesCleared = psBodiesCleared st + 1 }, BS.empty)

-- | How an HTTP body is treated, shared by the internal and release filters (the order of the
-- tests is the internal filter's original order: LLSD first).
data BodyClass = BodyEmpty | BodyLLSD | BodyAsset | BodyOther

httpBodyClass :: BS.ByteString -> BS.ByteString -> BodyClass
httpBodyClass ctype body
  | BS.null body = BodyEmpty
  | looksLLSD    = BodyLLSD
  | isAsset      = BodyAsset
  | otherwise    = BodyOther
  where
    lct = BS8.map toLower ctype
    lead = BS.take 512 body
    looksLLSD = "llsd" `BS.isInfixOf` lct
             || "<?llsd" `BS.isPrefixOf` body || "<? LLSD" `BS.isPrefixOf` body
             || "<llsd" `BS.isInfixOf` lead
    isAsset = any (`BS.isPrefixOf` lct) ["image/", "audio/", "video/", "application/vnd.ll.", "application/x-j2c", "application/octet-stream"]

-- | Re-serialize a rewritten LLSD value in the format the original body used.
reserLike :: BS.ByteString -> LLSD -> BS.ByteString
reserLike body v'
  | "<?llsd/binary?>" `BS.isPrefixOf` body || "<? LLSD/Binary ?>" `BS.isPrefixOf` body = LLSDS.serializeBinary v'
  | "<?llsd/notation?>" `BS.isPrefixOf` body || "<? llsd/notation ?>" `BS.isPrefixOf` body = LLSDS.serializeNotation v'
  | BS.null body || BS8.head body == '<' = LLSDS.serializeXML v'
  | otherwise = LLSDS.serializeNotation v'

-- ============================================================
-- Capture-file reader (format v1, same framing as Viewer.NetworkReplay) + offline scrubber
-- ============================================================

data CapRec
  = CRFrame !Word32 !Word64
  | CRUdp !Word8 !Word32 !Word64 !BS.ByteString                                       -- tag 0x00 recv / 0x01 send
  | CRHttpReq !Word32 !Word64 !Word8 !Word32 !BS.ByteString !BS.ByteString             -- seq ns method reqId url body
  | CRHttpResp !Word32 !Word64 !Word16 !Word32 !BS.ByteString !BS.ByteString          -- seq ns status reqId ctype body
  | CREqg !Word32 !Word64 !BS.ByteString !BS.ByteString                                -- seq ns name llsd-binary-body
  deriving (Eq, Show)

rdW16 :: BS.ByteString -> Int -> Int
rdW16 b o = fromIntegral (BS.index b o) + 256 * fromIntegral (BS.index b (o + 1))

rdW32 :: BS.ByteString -> Int -> Word32
rdW32 b o = foldr (\i a -> a * 256 + fromIntegral (BS.index b (o + i))) 0 [0 .. 3]

rdW64 :: BS.ByteString -> Int -> Word64
rdW64 b o = foldr (\i a -> a * 256 + fromIntegral (BS.index b (o + i))) 0 [0 .. 7]

-- | Header (32 bytes) and records, in file order. Left on the first malformed record.
parseCapture :: BS.ByteString -> Either String (BS.ByteString, [CapRec])
parseCapture bs
  | BS.length bs < 32 = Left "short header"
  | BS.take 8 bs /= BS8.pack "NRPCAP\0\0" = Left "bad magic"
  | otherwise = (,) (BS.take 32 bs) <$> go 32
  where
    n = BS.length bs
    go p | p >= n = Right []
         | otherwise = case one p of
             Nothing -> Left ("malformed record at " ++ show p)
             Just (r, p') -> (r :) <$> go p'
    one p
      | tag == 0xFF = if p + 14 <= n then Just (CRFrame (rdW32 bs (p + 2)) (rdW64 bs (p + 6)), p + 14) else Nothing
      | otherwise = do
          True <- Just (p + 19 <= n)
          let sq = rdW32 bs (p + 1); ns = rdW64 bs (p + 5); hl = rdW16 bs (p + 13)
              ho = p + 15; po = ho + hl
          True <- Just (po + 4 <= n)
          let pl = fromIntegral (rdW32 bs po); pay = BS.take pl (BS.drop (po + 4) bs); hdr = BS.take hl (BS.drop ho bs)
          True <- Just (po + 4 + pl <= n)
          let nxt = po + 4 + pl
          case tag of
            0x00 -> Just (CRUdp 0 sq ns pay, nxt)
            0x01 -> Just (CRUdp 1 sq ns pay, nxt)
            0x02 -> do True <- Just (hl >= 7)
                       let ul = rdW16 hdr 5
                       Just (CRHttpReq sq ns (BS.index hdr 0) (rdW32 hdr 1) (BS.take ul (BS.drop 7 hdr)) pay, nxt)
            0x03 -> do True <- Just (hl >= 8)
                       let cl = rdW16 hdr 6
                       Just (CRHttpResp sq ns (fromIntegral (rdW16 hdr 0)) (rdW32 hdr 2) (BS.take cl (BS.drop 8 hdr)) pay, nxt)
            0x04 -> do True <- Just (hl >= 2)
                       let nl = rdW16 hdr 0
                       Just (CREqg sq ns (BS.take nl (BS.drop 2 hdr)) pay, nxt)
            _    -> Nothing
      where tag = BS.index bs p

-- | Bytes of one record, exactly as Viewer.NetworkCapture frames it.
renderRecord :: CapRec -> BS.ByteString
renderRecord r = LBS.toStrict (B.toLazyByteString b)
  where
    frame tag sq ns hdr pay = B.word8 tag <> B.word32LE sq <> B.word64LE ns
                           <> B.word16LE (fromIntegral (BS.length hdr)) <> B.byteString hdr
                           <> B.word32LE (fromIntegral (BS.length pay)) <> B.byteString pay
    lenp16 x = B.word16LE (fromIntegral (BS.length x)) <> B.byteString x
    strict = LBS.toStrict . B.toLazyByteString
    b = case r of
      CRFrame fn ns -> B.word8 0xFF <> B.word8 0 <> B.word32LE fn <> B.word64LE ns
      CRUdp t sq ns pay -> frame t sq ns BS.empty pay
      CRHttpReq sq ns m rid url body -> frame 0x02 sq ns (strict (B.word8 m <> B.word32LE rid <> lenp16 url)) body
      CRHttpResp sq ns st rid ct body -> frame 0x03 sq ns (strict (B.word16LE st <> B.word32LE rid <> lenp16 ct)) body
      CREqg sq ns nm body -> frame 0x04 sq ns (strict (lenp16 nm)) body

-- | Offline scrub of an existing capture: the same filter, in file order. Returns the new capture,
-- its regenerated .idx, and the final state (counts). Dropped UDP records are removed; sequence
-- numbers keep their original values (gaps show where a record was dropped).
scrubCapture :: BS.ByteString -> Either String (BS.ByteString, BS.ByteString, PrivState)
scrubCapture bs = do
  (hdr, recs) <- parseCapture bs
  let hdr' = BS.take 24 hdr <> BS.singleton 1 <> BS.drop 25 hdr   -- reserved byte 24 = privacy v1
      step (st, off, acc, idx) r =
        let (st', mr) = filterRec st r
        in case mr of
             Nothing -> (st', off, acc, idx)
             Just r' -> let bytes = renderRecord r'
                            idx' = case r' of
                              CRFrame fn _ -> B.word32LE fn <> B.word32LE 0 <> B.word64LE (fromIntegral off) : idx
                              _            -> idx
                        in (st', off + BS.length bytes, B.byteString bytes : acc, idx')
      (stF, _, chunks, idxs) = foldl' step (emptyPrivState, 32 :: Int, [], []) recs
      idxHdr = BS8.pack "NRPIDX\0\0" <> BS.pack [1, 0, 0, 0, 0, 0, 0, 0]
  pure ( LBS.toStrict (B.toLazyByteString (B.byteString hdr' <> mconcat (reverse chunks)))
       , LBS.toStrict (B.toLazyByteString (B.byteString idxHdr <> mconcat (reverse idxs)))
       , stF )
  where
    filterRec st r = case r of
      CRFrame{} -> (st, Just r)
      CRUdp t sq ns pay -> let (st', m) = filterUdp st pay in (st', CRUdp t sq ns <$> m)
      CRHttpReq sq ns m rid url body ->
        let (st1, url') = filterHttpUrl st (BS8.unpack url)
            (st2, body') = filterHttpBody st1 BS.empty body
        in (st2, Just (CRHttpReq sq ns m rid (BS8.pack url') body'))
      CRHttpResp sq ns s rid ct body -> let (st', body') = filterHttpBody st ct body in (st', Just (CRHttpResp sq ns s rid ct body'))
      CREqg sq ns nm body -> case LLSDS.deserializeBinary (dropBinHeader body) of
        Left _  -> (st { psBodiesCleared = psBodiesCleared st + 1 }, Just (CREqg sq ns nm (LLSDS.serializeBinary LLSDUndefined)))
        Right v -> let (st', v') = filterEqg st (BS8.unpack nm) v in (st', Just (CREqg sq ns nm (LLSDS.serializeBinary v')))
    dropBinHeader b = if "<?llsd/binary?>" `BS.isPrefixOf` b then BS.drop 1 (BS8.dropWhile (/= '\n') b) else b
