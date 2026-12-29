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
-- LIMITS of the internal filter (stated, not hidden; see archive/2026-12/_DUET69_NETCAP_PRIVACY_FINDINGS_2026-12-13.md):
--   * Only known carriers are redacted. Free text elsewhere (object names, hover text, notecards,
--     group names, inventory names, JSON bodies) is NOT inspected.
--   * Record-time cannot look ahead: a UUID that first appears in an unknown field, before any
--     known carrier has taught it, is written as-is.
--   * Stand-ins change UUID order and hashes, so a filtered replay is consistent but not
--     byte-identical in behaviour to the unfiltered session (UUID-ordered ties, hash buckets).
--
-- RELEASE (Duet item 77): the @*Release@ filters belong to the shippable recorder and DENY BY
-- DEFAULT. The internal filters above are unchanged by them.
--   * UDP ('filterUdpRelease'): a message is written only if it stands in 'releaseLayoutFor' or 'layoutFor'
--     and is not on 'releaseUdpDropTypes', and never what is behind its last field; anything else is dropped. Kept
--     text becomes a stable per-capture token @txt#N@ (same text, same token, UDP and LLSD alike;
--     no hash of the text is written), hover text becomes empty, ObjectUpdateCompressed blobs are parsed and rewritten or dropped.
--     An ObjectUpdate NameValue is an ALLOWLIST: FirstName / LastName / DisplayName -> stand-ins,
--     Title empty, the item of AttachItemID a stand-in, any other line removed ('rewriteNameValue').
--   * Event queue ('filterEqgReleaseM'): an ALLOW-LIST by event name ('releaseEqgAllowNames' = the events
--     the viewer's dispatcher acts on, plus the child-region record names); any other event is DROPPED,
--     nothing in it is learned. 'releaseEqgDropNames' stay dropped even if listed.
--   * LLSD ('filterEqgRelease', and LLSD HTTP bodies): every string / URI value becomes its token
--     unless its key is on 'releaseLlsdKeepKeys' (capability names, routing, material overrides)
--     or is a name / text / id key (rewritten as above), or the value is empty.
--   * HTTP bodies ('filterHttpBodyRelease'): LLSD -> the walk above; an asset content type ->
--     written EMPTY ('psAssetsStripped'); anything else -> written EMPTY ('psBodiesCleared').
--   * OWN-INVENTORY ASSET IDS ([ASSET-ID]): in the LLSD walk a UUID under a
--     'releaseAssetIdKeys' key (inventory @asset_id@ / @shadow_id@ / @thumbnail_id@, BulkUpdateInventory @AssetID@, @new_asset@) is
--     ZEROED, except a link's (its target item id); a request URL's @landmark_id=@ value is tokened
--     ('filterHttpUrlRelease'). Asset ids of what the world draws or plays (UDP object / avatar /
--     sound / animation traffic, texture / mesh / material URLs, the recorder's own HUDs) are kept.
--   * KEEP BY LIST ([KEEP-LIST]). In event and web bodies an id, a binary, a date or a field name is written as it
--     is only when a list below names it, each entry with its reason: 'releaseKeepIds', 'releaseKeepBinaries',
--     'releaseFieldNames', 'releaseKeepWords'. Any other id is swapped for a stand-in where it stands ('placeId'), any
--     other binary is emptied, any other name becomes a token, any other date 0. Request addresses: 'filterHttpUrlRelease'.
--   * ACCESS LINKS: the id after @/cap/@ opens one of the session's services. It is learned where an address is written
--     ('filterHttpUrlRelease'), so it is a stand-in in every record and a replay still finds the answer to an address. A link
--     in a text that is not written as an address teaches nothing.
--   Release limits: numbers and booleans are kept, so are the times of the records; what our own viewer sends and the release
--   drops does not matter to a replay.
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
  , otherDaysLine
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
  , filterUdpReleaseOn, Way(..)
  , filterEqgRelease
  , filterEqgReleaseM
  , filterHttpBodyRelease
  , releaseLayoutFor
  , F(..), Blk(..)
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
    -- * [KEEP-LIST] what stays as it is in a release recording, and why
  , ReleaseRules(..), releaseRules
  , releaseKeepIds, releaseKeepBinaries, releaseFieldNames, releaseKeepWords
  , releaseInventoryIds, releaseStartNs
  , lookIds, learnLooks, assetNameOut
  , releaseUrlKeys, releaseHosts, releasePathWords, releaseUrlIdParams, releaseCtypes
  , filterHttpUrlReleaseWith
  , filterCtypeRelease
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
import Data.Char (toLower, isDigit, isHexDigit, isUpper)
import Data.List (foldl', intercalate, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V

import qualified Codec.Compression.Zlib as Zlib

import LLCommon.LLSD (LLSD(..), LLDate(..))
import LLCommon.UUID (LLUUID(..), imgDefault, imgDefaultAvatar, imgInvisible, imgTransparent, imgWhite, imgUseBakedHead, imgUseBakedUpper
                     , imgUseBakedLower, imgUseBakedEyes, imgUseBakedSkirt, imgUseBakedHair, imgUseBakedLeftArm, imgUseBakedLeftLeg
                     , imgUseBakedAux1, imgUseBakedAux2, imgUseBakedAux3)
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
  , psPlaced        :: !(Map.Map BS.ByteString Int)  -- RELEASE only: ids swapped where they stand and nowhere else ('placeId')
  , psClockBase     :: !(Maybe Integer)  -- RELEASE only: what is taken off a region's clock ('clockOut')
  , psOtherDays     :: !IntSet.IntSet  -- RELEASE only: lengths of a place's day, in seconds, that are not four hours ('otherDaysLine')
  , psChannels      :: !(Map.Map BS.ByteString Int)  -- RELEASE only: chat channels and their numbers ('channelOut')
  , psNumbers       :: !(Map.Map Way Numbers)  -- RELEASE only: the packet numbers, each way of a connection for itself ('numbered')
  }

emptyPrivState :: PrivState
emptyPrivState = PrivState Map.empty Map.empty IntSet.empty 1 0 0 0 Map.empty 1 0 0 Map.empty Nothing IntSet.empty Map.empty Map.empty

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
      -- An id that 'placeId' met first keeps its number.
      let (k, next) = case Map.lookup b (psPlaced st) of
            Just j  -> (j, psNext st)
            Nothing -> (psNext st, psNext st + 1)
          b' = BS.copy b
      in st { psIds   = Map.insert b' k (psIds st)
            , psTexts = Map.insert (uuidTextLower b') k (psTexts st)
            , psPfx   = IntSet.insert (pfx2 b' 0) (psPfx st)
            , psNext  = next
            }

learnText :: BS.ByteString -> PrivState -> PrivState
learnText t st = maybe st (`learn` st) (uuidFromText t)

-- | RELEASE [KEEP-LIST]: the stand-in for an id that no list names, put where the id stands and nowhere else. It takes its
-- number from the same row as the learned ids, and 'learn' keeps the number if the id is learned later.
placeId :: BS.ByteString -> PrivState -> (PrivState, BS.ByteString)
placeId b st
  | BS.length b /= 16 || BS.all (== 0) b || isStandIn b = (st, b)
  | Just k <- Map.lookup b (psIds st)    = (st, standInBytes k)
  | Just k <- Map.lookup b (psPlaced st) = (st, standInBytes k)
  | otherwise = let k = psNext st
                in (st { psPlaced = Map.insert (BS.copy b) k (psPlaced st), psNext = k + 1 }, standInBytes k)

-- | The ids in a TextureEntry: the picture of every face, then those of single faces, each behind the mask of its faces, up
-- to a zero byte. The pictures that everybody has are left out. Nothing = it ends in the middle of an id.
lookIds :: BS.ByteString -> Maybe [BS.ByteString]
lookIds te
  | BS.null te        = Just []
  | BS.length te < 16 = Nothing
  | otherwise         = filter (`Set.notMember` commonPictures) . (BS.take 16 te :) <$> faces (BS.drop 16 te)
  where
    faces b
      | BS.null b || BS.head b == 0 = Just []
      | BS.length r < 16            = Nothing
      | otherwise                   = (BS.take 16 r :) <$> faces (BS.drop 16 r)
      where r = BS.drop 1 (BS.dropWhile (>= 0x80) b)   -- seven bits of the mask in a byte; the last one has no high bit

-- | Pictures that belong to no avatar: the default ones, the white and the invisible one, and the placeholders by which a worn
-- body asks for the wearer's own skin.
commonPictures :: Set.Set BS.ByteString
commonPictures = Set.fromList [ b | LLUUID b <-
  [ imgDefault, imgDefaultAvatar, imgInvisible, imgTransparent, imgWhite, imgUseBakedHead, imgUseBakedUpper, imgUseBakedLower
  , imgUseBakedEyes, imgUseBakedSkirt, imgUseBakedHair, imgUseBakedLeftArm, imgUseBakedLeftLeg, imgUseBakedAux1, imgUseBakedAux2
  , imgUseBakedAux3 ] ]

-- | RELEASE: the ids (as text) of pictures of avatars' looks: each gets its stand-in.
learnLooks :: [String] -> PrivState -> PrivState
learnLooks us st = foldl' (\s u -> maybe s (one s) (uuidFromText (BS8.pack u))) st us
  where one s b = if Set.member b commonPictures then s else learn b s

-- | RELEASE: the name of an asset in the files beside the capture: the stand-in of its id if the capture has one.
assetNameOut :: PrivState -> String -> String
assetNameOut st u = maybe u (BS8.unpack . uuidTextLower . standInBytes) (Map.lookup (BS8.pack (map toLower u)) (psTexts st))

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

-- | RELEASE: the acknowledgements behind a message are numbers that only the two ends needed: taken off, with their flag.
withoutAcks :: UdpParts -> UdpParts
withoutAcks p = p { upFlags = upFlags p .&. 0xEF, upAckTail = BS.empty
                  , upHeader = maybe BS.empty (\(b, r) -> BS.cons (b .&. 0xEF) r) (BS.uncons (upHeader p)) }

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

-- FZero: fixed bytes no replay needs; the release filter writes zeros, the internal one keeps them ([KEEP-LIST]).
-- FClock: a region's clock, 8 bytes; the release filter takes whole days off it ('clockOut').
-- FSun: where the region's sun stands and how it moves, 28 bytes; the release filter rounds it ('sunOut').
-- FChan: a chat channel, 4 bytes; the release filter gives it a small number ('channelOut').
-- FMask: a number of 4 bytes, the low byte first; the release filter keeps only the named bits of it.
data F = FU8 | FFix !Int | FZero !Int | FMask !Word32 | FClock | FSun | FChan | FId !IdRole | FV1 !TxtRole | FV2 !TxtRole
-- | IdLearnRel: learned by the RELEASE filters only (a group id). [GROUP-ID] 2026-12-19 (lane-SUITE; Envy's
-- 23:3x ruling on the privacy paper, change #1): a group id resolves publicly to a group name, so a
-- recording that keeps them shows whose groups were around (and, in AgentGroupDataUpdate, the recorder's
-- own memberships). The internal filter keeps them as before (fleet recordings unchanged; it is also
-- the selftest's NEG = the pre-fix path).
-- | IdPlace: RELEASE: an id no replay looks up gets a stand-in where it stands ('placeId'); the internal filter keeps it.
-- | IdNull: RELEASE: whose a place or a thing is. Anybody who goes there can read that, so it is written as null, and it is not
-- learned either: a number that is given out but never written would tell where it was given out.
-- | IdLearnUnlessU8: learned unless the other field holds this value.
data IdRole = IdLearn | IdLearnIfU8 !Int !Word8 | IdLearnUnlessU8 !Int !Word8 | IdLearnRel | IdPlace | IdNull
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
  -- [KEEP-LIST] The internal filter keeps these four as they are.
  | TSmall                 -- bytes that hold a small number, a tree's kind (release: more than 8 of them are emptied)
  | TParticles !Int        -- a particle block, and the field with the object's own id (release: 'particlesOut')
  | TExtra                 -- an object's extra parameters (release: 'extraParamsOut')
  | TUrl                   -- an address (release: by the rules of a request's address)
  | TOverride              -- the materials of drawn faces as LLSD text (release: 'overrideOut')
  -- [KEEP-LIST] 2026-12-25: the TextureEntry of an avatar: the pictures of its look get stand-ins ('lookIds'). In the release
  -- layouts only.
  | TLook                  -- always an avatar's
  | TLookIfU8 !Int !Word8  -- an avatar's when the other field holds this value
  | TLookTerse !Int        -- an avatar's when the other field, a terse update's data, says so; its own size stands in front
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
  TSmall       -> False
  TParticles _ -> False
  TExtra       -> False
  TUrl         -> False
  TOverride    -> False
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

-- | An id no replay looks up: a stand-in where it stands (release).
plcL :: F
plcL = FId IdPlace

-- | The owner, creator, last owner or group of land or of a thing: null (release).
nulL :: F
nulL = FId IdNull

-- | The flags of a thing: only "it can be touched" (0x80) and "one can walk through it" (0x400) stay, the two our viewer reads: a
-- click the first, the camera the second (engine/scene_object_manager.cpp, SL_FLAGS_PHANTOM). The others say, among much else,
-- whether the thing is the recorder's and what they may do with it.
objFlags :: F
objFlags = FMask 0x480

layoutFor :: MsgNum -> Maybe [Blk]
layoutFor mn = case mn of
  -- ChatFromSimulator: FromName V1, SourceID, OwnerID, SourceType, ChatType, Audible, Position, Message V2
  Low 139 -> Just [One [FV1 (TChatFrom 1 3), FId (IdLearnIfU8 3 1), idL, FU8, FU8, FU8, FFix 12, FV2 TBlank]]
  -- [SESSION-ID] 2026-12-19 (lane-SUITE; Envy GO 23:1x): the SessionID is a live credential while the
  -- session runs. Every kept message that carries it LEARNS it (idL), so it is swapped for a stand-in
  -- wherever it occurs, in every record (sealG2b: clear in 1705 AgentUpdate sends). Both modes.
  -- ChatFromViewer: AgentData{AgentID, SessionID}, ChatData{Message V2, Type, Channel}
  Low 80  -> Just [One [idL, idL], One [FV2 TBlank, FU8, FChan]]
  -- ImprovedInstantMessage (both directions): AgentData{AgentID, SessionID}, MessageBlock{FromGroup,
  -- ToAgentID, ParentEstateID, RegionID, Position, Offline, Dialog, ID, Timestamp, FromAgentName V1,
  -- Message V2, BinaryBucket V2}. ID is learned too: a person-to-person session id is the XOR of the two
  -- agent ids, so leaving it would let anyone who knows one agent recover the other.
  -- [DUET-153 row 2] 2026-12-20 (lane-SUITE; Envy GO): then EstateBlock{EstateID} and MetaData[Data V2].
  -- The metadata blob is opaque to the template, so it is EMPTIED (it was written as is). MetaData is a
  -- Variable block: a count byte, then 0..n entries; an absent EstateBlock / MetaData still parses.
  Low 254 -> Just [ One [idL, idL]
                  , One [FU8, idL, FZero 4, FZero 16, FZero 12, FU8, FU8, idL, FZero 4   -- estate, region and place of the sender; the date
                        , FV1 (TFull (Abs 0 0)), FV2 TBlank, FV2 TBlank]
                  , One [FZero 4]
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
  Low 26  -> Just [One [idL, idL, plcL], One [FV1 TBlank]]
  Low 28  -> Just [One [idL, plcL], Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0))]]
  -- DirFindQuery (typed people search) / DirPeopleReply (PeopleProtocol.decodePeopleReply)
  Low 31  -> Just [One [idL, idL], One [plcL, FV1 TBlank, FFix 4, FFix 4]]   -- AgentData{AgentID, SessionID}
  Low 36  -> Just [ One [idL], One [plcL]
                  , Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0)), FV1 TText, FU8, FFix 4] ]
  -- GroupMembersReply: AgentID, {GroupID, RequestID, MemberCount}, [AgentID, Contribution, OnlineStatus V1,
  -- AgentPowers, Title V1, IsOwner]. [GROUP-ID M1] release DROPS it ('releaseUdpDropTypes'); its GroupID is
  -- gidL so the drop learns it first.
  Low 367 -> Just [One [idL], One [gidL, fix16, FFix 4], Many [idL, FFix 4, FV1 TText, FFix 8, FV1 TBlank, FU8]]
  -- ScriptDialog: {ObjectID, FirstName, LastName, ObjectName, Message V2, ChatChannel, ImageID},
  -- [ButtonLabel], [OwnerID]
  Low 190 -> Just [ One [fix16, FV1 (TFirst (Abs 2 0)), FV1 (TLast (Abs 2 0)), FV1 TText, FV2 TBlank, FChan, plcL]
                  , Many [FV1 TText], Many [idL] ]
  -- LoadURL (ScriptPrompts.parseLoadURL): ObjectName, ObjectID, OwnerID, OwnerIsGroup, Message, URL
  Low 194 -> Just [One [FV1 TText, fix16, idL, FU8, FV1 TBlank, FV1 TText]]
  -- ScriptQuestion: TaskID, ItemID, ObjectName, ObjectOwner (a NAME, no id), Questions, then
  -- Experience{ExperienceID}. [DUET-153 row 4] 2026-12-20 (lane-SUITE; Envy GO): the experience id is
  -- LEARNED (swapped everywhere): replay needs nothing from it, and its public page names the owner, a
  -- person or a group. An absent Experience block still parses.
  Low 188 -> Just [One [fix16, plcL, FV1 TText, FV1 TNameFixed, FFix 4], One [idL]]
  -- GroupNoticesListReply: {AgentID, GroupID}, [NoticeID, Timestamp, FromName V2, Subject V2, HasAttachment, AssetType]
  -- [GROUP-ID M1] release DROPS it ('releaseUdpDropTypes'); GroupID gidL, learned before the drop.
  Low 59  -> Just [One [idL, gidL], Many [fix16, FFix 4, FV2 TNameFixed, FV2 TBlank, FU8, FU8]]
  -- Online / OfflineNotification: [AgentID]
  Low 322 -> Just [Many [idL]]
  Low 323 -> Just [Many [idL]]
  -- Learn-only messages (no text), only the start of each, for the internal filter: failure to parse never drops these.
  -- The release filter has them whole ('releaseLayoutFor').
  Low 250 -> Just [One [idL, idL]]            -- AgentMovementComplete: AgentData{AgentID, SessionID}
  Low 249 -> Just [One [idL, idL, FZero 4]]   -- CompleteAgentMovement (send): AgentID, SessionID, CircuitCode
  Low 3   -> Just [One [FZero 4, idL, idL]]   -- UseCircuitCode (send): Code, SessionID, ID
  Low 158 -> Just [One [idL]]                 -- AvatarAppearance: Sender.ID first
  High 20 -> Just [One [idL]]                 -- AvatarAnimation: Sender.ID first
  High 4  -> Just [One [idL, idL]]            -- AgentUpdate (send): AgentID, SessionID
  -- [TP-AGENTID] 2026-12-20 (lane-SUITE; Duet item 147, Envy GO): both start with the recorder's own AgentID.
  Low 69  -> Just [One [idL]]                 -- TeleportFinish: Info{AgentID, LocationID, SimIP, SimPort, ...}
  Low 64  -> Just [One [idL]]                 -- TeleportLocal: Info{AgentID, LocationID, Position, LookAt, ...}
  -- [SESSION-ID] both start with AgentData{AgentID, SessionID}. RegionHandshakeReply (send): + RegionInfo{Flags}.
  -- LogoutReply: + [InventoryData{ItemID}].
  Low 149 -> Just [One [idL, idL], One [FFix 4]]
  Low 253 -> Just [One [idL, idL], Many [plcL]]
  -- The traffic of a piece of land (About Land). ParcelDwellRequest (send): AgentData{AgentID, SessionID}, Data{LocalID, ParcelID}.
  -- ParcelDwellReply: AgentData{AgentID}, Data{LocalID, ParcelID, Dwell}. Release DROPS both ('releaseUdpDropTypes').
  Low 218 -> Just [One [idL, idL], One [FFix 4, plcL]]
  Low 219 -> Just [One [idL], One [FFix 4, plcL, FFix 4]]
  -- CoarseLocationUpdate: [X,Y,Z], {You, Prey}, [AgentID]
  Medium 6  -> Just [Many [FU8, FU8, FU8], One [FFix 4], Many [idL]]
  -- ObjectPropertiesFamily: RequestFlags, ObjectID, OwnerID, GroupID, 5 masks, OwnershipCost, SaleType,
  -- SalePrice, Category, LastOwnerID, Name, Description
  Medium 10 -> Just [One [FFix 4, fix16, idL, gidL, FFix 20, FFix 4, FU8, FFix 4, FFix 4, idL, FV1 TText, FV1 TText]]
  -- ObjectProperties (template order; not decoded by the viewer, learn-only)
  Medium 9  -> Just [Many [ fix16, idL, idL, gidL, FZero 8, FFix 20, FFix 4, FU8, FFix 4, FU8, FU8, FU8, FFix 4
                          , FFix 2, plcL, plcL, plcL, idL, FV1 TText, FV1 TText, FV1 TText, FV1 TText, FV1 TSmall ]]
  -- AttachedSound: SoundID, ObjectID, OwnerID, Gain, Flags
  Medium 13 -> Just [One [fix16, fix16, idL, FFix 4, FU8]]
  -- SoundTrigger: SoundID, OwnerID, ...
  High 29 -> Just [One [fix16, idL]]
  -- ObjectUpdate (UdpCircuit.parseOneObjectBlockTol): an avatar (PCode 47) carries its legacy name in
  -- NameValue; every prim carries OwnerID.
  High 12 -> Just [ One [FFix 8, FFix 2]
                  , Many [ FFix 4, FU8, FId (IdLearnIfU8 4 47), FFix 4, FU8, FU8, FU8, FFix 12, FV1 TKeep
                         , FFix 4, FFix 4, FFix 23, FV2 TKeep, FV1 TKeep, FV2 (TNameValue (Same 2)), FV2 TSmall
                         , FV1 THover, FFix 4, FV1 TText, FV1 (TParticles 2), FV1 TExtra
                         , fix16, idL, FFix 4, FU8, FFix 4, FU8, FFix 12, FFix 12 ] ]
  -- ObjectUpdateCompressed: blob carries OwnerID at bytes 68..83
  High 13 -> Just [One [FFix 8, FFix 2], Many [FFix 4, FV2 TObjBlob]]
  -- RegionHandshake as the internal filter reads it: RegionInfo{RegionFlags, SimAccess, SimName V1, SimOwner} and the rest as
  -- it is; the release has all of its fields in 'releaseLayoutFor'. SimOwner, the estate owner, is a PERSON on a private
  -- estate, so both learn it.
  Low 148 -> Just [One [FFix 4, FU8, FV1 TKeep, idL]]
  _ -> Nothing

-- | [KEEP-LIST] RELEASE: the messages that 'layoutFor' knows in part or not at all, with all of their fields and why they stay
-- (field order from the public message template). The release writes a message only if it stands here or in 'layoutFor',
-- and nothing that comes behind its last field.
releaseLayoutFor :: MsgNum -> Maybe [Blk]
releaseLayoutFor mn = case mn of
  -- The counting of packets: StartPingCheck (without the oldest number that waits), CompletePingCheck, PacketAck.
  High 1     -> Just [One [FU8, FZero 4]]
  High 2     -> Just [One [FU8]]
  Low 0xFFFB -> Just [Many [FFix 4]]
  -- AgentUpdate (send): how the recorder stood and looked, how far, and the keys held: the picture is drawn from there.
  High 4     -> Just [One [idL, idL, FFix 82]]
  -- LayerData: ground, wind and clouds as packed heights.
  High 11    -> Just [One [FU8], One [FV2 TKeep]]
  -- ObjectUpdateCached, KillObject: the region's own numbers for its objects.
  High 14    -> Just [One [FFix 8, FFix 2], Many [FFix 4, FFix 4, objFlags]]
  High 16    -> Just [Many [FFix 4]]
  -- ImprovedTerseObjectUpdate: number, place and speed of an object, then the pictures on it (an avatar's: stand-ins).
  High 15    -> Just [One [FFix 8, FFix 2], Many [FV1 TKeep, FV2 (TLookTerse 0)]]
  -- AvatarAnimation: who, the animations (drawn from their assets), the objects that play them; its events are emptied.
  High 20    -> Just [One [idL], Many [fix16, FFix 4], Many [fix16], Many [FV1 TBlank]]
  -- AvatarSitResponse: the seat, an object of the scene, with its place and camera.
  High 21    -> Just [One [fix16], One [FU8, FFix 48, FU8]]
  -- SoundTrigger: the sound, region, place and loudness. What makes it, and what that hangs on, can be a person: stand-ins.
  High 29    -> Just [One [fix16, nulL, plcL, plcL, FFix 8, FFix 12, FFix 4]]
  -- ObjectAnimation: an object of the scene and its animations.
  High 30    -> Just [One [fix16], Many [fix16, FFix 4]]
  -- GenericStreamingMessage: 'filterUdpIn' lets method 0x4175 through: the materials of drawn faces, numbers and picture ids.
  High 31    -> Just [One [FFix 2], One [FV2 TOverride]]
  -- AttachedSoundGainChange: an object of the scene and a loudness.
  Medium 14  -> Just [One [fix16, FFix 4]]
  -- TeleportLocal: place and look. TeleportFinish: the new region's place and server, its access link as a request's address.
  -- TeleportStart. The flags say how the recorder came (from home, by a friend's offer), the LocationID may say "home": zeros.
  Low 64     -> Just [One [idL, FZero 4, FFix 12, FFix 12, FZero 4]]
  Low 69     -> Just [One [idL, FZero 4, FFix 4, FFix 2, FFix 8, FV2 TUrl, FU8, FZero 4]]
  Low 73     -> Just [One [FZero 4]]
  -- SimStats: where the region is, its flags and its counters. The number of its process is not needed.
  Low 140    -> Just [One [FFix 16], Many [FFix 4, FFix 4], One [FZero 4], Many [FFix 8]]
  -- RegionHandshake: the region's name is a stand-in (an island can be named after a person). Its flags, id, water and ground (heights, and the pictures of the ground). Its owner is
  -- null, and so is the byte that says whether the recorder manages the estate. The words about the machine it runs on are emptied.
  Low 148    -> Just [ One [FFix 4, FU8, FV1 TText, nulL, FZero 1, FFix 4, FFix 4, fix16, FFix 128, FFix 32]
                     , One [fix16], One [FFix 4, FFix 4, FV1 TBlank, FV1 TBlank, FV1 TBlank], Many [FFix 8, FFix 8] ]
  -- SimulatorViewerTimeMessage: the region's clock and sun: where its day stands, not which day it is.
  Low 150    -> Just [One [FClock, FFix 8, FSun]]
  -- DisableSimulator: no fields.
  Low 152    -> Just []
  -- AvatarAppearance: who; the pictures of the baked look (stand-ins), the sliders, height, the objects worn. The mark of a trial
  -- account and the version number of the outfit are not needed.
  Low 158    -> Just [ One [idL, FZero 1], One [FV2 TLook], Many [FU8], Many [FU8, FZero 4, FFix 4], Many [FFix 12]
                     , Many [plcL, FU8] ]
  -- AgentMovementComplete: place, look and region; the date and the words about the server are not needed.
  Low 250    -> Just [One [idL, idL], One [FFix 12, FFix 12, FFix 8, FZero 4], One [FV2 TBlank]]
  -- ChatFromSimulator, of the kinds in 'releaseChatTypes'. The speaker's id stays when it is a thing's (2), any other one is a
  -- stand-in.
  Low 139    -> Just [One [FV1 (TChatFrom 1 3), FId (IdLearnUnlessU8 3 2), nulL, FU8, FU8, FU8, FFix 12, FV2 TBlank]]
  -- AgentDataUpdate: who, and the group that is active. What it lets the recorder do and its name (a place can have the same
  -- name) are not needed.
  Low 387    -> Just [One [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0)), FV1 TBlank, gidL, FZero 8, FV1 TBlank]]
  -- DirPeopleReply: the group's name is emptied.
  Low 36     -> Just [ One [idL], One [plcL], Many [idL, FV1 (TFirst (Same 0)), FV1 (TLast (Same 0)), FV1 TBlank, FU8, FFix 4] ]
  -- ScriptDialog, LoadURL: the thing that asks; its owner's name is a fixed word, and nothing says what kind of owner it is.
  Low 190    -> Just [ One [fix16, FV1 TNameFixed, FV1 TBlank, FV1 TText, FV2 TBlank, FChan, plcL], Many [FV1 TText], Many [nulL] ]
  Low 194    -> Just [One [FV1 TText, fix16, nulL, FZero 1, FV1 TBlank, FV1 TText]]
  -- ScriptQuestion: the questions that a thing can ask of anybody stay; money, links and the rest are asked only of its owner. One
  -- that asks only those is not written ('writtenKind').
  Low 188    -> Just [One [fix16, plcL, FV1 TText, FV1 TNameFixed, FMask releaseQuestions], One [idL]]
  -- ObjectPropertiesFamily, ObjectProperties, AttachedSound, ObjectUpdate, ObjectUpdateCompressed: as in 'layoutFor', without whose
  -- the thing is (the compressed one: 'rewriteObjBlob') and without the ids it has in somebody's inventory.
  Medium 10  -> Just [One [FFix 4, fix16, nulL, nulL, FFix 20, FFix 4, FU8, FFix 4, FFix 4, nulL, FV1 TText, FV1 TText]]
  Medium 9   -> Just [Many [ fix16, nulL, nulL, nulL, FZero 8, FFix 20, FFix 4, FU8, FFix 4, FU8, FU8, FU8, FFix 4
                           , FFix 2, nulL, nulL, nulL, nulL, FV1 TText, FV1 TText, FV1 TText, FV1 TText, FV1 TSmall ]]
  Medium 13  -> Just [One [fix16, fix16, nulL, FFix 4, FU8]]
  High 12    -> Just [ One [FFix 8, FFix 2]
                     , Many [ FFix 4, FU8, FId (IdLearnIfU8 4 47), FFix 4, FU8, FU8, FU8, FFix 12, FV1 TKeep
                            , FFix 4, objFlags, FFix 23, FV2 (TLookIfU8 4 47), FV1 TKeep, FV2 (TNameValue (Same 2)), FV2 TSmall
                            , FV1 THover, FFix 4, FV1 TText, FV1 (TParticles 2), FV1 TExtra
                            , fix16, nulL, FFix 4, FU8, FFix 4, FU8, FFix 12, FFix 12 ] ]
  High 13    -> Just [One [FFix 8, FFix 2], Many [objFlags, FV2 TObjBlob]]
  _          -> layoutFor mn

-- | RELEASE: the kinds of chat and of instant messages that are written; their words are emptied anyway. Chat: what everybody near
-- hears (whisper, say, shout) and the signs of typing; a line that only a thing's owner or only the recorder heard says something
-- about them. Instant messages: of persons and groups; one of a thing has its owner as the sender.
releaseChatTypes, releaseImDialogs :: [Word8]
releaseChatTypes = [0, 1, 2, 4, 5]
releaseImDialogs = [0, 3, 4, 5, 6, 13, 14, 15, 16, 17, 18, 20, 22, 23, 24, 26, 32, 38, 39, 40, 41, 42]

-- | RELEASE: what a thing may ask of anybody who stands before it. A question in which nothing of this is left is not written: nobody
-- asks for nothing, so its zero would say that the thing is the recorder's.
releaseQuestions :: Word32
releaseQuestions = 0x9C34

-- | A number of 4 bytes, the low byte first, without the bits that the mask does not have.
masked :: Word32 -> BS.ByteString -> BS.ByteString
masked m b = BS.pack (zipWith (.&.) (BS.unpack b) [fromIntegral (m `shiftR` k) | k <- [0, 8, 16, 24]])

writtenKind :: MsgNum -> [PBlk] -> Bool
writtenKind mn pbs = case (mn, pbs) of
  (Low 139, PBlk _ [vs] : _)     | Just (VU8 k) <- atIx 4 vs -> k `elem` releaseChatTypes
  (Low 254, _ : PBlk _ [vs] : _) | Just (VU8 k) <- atIx 6 vs -> k `elem` releaseImDialogs
  (Low 188, PBlk _ [vs] : _)     | Just (VFix q) <- atIx 4 vs -> BS.any (/= 0) (masked releaseQuestions q)
  _ -> mn `notElem` [Low 139, Low 254, Low 188]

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
            FZero k  -> if need k  then go more (BS.drop k r) (VFix (BS.take k r) : acc) else short
            FMask _  -> if need 4  then go more (BS.drop 4 r) (VFix (BS.take 4 r) : acc) else short
            FClock   -> if need 8  then go more (BS.drop 8 r) (VFix (BS.take 8 r) : acc) else short
            FSun     -> if need 28 then go more (BS.drop 28 r) (VFix (BS.take 28 r) : acc) else short
            FChan    -> if need 4  then go more (BS.drop 4 r) (VFix (BS.take 4 r) : acc) else short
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
      (FId (IdLearnUnlessU8 j w), VFix b) | Just (VU8 w') <- atIx j vs, w' /= w -> learn b st
      (FV2 TObjBlob, VVar2 b) | mode == Internal, BS.length b >= 84 -> learn (BS.take 16 (BS.drop 68 b)) st   -- = TLearnAt 68
      (FV2 r, VVar2 b) | mode == Release, Just (Just ids) <- lookOf r vs b -> foldl' (flip learn) st ids
      _ -> st

-- | The ids of an avatar's look in this field ('lookIds'); Nothing = the field holds no avatar's look.
lookOf :: TxtRole -> [Val] -> BS.ByteString -> Maybe (Maybe [BS.ByteString])
lookOf r vs b = case r of
  TLook -> Just (lookIds b)
  TLookIfU8 j w | Just (VU8 w') <- atIx j vs, w' == w -> Just (lookIds b)
  TLookTerse j | Just (VVar1 d) <- atIx j vs, BS.length d > 5, BS.index d 5 /= 0 -> Just (lookIds (BS.drop 4 b))
  _ -> Nothing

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
      FZero _ | mode == Release, VFix b <- v -> Just (s, VFix (BS.replicate (BS.length b) 0))
      FClock  | mode == Release, VFix b <- v -> let (s', b') = clockOut s b in Just (s', VFix b')
      FSun    | mode == Release, VFix b <- v -> Just (s, VFix (sunOut b))
      FChan   | mode == Release, VFix b <- v -> let (s', b') = channelOut s b in Just (s', VFix b')
      FId IdPlace | mode == Release, VFix b <- v -> let (s', b') = placeId b s in Just (s', VFix b')
      FId IdNull  | mode == Release, VFix b <- v -> Just (s, VFix (BS.replicate (BS.length b) 0))
      FMask m     | mode == Release, VFix b <- v -> Just (s, VFix (masked m b))
      _     -> Just (s, v)
    onVar mk r vs s v =
      let orig = valBytes v
          idxOf mb = mb >>= \b -> if BS.all (== 0) b then Nothing else idIndex s b
          same x = Just (s, x)
          name t = same (mk (nameVar orig t))
          look = same (if rel && lookOf r vs orig == Just Nothing then mk BS.empty else v)   -- 'subst' puts the stand-ins in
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
        TSmall   | rel && BS.length orig > 8 -> same (mk BS.empty)
                 | otherwise -> same v
        TParticles j | rel       -> let (s', b) = particlesOut (fromMaybe BS.empty (resolve vs (Same j))) s orig in Just (s', mk b)
                     | otherwise -> same v
        TExtra   | rel       -> same (mk (maybe BS.empty fst (extraParamsOut orig)))
                 | otherwise -> same v
        TUrl     | rel       -> let (s', u) = urlVar s orig in Just (s', mk u)
                 | otherwise -> same v
        TOverride | rel       -> fmap (fmap mk) (overrideOut s orig)
                  | otherwise -> same v
        TLook        -> look
        TLookIfU8 {} -> look
        TLookTerse _ -> look
        TBlank     -> same (mk (blankVar orig))
        TFirst ref -> name (standInFirst (idxOf (resolve vs ref)))
        TLast ref  -> name (standInLast  (idxOf (resolve vs ref)))
        TFull ref  -> name (standInFull  (idxOf (resolve vs ref)))
        TNameFixed -> name "Avatar"
        TChatFrom si ti ->
          let isAgent = case atIx ti vs of { Just (VU8 1) -> True; _ -> False }
          in if isAgent then name (standInFull (idxOf (resolve vs (Same si)))) else name "Object"
        TNameValue ref -> let (s', nv) = rewriteNameValue mode s (idxOf (resolve vs ref)) orig in Just (s', mk nv)

-- | RELEASE: a region's clock, in millionths of a second. The sky takes its place in the day from it, so whole days of four
-- hours, the usual length, are taken off: the sun stands where it stood. The place in the four hours stays, so together with the
-- day in the file's header six times of that day are possible, each to the minute. The first value lands on the nearest whole
-- minute (at most 30 seconds of the day away); the later ones keep their distance from it. A value from another clock starts
-- anew.
clockOut :: PrivState -> BS.ByteString -> (PrivState, BS.ByteString)
clockOut st b = (st { psClockBase = Just base }, BS.pack [ fromIntegral (out `shiftR` (8 * i)) | i <- [0 .. 7] ])
  where
    now, day, minute, first :: Integer
    now    = BS.foldr (\x a -> a * 256 + fromIntegral x) 0 b
    day    = 4 * 3600 * 1000000
    minute = 60 * 1000000
    first  = (now `mod` day + minute `div` 2) `div` minute * minute
    (base, out) = case psClockBase st of
      Just o | now >= o, now - o < 28 * day -> (o, now - o)
             | now < o, o - now <= day      -> (o, now - o + day)
      _                                     -> (now - first, first)

-- | RELEASE: a chat channel: each gets the next small number, the same in every message, and keeps its sign. 0, the open
-- chat, stays.
channelOut :: PrivState -> BS.ByteString -> (PrivState, BS.ByteString)
channelOut st b
  | BS.all (== 0) b = (st, b)
  | otherwise       = (st { psChannels = known }, BS.pack [ fromIntegral (out `shiftR` (8 * i)) | i <- [0 .. 3] ])
  where
    next  = Map.size (psChannels st) + 1
    known = Map.insertWith (\_ old -> old) (BS.copy b) next (psChannels st)
    k     = Map.findWithDefault next b known
    out   = if BS.last b >= 0x80 then negate k else k

-- | RELEASE: the sun of the same message: its direction and its angle (four floats) to a 64th, half a degree at most, as they
-- would tell the second of the day too. Nothing reads how fast it moves: zeros.
sunOut :: BS.ByteString -> BS.ByteString
sunOut b = BS.concat [ float (BS.take 4 (BS.drop (4 * i) b)) | i <- [0 .. 3] ] <> BS.replicate 12 0
  where
    float x = let w = castFloatToWord32 (coarse (castWord32ToFloat (BS.foldr (\y a -> a * 256 + fromIntegral y) 0 x)))
              in BS.pack [ fromIntegral (w `shiftR` (8 * i)) | i <- [0 .. 3] ]
    coarse r | abs r < 64 = fromIntegral (round (r * 64) :: Int) / 64
             | otherwise  = 0

-- | RELEASE: the start of a recording, to the day. The records count from the exact start, which the file does not tell.
releaseStartNs :: Word64 -> Word64
releaseStartNs ns = ns - ns `mod` (24 * 3600 * 1000000000)

-- | RELEASE: the materials of drawn faces (GenericStreamingMessage, method 0x4175), LLSD text: walked like a web body and
-- written anew, without a header, as the region writes it. Anything that is not a map drops the record.
overrideOut :: PrivState -> BS.ByteString -> Maybe (PrivState, BS.ByteString)
overrideOut st b = case LLSDS.deserializeNotation b of
  Right v@(LLSDMap _) ->
    let (st', v', _) = cleanLLSD releaseRules webBody hereTop st v
        s = LLSDS.serializeNotation v'
    in Just (st', if "<?" `BS.isPrefixOf` s then BS.drop 1 (BS8.dropWhile (/= '\n') s) else s)
  _ -> Nothing

-- | RELEASE: a particle block. The target of the stream can be a person whom no other record names: it stays when it is null or
-- the object's own id, any other one is a stand-in. The block has two forms, 86 bytes ("LLMessage.PackedParticle86") or
-- with its two sizes ('sizedParticles'); anything else is emptied.
particlesOut :: BS.ByteString -> PrivState -> BS.ByteString -> (PrivState, BS.ByteString)
particlesOut own st b
  | BS.null b                              = (st, b)
  | BS.length b == 86                      = targetAt 52
  | sizedParticles b == Just (BS.length b) = targetAt 56
  | otherwise                              = (st, BS.empty)
  where
    targetAt o =
      let target    = BS.take 16 (BS.drop o b)
          (st', t)  = placeId target st
      in if target == own then (st, b) else (st', BS.concat [BS.take o b, t, BS.drop (o + 16) b])

-- | How long the particle block at the front is, in the form with sizes: 68, the 68 bytes of the source, n, the n of a particle.
sizedParticles :: BS.ByteString -> Maybe Int
sizedParticles b = do
  guard (BS.length b >= 76 && rdW32 b 0 == 68)
  let n = 76 + fromIntegral (rdW32 b 72)
  guard (BS.length b >= n)
  pure n

-- | RELEASE: the extra parameters of an object, a count and then (type 2, size 4, data) each, and what stands behind them. The
-- types on the list are shape, light and material: sizes, colours and the ids of pictures and meshes. The data of any other type
-- becomes zeros. 'Nothing' = it doesn't parse.
extraParamsOut :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
extraParamsOut b0 = do
  (n, r0) <- BS.uncons b0
  let go :: Int -> BS.ByteString -> [BS.ByteString] -> Maybe (BS.ByteString, BS.ByteString)
      go 0 r acc = Just (BS.concat (reverse acc), r)
      go k r acc = do
        guard (BS.length r >= 6)
        let size = fromIntegral (rdW32 r 2) :: Int
            body = BS.take size (BS.drop 6 r)
        guard (BS.length body == size)
        go (k - 1) (BS.drop (6 + size) r)
           ((if rdW16 r 0 `elem` releaseExtraParams then body else BS.replicate size 0) : BS.take 6 r : acc)
  go (fromIntegral n) r0 [BS.singleton n]

-- | [KEEP-LIST] RELEASE: flexible, light, sculpt, light picture, mesh, animated mesh, render material, reflection probe.
releaseExtraParams :: [Int]
releaseExtraParams = [0x10, 0x20, 0x30, 0x40, 0x60, 0x70, 0x80, 0x90]

-- | RELEASE: an address in a message, by the rules of a request's address; the NUL at its end stays.
urlVar :: PrivState -> BS.ByteString -> (PrivState, BS.ByteString)
urlVar st b
  | BS.null u = (st, b)
  | otherwise = let (st', u') = filterHttpUrlRelease st (BS8.unpack u) in (st', BS8.pack u' <> BS.take 1 nul)
  where (u, nul) = BS.break (== 0) b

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
-- 4, 1 tree byte else 0 ScratchPad (size 4, length 4, data; the length counts, as in Linden's viewer),
-- 2 Text NUL-string + TextColor 4, 9 MediaURL NUL-string,
-- 3 particles 86, ExtraParams (count, then [type 2, size 4, data]), 4 Sound 25, 8 NameValue
-- NUL-string, then path 16 + profile 7, TextureEntry (size 4), 6 texture animation (size 4), 10 particles with their
-- sizes. Nothing behind that is written.
-- Hover text -> empty, MediaURL -> token, NameValue -> stand-in names ('rewriteNameValue'; an
-- avatar's FullID is learned first, as the full ObjectUpdate does), a ScratchPad -> empty at any length,
-- particles and extra parameters by 'particlesOut' and 'extraParamsOut'. STRICTER than the decoder:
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
  off3 <- if bit 1 then fixedIf True 1 off2 else if bit 0 then fixedIf True 4 off2 >>= sized else pure off2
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
  let (st3, ptOut) = particlesOut fullId st2 (slice off5 (off6 - off5))
  (exOut, behind) <- extraParamsOut (BS.drop off6 b)
  let off7 = len - BS.length behind
  off8 <- fixedIf (bit 4) 25 off7
  (st4, nvOut, off9) <-
    if bit 8 then do e <- nulEnd off8
                     let ix = if BS.all (== 0) fullId then Nothing else idIndex st3 fullId
                         (s', nv) = rewriteNameValue Release st3 ix (slice off8 (e - off8))
                     pure (s', nv, e)
             else pure (st3, BS.empty, off8)
  guard (len >= off9 + 27)
  off10 <- sized (off9 + 23)
  looks <- if BS.index b 20 == 47 then lookIds (slice (off9 + 27) (off10 - off9 - 27)) else pure []
  off11 <- if bit 6 then sized off10 else pure off10
  (st5, ptNew) <- if bit 10 then fmap (particlesOut fullId st4 . slice off11) (sizedParticles (BS.drop off11 b))
                            else pure (st4, BS.empty)
  let padOut | bit 0 && not (bit 1) = BS.replicate 8 0            -- size 0, length 0
             | otherwise            = slice off2 (off3 - off2)    -- the tree byte, or nothing
  pure ( foldl' (flip learn) st5 looks
       , BS.concat [ BS.take 68 b, BS.replicate 16 0, slice 84 (off2 - 84)   -- whose it is: null
                   , padOut, textOut, urlOut, ptOut, exOut, slice off7 (off8 - off7), nvOut
                   , slice off9 (off11 - off9), ptNew ] )
  where
    len = BS.length b
    slice o n = BS.take n (BS.drop o b)
    u32At :: Int -> Word32
    u32At o = foldr (\i a -> a * 256 + fromIntegral (BS.index b (o + i))) 0 [0 .. 3]
    fixedIf c n o = if c then guard (len >= o + n) >> pure (o + n) else pure o
    nulEnd o = fmap (\i -> o + i + 1) (BS.elemIndex 0 (BS.drop o b))
    sized o = do guard (len >= o + 4)          -- the end of a field with its size in front
                 fixedIf True (4 + fromIntegral (u32At o)) o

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
-- [G4] The sim sends @DisplayName STRING RW DS <name>@ ahead of FirstName / LastName on every avatar.
-- [RELEASE-FILTER] In RELEASE mode the NameValue is
-- an ALLOWLIST. A line whose key is not one of the four above and not a well-formed AttachItemID is
-- REMOVED whole (key and value), so a key the sim adds later cannot carry a name through. Empty
-- lines stay. The internal mode keeps the denylist above (fleet recordings unchanged).
-- AttachItemID names the own inventory item an attachment belongs to, one person's thing: in the release it is the stand-in
-- that the item has in every other place ('placeId'), so a replay still finds what is worn.
rewriteNameValue :: Mode -> PrivState -> Maybe Int -> BS.ByteString -> (PrivState, BS.ByteString)
rewriteNameValue mode st0 mk orig =
  let (core, nuls) = BS.spanEnd (== 0) orig
      ls = BS8.split '\n' core
      (st1, back) = foldl' (\(s, acc) l -> let (s', ml) = line s l in (s', maybe acc (: acc) ml)) (st0, []) ls
      ls' = reverse back
  in (st1, if ls' == ls then orig else BS8.intercalate "\n" ls' <> nuls)
  where
    line s l =
      let key = BS8.takeWhile (/= ' ') l
          newVal = case key of
            "FirstName"   -> Just (standInFirst mk)
            "LastName"    -> Just (standInLast mk)
            "DisplayName" -> Just (standInFull mk)
            "Title"       -> Just ""
            _           -> Nothing
      in case newVal of
           Nothing
             | mode == Release, [k@"AttachItemID", _, _, _, item] <- BS8.split ' ' l, Just b <- uuidFromText item ->
                 let (s', b') = placeId b s in (s', Just (k <> " STRING RW SV " <> uuidTextLower b'))
             | mode == Release && not (BS.null l) -> (s, Nothing)
             | otherwise -> (s, Just l)
           Just nv ->
             let parts = BS8.split ' ' l
             in (,) s $ Just $ if length parts >= 5
                  then BS8.unwords (take 4 parts) <> " " <> BS8.pack nv
                  else key <> " STRING RW SV " <> BS8.pack nv

-- ============================================================
-- UDP filter
-- ============================================================

-- | Filter one datagram (receive or send; layouts are direction-free). 'Nothing' = drop the record.
filterUdp :: PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdp = filterUdpIn Internal

-- | RELEASE recorder (Duet item 77): DENY BY DEFAULT. A datagram is written only when its message stands in 'releaseLayoutFor'
-- or 'layoutFor', by the release roles of its fields (text -> token, hover text -> empty, compressed object blobs
-- rewritten), and without anything behind its last field. Anything else -- another message, an undecodable number, a
-- datagram that doesn't parse -- is DROPPED (psDropped).
filterUdpRelease :: PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdpRelease = filterUdpIn Release

-- | RELEASE, as the recorder calls it: the filter, then the packet numbers. In another region the viewer's own numbers begin again (at 3,
-- the two before it are the login's and do not come here), and the region's too: then the old ones of both ways are forgotten, whether
-- this datagram is written or not.
filterUdpReleaseOn :: Way -> PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdpReleaseOn way@(Way out over) st raw = case filterUdpRelease st0 raw of
    (st', Just pkt) -> numbered way pkt st'
    nothing         -> nothing
  where
    (old, again) = numberOf raw
    highest = case Map.lookup way (psNumbers st) of { Just (Numbers _ known) | Just (k, _) <- IntMap.lookupMax known -> k; _ -> 0 }
    begins  = out && BS.null over && not again && (old < 4 || old + 64 < highest)
    forget (Way _ o) n@(Numbers next _) = if BS.null o then Numbers next IntMap.empty else n
    st0     = if begins then st { psNumbers = Map.mapWithKey forget (psNumbers st) } else st

-- | The number of a datagram, and whether it is marked as sent again.
numberOf :: BS.ByteString -> (Int, Bool)
numberOf pkt = (BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 (BS.take 4 (BS.drop 1 pkt)), BS.any (`testBit` 5) (BS.take 1 pkt))

-- | Which way a datagram goes (True: from the recorder's viewer) and over which connection: "" to the region they are in, else a
-- neighbour's record without its action and payload.
data Way = Way !Bool !BS.ByteString deriving (Eq, Ord, Show)

-- | The next number of one way of a connection, and the new numbers of its last datagrams by the old ones.
data Numbers = Numbers !Word32 !(IntMap.IntMap Word32)

-- | RELEASE: each way of a connection counts what is written of it, so no number shows where a datagram was left out, nor where one was
-- lost that evening. One that is sent again keeps the number it has. Acknowledgements name the new numbers; a PacketAck that names only
-- datagrams that are not written is not written either.
numbered :: Way -> BS.ByteString -> PrivState -> (PrivState, Maybe BS.ByteString)
numbered way@(Way out over) pkt st = case acks of
    Just (_, PBlk _ []) -> (st { psDropped = psDropped st + 1 }, Nothing)
    Just (p, named)     -> written (joinUdp p (BS.take 4 (upBody p) <> serLayout [named] BS.empty))
    Nothing             -> written pkt
  where
    given w = Map.findWithDefault (Numbers 1 IntMap.empty) w (psNumbers st)
    Numbers next known = given way
    Numbers _ theirs   = given (Way (not out) over)
    (old, again) = numberOf pkt
    -- A neighbour's things take only what is newer than what they have ('Viewer.ChildObjectState'): a datagram of a neighbour that
    -- comes late gets the number of the next one above it.
    new = case IntMap.lookupGE old known of
      Just (k, n) | if out || BS.null over then again && k == old else k - old < 5000 -> n
      _ -> next
    bytes = LBS.toStrict . B.toLazyByteString
    written q =
      let later = IntMap.insert old new known
          kept  = if new .&. 1023 == 0 then IntMap.filter (\n -> n + 5000 > new) later else later   -- the last five thousand stay
      in ( st { psNumbers = Map.insert way (Numbers (max next (new + 1)) kept) (psNumbers st) }
         , Just (BS.take 1 q <> bytes (B.word32BE new) <> BS.drop 5 q) )
    acks = do
      guard (BS.pack [255, 255, 255, 251] `BS.isPrefixOf` BS.drop 6 pkt)
      p <- splitUdp pkt
      (PBlk many rows : _, _) <- parseLayout [Many [FFix 4]] (BS.drop 4 (upBody p))
      let le b = BS.foldr (\x n -> n * 256 + fromIntegral x) 0 b :: Int
      Just (p, PBlk many [ [VFix (bytes (B.word32LE n))] | [VFix b] <- rows, Just n <- [IntMap.lookup (le b) theirs] ])

-- | [GROUP-ID M1] 2026-12-20 (lane-SUITE; DEVTOOLS review M1, Envy: DROP, deny is the safer default).
-- Messages that HAVE a layout but the release writer drops anyway: a group's member list (Low 367
-- GroupMembersReply: other people's agent ids) and its notices list (Low 59 GroupNoticesListReply).
-- The viewer reads them only to fill the Groups panel (UdpCircuit.hs dispatch, Low 367 / Low 59);
-- replay needs neither.
-- [PROFILE-IMAGES] 2026-12-20 (lane-SUITE; Fable privacy audit R2, Envy GO 08:4x): + Low 171
-- AvatarPropertiesReply. Its ImageID / FLImageID (a person's profile photo and "first life" photo) are
-- fix16, kept as received, and anyone can fetch a texture by id. The viewer reads it only for the profile
-- panel; replay needs none.
-- + Low 235 / 236 UUIDNameRequest / UUIDNameReply: the viewer asks for the names of owners of land and things when it meets
-- them; in a replay a person's name is made from the stand-in itself ('Viewer.NameLookup.standInName').
-- + Low 218 / 219 ParcelDwellRequest / ParcelDwellReply: which land the recorder looked at and how much traffic it has; only
-- About Land shows it, no picture needs it.
-- A record that is not written teaches nothing ('filterUdpIn'), nor does a link in a text that is not written as an address
-- ('filterHttpUrlRelease'): the numbers of the stand-ins stand in the file in order, none missing.
releaseUdpDropTypes :: [MsgNum]
releaseUdpDropTypes = [Low 367, Low 59, Low 171, Low 235, Low 236, Low 218, Low 219]

filterUdpIn :: Mode -> PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)
filterUdpIn mode st raw = case splitUdp raw of
  Nothing | mode == Release -> dropIt st   -- a runt: header bytes only, nothing to carry
          | otherwise       -> (st, Just raw)
  -- Byte 5 runs past the datagram: the receiver drops it. Release: drop (deny by default).
  -- Internal: ids substituted, nothing parsed (as for an undecodable message number).
  Just parts | Nothing <- upExtra parts ->
    if mode == Release then dropIt st else finish st parts (upBody parts) (upBody parts)
  Just parts0 ->
    let parts = if mode == Release then withoutAcks parts0 else parts0
        body = upBody parts
    in case decodeMsgNum body of
      Nothing
        | mode == Release -> dropIt st
        | otherwise       -> finish st parts body body
      Just (mn, w)
        | mode == Release && mn `elem` releaseUdpDropTypes -> dropIt st
        -- GenericStreamingMessage: only the material override (Method U16 LE = 0x4175) is known to carry no words.
        | mode == Release && mn == High 31 && BS.take 2 (BS.drop w body) /= BS.pack [0x75, 0x41] -> dropIt st
      Just (mn, w) -> case (if mode == Release then releaseLayoutFor mn else layoutFor mn) of
        Nothing
          | mode == Release -> dropIt st
          | otherwise       -> finish st parts body body
        Just blks ->
          let payload = BS.drop w body
          in case parseLayout blks payload of
            -- [FAIL-CLOSED] In Release a message that does not parse by its layout is DROPPED whatever its roles.
            Nothing
              | mode == Release || layoutSensitiveIn mode blks -> dropIt st
              | otherwise                                      -> finish st parts body body
            Just (pbs, _) | mode == Release, not (writtenKind mn pbs) -> dropIt st
            Just (pbs, tl) ->
              let st1 = learnParsed mode blks pbs st
              in case rewriteParsedIn mode st1 blks pbs of
                   Nothing -> dropIt st1
                   Just (st2, pbs', nred) ->
                     let rest  = if mode == Release then BS.empty else tl
                         body1 = if nred == 0 && BS.length rest == BS.length tl then body
                                 else BS.take w body <> serLayout pbs' rest
                     in finish st2 { psRedacted = psRedacted st2 + nred } parts body body1
  where
    dropIt s = let s' = if mode == Release then st else s   -- release: a record that is not written teaches nothing
               in (s' { psDropped = psDropped s' + 1 }, Nothing)
    finish st' parts body0 body1 =
      let body2 = subst st' body1
      in if mode /= Release && body2 == body0 && not (upExtraTaken parts) then (st', Just raw) else (st', Just (joinUdp parts body2))

-- ============================================================
-- LLSD filter (event queue bodies, LLSD HTTP bodies)
-- ============================================================

lowerKey :: String -> String
lowerKey = map toLower

-- | Keys whose value is an agent (or an agent-derived session) id.
idKeys :: [String]
idKeys =
  [ "agent_id", "agentid", "agent-id"   -- EstablishAgentCommunication spells it with a hyphen
  , "avatar_id", "avatarid", "from_id", "fromid", "from_agent_id", "fromagentid"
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

-- | [KEEP-LIST] What the release walk is told. The writer always uses 'releaseRules'; the selftest's NEG
-- runs switch one part off.
data ReleaseRules = ReleaseRules
  { rrAssetKeys :: [String]   -- keys whose ids are zeroed ('releaseAssetIdKeys')
  , rrKeepOnly  :: !Bool      -- ids, binaries, dates, field names and address parts stay only when a list names them
  }

releaseRules :: ReleaseRules
releaseRules = ReleaseRules releaseAssetIdKeys True

-- | The place an LLSD value stands in: an event name, or one of these two.
webBody, materialBlock :: String
webBody       = "(web)"
materialBlock = "(materials)"   -- the opened @Zipped@ block of a RenderMaterials request or answer

-- | [KEEP-LIST] RELEASE: the ids that stay as they are: place, keys (lower-cased), why a replay needs them. An id
-- under any other key is a stand-in. (Persons, groups, sessions and access links are learned and swapped before this list
-- is asked; own-inventory asset ids are zeroed.)
releaseKeepIds :: [(String, [String], String)]
releaseKeepIds =
  [ (webBody, ["region_id"], "the region an environment answer belongs to")
  , (webBody, ["bloom_id", "cloud_id", "halo_id", "moon_id", "rainbow_id", "sun_id"], "pictures of the sky")
  , (webBody, ["normal_map", "transparent_texture"], "pictures of the water")
  , (webBody, ["tex"], "pictures of a drawn face (material override)")
  , ("ObjectAnimation", ["sender", "id", "animid"], "the object that moves and the animation it plays")
  , (materialBlock, ["(top)", "id", "normmap", "specmap"], "materials of drawn faces and their pictures")
  ]

-- | [KEEP-LIST] RELEASE: the names of own items and folders. The names stay; the ids are one person's and the same in every
-- recording, so they are stand-ins, one for an item in all places: the tree holds, and what is worn is found by its item.
releaseInventoryIds :: [String]
releaseInventoryIds = words "item_id linked_id folder_id parent_id category_id itemid folderid parentid"

-- | [KEEP-LIST] RELEASE: field names whose number is a date: written as 0.
releaseTimeNames :: [String]
releaseTimeNames = ["created_at"]

-- | RELEASE: field names whose number says something about the recorder: how much of a piece of land is theirs, how they came;
-- and what kind of owner a piece of land has.
-- Written as 0.
releaseOwnNumbers :: [String]
releaseOwnNumbers = words "selfcount othercount publiccount teleportflags isgroupowned"

-- | RELEASE: field names under which stands whose a thing or a piece of land is. Written as null, and not learned.
releaseOwnerKeys :: [String]
releaseOwnerKeys = words "owner_id ownerid creator_id creatorid last_owner_id lastownerid group_id groupid authbuyerid auth_buyer_id"

-- | RELEASE: the owners out of an event or a web body, before anything in it is learned. An owner's name is left out with its field:
-- beside a name the id of the thing would be taken for a person's.
hideOwners :: LLSD -> LLSD
hideOwners v = case v of
  LLSDMap m   -> LLSDMap (Map.mapWithKey field (Map.filterWithKey (\k _ -> lowerKey k `notElem` ["owner_name", "ownername"]) m))
  LLSDArray a -> LLSDArray (V.map hideOwners a)
  _           -> v
  where
    field k x
      | lowerKey k `elem` releaseOwnerKeys = none x
      | otherwise = hideOwners x
    none x = case x of
      LLSDUUID _  -> LLSDUUID (LLUUID (BS.replicate 16 0))
      LLSDArray a -> LLSDArray (V.map none a)
      LLSDString s | Just _ <- uuidFromText (BS8.pack s) -> LLSDString "00000000-0000-0000-0000-000000000000"
      _           -> hideOwners x

keepIdSet :: Set.Set (String, String)
keepIdSet = Set.fromList [ (p, k) | (p, ks, _) <- releaseKeepIds, k <- ks ]

-- | [KEEP-LIST] RELEASE: binaries longer than 8 bytes that stay (up to 8 bytes is a number: flags, a region handle).
releaseKeepBinaries :: [(String, String, String)]
releaseKeepBinaries =
  [ ("ParcelProperties", "bitmap", "the outline of a parcel")
  , ("__OpenGirlChildRegionV1", "payload", "a neighbour's datagram or event, filtered before this ('filterChildRecordWith')")
  , ("__BabygirlChildRegionV1", "payload", "the same under the old name")
  ]

-- | [KEEP-LIST] RELEASE: keys whose text is one word out of a closed set; any other text under them is a token.
releaseKeepWords :: Map.Map String [String]
releaseKeepWords = Map.fromList
  [ ("type",       ["sky", "water", "day", "daycycle"])
  , ("action",     ["open", "close", "recv", "sent", "eqg"])
  , ("method",     ["GLTFMaterialOverride"])
  , ("transition", ["ENTER", "LEAVE"])
  , ("simaccess",  ["PG", "M", "A", "Mature", "Adult", "General", "Moderate"])
  ]

-- | [KEEP-LIST] RELEASE: keys whose text is an address of one of the session's services: the capability names our viewer
-- asks for (see 'releaseLlsdKeepKeys') and the two spellings of a region's seed. The address goes through
-- 'filterHttpUrlRelease'.
releaseUrlKeys :: Set.Set String
releaseUrlKeys = Set.fromList (map lowerKey (takeWhile (/= "sim-ip-and-port") releaseLlsdKeepKeys))
                 `Set.union` Set.fromList ["seed-capability", "seedcapability"]

-- | [KEEP-LIST] RELEASE: maps whose keys are words people wrote (the frames of a day). Always tokens; 'key_name', which points
-- at a frame, becomes the same token, so the join stays.
releaseNamedMaps :: [String]
releaseNamedMaps = ["frames"]

-- | [KEEP-LIST] RELEASE: the field names that are written as they are (lower-cased). A name off this list becomes a token.
releaseFieldNames :: Set.Set String
releaseFieldNames = Set.unions
  [ releaseUrlKeys
  , Set.fromList (map lowerKey (releaseLlsdKeepKeys ++ idKeys ++ map fst nameKeys ++ textKeys ++ releaseAssetIdKeys ++ releaseGroupIdKeys))
  , Set.fromList [ k | (_, ks, _) <- releaseKeepIds, k <- ks ]
  , Set.fromList (releaseInventoryIds ++ releaseTimeNames)
  , Set.fromList [ k | (_, k, _) <- releaseKeepBinaries ]
  , Map.keysSet releaseKeepWords
  , Set.fromList (words releaseOtherNames)
  ]

-- | Field names with nothing to keep under them but numbers, tokens and further maps: what the grid sends and our readers
-- read (census of our own recordings).
releaseOtherNames :: String
releaseOtherNames = unwords
  [ "__opengirlunreadnumbers aabbmax aabbmin agent_updates agentgroupdataupdate alertinfo alphamaskcutoff ambient"
  , "animationlist animsequenceid anyavsounds area auto-scale auto_scale base_mask bloom_id blue_density blue_horizon"
  , "blur_multiplier blurmultiplier body build bulkupdateinventory category chatterboxinvitation"
  , "chatterboxsessionagentlistupdates chatterboxsessioneventreply chatterboxsessionstartreply close closed"
  , "cloud_color cloud_id cloud_scale cloud_shadow created_at crossedregion"
  , "damage datagram-decode day_cycle day_hash day_length day_offset daycycle default density_multiplier desc"
  , "description diffusealphamode distance_multiplier enablesimulator env_version envintensity environment epoch eqg"
  , "error establishagentcommunication event events everyone_mask extraparams fail flags fly folderdata folders"
  , "frames fresnel_offset fresnel_scale fresneloffset fresnelscale gamma generation genericmessage glow group_mask"
  , "groupavsounds groupdata groupname groupprims halo_id handle handoff haze_density haze_horizon home inf info"
  , "instantmessage integer inv_type ip is_default isgroupowned item_id itemdata items key key_keyframe l1"
  , "landing_type landingtype landmarks largegenericmessage legacy_haze lightnorm linked_id liverez local_id localid"
  , "logout lookat mask material max_y media_desc media_height media_id media_loop media_type media_url media_width"
  , "mediaautoscale mediadata mediadesc mediaheight mediaid medialoop mediatype mediaurl mediawidth message-apply"
  , "message-decode message_params moon_brightness moon_id moon_rotation moon_scale music_url musicurl nan"
  , "next_owner_mask no none normal_map normal_map_wave1 normal_map_wave2 normal_scale normmap normoffsetx"
  , "normoffsety normrepeatx normrepeaty normrotation normscale not-open obscure_media obscure_music obscuremedia"
  , "obscuremusic off ok on open othercount otherprims own owner_mask ownerprims parcel_flags parcel_id parceldata"
  , "parcelenvironmentblock parcelextendedflags parcelflags parceloverlay parent_id pass_hours pass_price passhours"
  , "passprice permissions port position publiccount push rainbow_id real reason recv region region_id regiondata"
  , "regionhandle regionsizex regionsizey requestresult return rez run sale_info sale_price sale_type saleprice"
  , "scale_above scale_below scaleabove scalebelow script seeavs selectedprims selfcount sent sequenceid simip"
  , "simport simulatorinfo simwidetotalprims sky skysettings snapselection snapshot_id snapshotid socket-connect"
  , "socket-open speccolor specexp specmap specoffsetx specoffsety specrepeatx specrepeaty specrotation stand"
  , "star_brightness start stop success sun_id sun_rotation sun_scale sunlight_color task teleportfailed"
  , "teleportfinish teleportflags teleportlocal temp_session_id terminal totalprims touch touch-start touch-stop"
  , "track_altitudes tracks transient underwater_fog_mod underwaterfogmod unknown unpack use-circuit user_location"
  , "user_look_at userlocation userlookat uuid wait water water_fog_color water_fog_density"
  , "water_fog_density_exponent waterfogcolor waterfogdensity watersettings wave1_direction wave1dir wave2_direction"
  , "wave2dir wear yes zipped"
  , "ti o s r"   -- where a picture lies on a face with a material (GenericStreamingMessage)
  ]

-- | What may stay where the walk stands (the elements of an array inherit it).
data Here = Here
  { hText  :: !TextRule
  , hId    :: !Bool   -- ids
  , hBin   :: !Bool   -- binaries
  , hNames :: !Bool   -- the keys of this map are words people wrote
  , hNums  :: !Bool   -- numbers
  , hOwn   :: !Bool   -- in a record of an own item or folder: its words get tokens of their own, so an item and a thing in the
                      -- world with the same name don't show the same token; its version number is 0
  }

data TextRule = TextStays | TextAddress | TextWord ![String] | TextHostPort | TextToken

hereTop :: Here
hereTop = Here TextToken False False False False False

hereFor :: ReleaseRules -> String -> String -> LLSD -> Here
hereFor rr place lk x = Here
  { hText  = textRule
  , hId    = Set.member (place, lk) keepIdSet
  , hBin   = or [ p == place && k == lk | (p, k, _) <- releaseKeepBinaries ]
  , hNames = lk `elem` releaseNamedMaps
  , hNums  = not (rrKeepOnly rr) || (lk `notElem` releaseTimeNames && lk `notElem` releaseOwnNumbers)
  , hOwn   = False }
  where
    textRule
      | not (rrKeepOnly rr) = if releaseKeptChild lk x then TextStays else TextToken
      | isStr x && (lk `elem` map fst nameKeys || lk `elem` textKeys) = TextStays   -- 'rewriteLLSD' has put a stand-in there
      | Set.member lk releaseUrlKeys = TextAddress
      | lk == "sim-ip-and-port" = TextHostPort
      | Just ws <- Map.lookup lk releaseKeepWords = TextWord ws
      | otherwise = TextToken
    isStr (LLSDString _) = True
    isStr _              = False

-- | RELEASE: the walk over an event or web body after names, chat and learned ids were rewritten ('rewriteLLSD').
-- Every text becomes its capture token unless its key keeps it; [KEEP-LIST] an id, a binary, a date and a field name stay only
-- when a list names them. Returns the number of values changed.
-- [ASSET-ID] 2026-12-21: under 'rrAssetKeys' every UUID is ZEROED instead ('zeroAssetIds'), unless the map is an inventory
-- LINK ('isInvLink').
tokenLLSD :: ReleaseRules -> String -> Here -> PrivState -> LLSD -> (PrivState, LLSD, Int)
tokenLLSD rr place here st v = case v of
  LLSDMap m ->
    let link = isInvLink m
        own  = hOwn here || any ((`elem` releaseInventoryIds) . lowerKey) (Map.keys m)
        step (s, acc, n) (k, x) =
          let lk = lowerKey k
              (s0, k', nk) = fieldName s k lk
              (s1, x', nx)
                | lk `elem` rrAssetKeys rr && not (link && lk `elem` linkTargetKeys) = zeroAssetIds rr place s0 x
                | rrKeepOnly rr, lk == "zipped", LLSDBinary z <- x = zippedBlock rr s0 z
                | otherwise = let h = hereFor rr place lk x   -- nothing reads a number whose name is a stand-in
                              in tokenLLSD rr place h { hNums = hNums h && nk == 0 && not (own && lk == "version"), hOwn = own } s0 x
          in (if lk == "day_length" then noteDay x s1 else s1, Map.insert k' x' acc, n + nk + nx)
        (st', m', cnt) = foldl' step (st, Map.empty, 0) (Map.toList m)
    in (st', LLSDMap m', cnt)
  LLSDArray a ->
    let step (s, acc, n) x = let (s', x', n') = tokenLLSD rr place here s x in (s', x' : acc, n + n')
        (st', xs, cnt) = V.foldl' step (st, [], 0) a
    in (st', LLSDArray (V.fromList (reverse xs)), cnt)
  LLSDString s -> text LLSDString s
  LLSDURI s    -> text LLSDURI s
  LLSDUUID (LLUUID b)
    | rrKeepOnly rr, not (hId here), (st', b') <- placeId b st, b' /= b -> (st', LLSDUUID (LLUUID b'), 1)
  LLSDBinary b
    | rrKeepOnly rr, BS.length b > 8 || not (BS.null b || hNums here), not (hBin here), not (hId here && BS.length b == 16)
        -> (st, LLSDBinary BS.empty, 1)
  LLSDInteger i | rrKeepOnly rr, i /= 0, not (hNums here) -> (st, LLSDInteger 0, 1)
  LLSDReal r    | rrKeepOnly rr, r /= 0, not (hNums here) -> (st, LLSDReal 0, 1)
  LLSDBool True | rrKeepOnly rr, not (hNums here) -> (st, LLSDBool False, 1)
  LLSDDate (LLDate d)
    | rrKeepOnly rr, d /= 0 -> (st, LLSDDate (LLDate 0), 1)
  _ -> (st, v, 0)
  where
    fieldName s k lk
      | not (rrKeepOnly rr) || null k = (s, k, 0 :: Int)
      | Just b <- uuidFromText (BS8.pack k) =
          if place == materialBlock && hId here then (s, k, 0)   -- the materials of drawn faces, listed by their ids
            else let (s', b') = placeId b s in if b' == b then (s, k, 0) else (s', BS8.unpack (uuidTextLower b'), 1)
      | not (hNames here) && Set.member lk releaseFieldNames = (s, k, 0)
      | otherwise = let (s', t) = tokenOf s (TE.encodeUtf8 (T.pack k)) in (s', t, 1)
    text mk s
      | null s = same
      | Just b <- uuidFromText (BS8.pack s) =
          if not (rrKeepOnly rr) || hId here then same
            else let (st', b') = placeId b st in if b' == b then same else (st', mk (BS8.unpack (uuidTextLower b')), 1)
      | otherwise = case hText here of
          TextStays -> same
          TextWord ws | s `elem` ws -> same
          TextHostPort | all (\c -> isDigit c || c `elem` (".:" :: String)) s -> same
          TextAddress | "http://" `isPrefixOf` s || "https://" `isPrefixOf` s ->
            let (st', s') = filterHttpUrlRelease st s in (st', mk s', if s' == s then 0 else 1)
          _ -> let (st', t) = tokenOf st ((if hOwn here then "\0own" else BS.empty) <> TE.encodeUtf8 (T.pack s)) in (st', mk t, 1)
      where same = (st, v, 0)

-- | RELEASE: a place's day that is not four hours long is noted: 'clockOut' takes days of four hours off, so the sun of this
-- place stands elsewhere in a replay.
noteDay :: LLSD -> PrivState -> PrivState
noteDay x st = case x of
  LLSDInteger i -> add (fromIntegral i)
  LLSDReal r    -> add (round r)
  _             -> st
  where add n | n == 14400 = st
              | otherwise  = st { psOtherDays = IntSet.insert n (psOtherDays st) }

-- | What the recorder says about it when it closes the file; 'Nothing' when every day was four hours long.
otherDaysLine :: PrivState -> Maybe String
otherDaysLine st
  | IntSet.null (psOtherDays st) = Nothing
  | otherwise = Just ("day_length=" ++ intercalate "," (map show (IntSet.toList (psOtherDays st)))
                      ++ " seconds in this recording: a replay shows the sun of such a place elsewhere than it stood")

-- | [KEEP-LIST] The @Zipped@ block of a RenderMaterials request or answer: opened (at most 16 MB), walked like any other body,
-- and packed again, as the viewer packs its own requests. A block that does not open drops the record (the writer catches
-- the error), one that does not parse is emptied.
zippedBlock :: ReleaseRules -> PrivState -> BS.ByteString -> (PrivState, LLSD, Int)
zippedBlock rr st z
  | BS.null z = (st, LLSDBinary z, 0)
  | otherwise = case LLSDS.deserialize (if headed then raw else LLSDS.binaryHeader <> raw) of
      Left _   -> (st, LLSDBinary BS.empty, 1)
      Right v0 ->
        let (st', v', n) = cleanLLSD rr materialBlock (hereFor rr materialBlock "(top)" v0) st v0
        in (st', LLSDBinary (pack v'), n)
  where
    raw    = LBS.toStrict (LBS.take (16 * 1024 * 1024) (Zlib.decompress (LBS.fromStrict z)))
    headed = "<?" `BS.isPrefixOf` raw
    pack v' = let s = LLSDS.serializeBinary v'
              in LBS.toStrict (Zlib.compress (LBS.fromStrict (if headed then s else BS.drop (BS.length LLSDS.binaryHeader) s)))

-- | RELEASE: what every body goes through, a web answer, an opened block, a material override: learn its ids, put the
-- stand-ins for names and chat in, then the walk.
cleanLLSD :: ReleaseRules -> String -> Here -> PrivState -> LLSD -> (PrivState, LLSD, Int)
cleanLLSD rr place here st v0 =
  let v = if rrKeepOnly rr then hideOwners v0 else v0
      st1 = learnLLSD v (learnGroupIdsLLSD v st)   -- [GROUP-ID] inventory permissions group_id
      (v1, n)      = rewriteLLSD st1 v
      (st2, v2, k) = tokenLLSD rr place here st1 v1
  in (st2, v2, n + k)

-- | [ASSET-ID] RELEASE: LLSD keys (lower-cased) whose value
-- is an OWN-INVENTORY ASSET id: the inventory caps' @asset_id@ (FetchInventoryDescendents2 / FetchInventory2
-- / FetchLibDescendents2 / InventoryAPIv3 items and their thumbnails), the allow-listed EQ
-- BulkUpdateInventory's @AssetID@, and an upload / save reply's @new_asset@ (NewFileAgentInventory,
-- UpdateMaterialAgentInventory ...). What a person owns doesn't belong into a recording. The
-- value is ZEROED (null UUID, same LLSD form), not swapped for a stand-in: replay never fetches by it.
-- @shadow_id@ is the asset id of an item without full rights, in another form. @thumbnail_id@ is the picture of an item or a
-- folder (the flat form of the @thumbnail@ map).
-- Not in the internal filter (fleet recordings unchanged).
releaseAssetIdKeys :: [String]
releaseAssetIdKeys = ["asset_id", "assetid", "new_asset", "shadow_id", "thumbnail_id"]

-- | The keys under which a LINK names its target item ('isInvLink'); only these are not zeroed for a link.
linkTargetKeys :: [String]
linkTargetKeys = ["asset_id", "assetid"]

-- | [ASSET-ID] An inventory LINK (asset type 24 = link, 25 = folder link; key @type@ / @Type@) points at
-- its target ITEM through @asset_id@ (Viewer.Inventory, Viewer.AttachmentRez): an inventory item id, not
-- an asset. It is not zeroed: it gets the stand-in the item has, so replay still resolves links
-- (the outfit's links name what is worn). A type that is absent or not an integer is not a link
-- (fail closed: the id is zeroed).
isInvLink :: Map.Map String LLSD -> Bool
isInvLink m = or [ t == 24 || t == 25 | (k, LLSDInteger t) <- Map.toList m, lowerKey k == "type" ]

-- | [ASSET-ID] Zero every UUID in a value under an asset key: an 'LLSDUUID' and a string that parses as a
-- UUID (either case) become the null UUID in the same form; an array is walked; anything else takes the
-- normal token walk (a non-UUID string is tokened). An id that is already null counts as no change.
zeroAssetIds :: ReleaseRules -> String -> PrivState -> LLSD -> (PrivState, LLSD, Int)
zeroAssetIds rr place st x = case x of
  LLSDUUID (LLUUID b)
    | b /= nullId -> (bump st, LLSDUUID (LLUUID nullId), 1)
  LLSDString s
    | Just b <- uuidFromText (BS8.pack s), b /= nullId -> (bump st, LLSDString nullText, 1)
  LLSDArray a ->
    let step (s, acc, n) y = let (s', y', n') = zeroAssetIds rr place s y in (s', y' : acc, n + n')
        (st', ys, cnt) = V.foldl' step (st, [], 0) a
    in (st', LLSDArray (V.fromList (reverse ys)), cnt)
  _ -> tokenLLSD rr place hereTop st x
  where
    nullId   = BS.replicate 16 0
    nullText = "00000000-0000-0000-0000-000000000000"
    bump s   = s { psAssetIdsZeroed = psAssetIdsZeroed s + 1 }

-- | RELEASE: filter one event-queue event body (learn, rewrite names / text, then the walk).
filterEqgRelease :: PrivState -> String -> LLSD -> (PrivState, LLSD)
filterEqgRelease = filterEqgReleaseWith releaseRules

-- | 'filterEqgRelease' with the rules as an argument. The writer always uses 'releaseRules'; capture-release-selftest
-- switches one part off for its NEG runs.
filterEqgReleaseWith :: ReleaseRules -> PrivState -> String -> LLSD -> (PrivState, LLSD)
filterEqgReleaseWith rr st msgName v0 =
  let v = if rrKeepOnly rr then hideOwners v0 else v0
      st1 = learnLLSD v (learnGroupIdsLLSD v st)
      (v1, n) = rewriteLLSD st1 v
      (st2, v2, k) = tokenLLSD rr msgName hereTop st1 v1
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
-- on 'releaseEqgAllowNames' and not on 'releaseEqgDropNames'. A dropped event teaches nothing.
filterEqgReleaseM :: PrivState -> String -> LLSD -> (PrivState, Maybe LLSD)
filterEqgReleaseM st msgName v
  | msgName `elem` releaseEqgDropNames || msgName `notElem` releaseEqgAllowNames
              = (st, Nothing)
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
-- An event of a neighbour is never a neighbour's record again. "open" / "close": written with an empty payload (they have none). Any other action or shape drops the record (fail closed).
-- A record with another name is returned unchanged.
filterChildRecordWith
  :: (Way -> PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString))
  -> (PrivState -> String -> LLSD -> (PrivState, Maybe LLSD))   -- Nothing = drop ([GROUP-ID] 12-19)
  -> PrivState -> String -> LLSD -> (PrivState, Maybe LLSD)
filterChildRecordWith fUdp fEqg st name v
  | name `notElem` childRecordNames = (st, Just v)
  | LLSDMap m <- v
  , Just (LLSDString act) <- Map.lookup "action" m
  , Just (LLSDBinary pay) <- Map.lookup "payload" m
  = let withPayload p = Just (LLSDMap (Map.insert "payload" (LLSDBinary p) m))
        over = LLSDS.serializeBinary (LLSDMap (Map.delete "action" (Map.delete "payload" m)))
        gone = st { psNumbers = Map.filterWithKey (\(Way _ o) _ -> o /= over) (psNumbers st) }
    in if act `elem` ["open", "close"] then (if act == "close" then gone else st, withPayload BS.empty)
       else if act `elem` ["recv", "sent"] then
         case fUdp (Way (act == "sent") over) st pay of
           (st', Just p') -> (st', withPayload p')
           (st', Nothing) -> (st', Nothing)
       else if act == "eqg" then
         case LLSDS.deserialize pay of
           Right (LLSDMap env)
             | Just (LLSDString msg) <- Map.lookup "message" env, msg `notElem` childRecordNames
             , Just body <- Map.lookup "body" env ->
                 case fEqg st msg body of
                   (st', Just body') -> (st', withPayload (LLSDS.serializeBinary (LLSDMap (Map.fromList [("message", LLSDString msg), ("body", body')]))))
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

-- | RELEASE: a request address. 'filterHttpUrl' first (ids it names are learned and swapped), then every part stays only
-- when a list names it ([KEEP-LIST]):
--   * the id after @/cap/@ is learned = a stand-in, the same one in the seed answer, so a replay finds the answer; it gets
--     its number here, where it is written, and nowhere before. What is no web address is one token and teaches nothing;
--   * host: Linden's ('releaseHosts'), else a token; path: 'releasePathWords' or at most 4 digits, else a token; an id in
--     the path is a stand-in; the picture at the end of a bake address is learned, unless everybody has it;
--   * query: an id stays under 'releaseUrlIdParams' (what the world drew or played), else a stand-in; an empty value and a
--     short number stay, any other text is a token.
-- [ASSET-ID] 2026-12-21: the value of a 'releaseUrlTokenParams' parameter is a token (the @#@ is written @%23@ so the address
-- stays one): a landmark is fetched by its ASSET id (Viewer.LandmarkAsset @?landmark_id=@), which is own-inventory
-- content. A replay finds a recorded response by its address.
filterHttpUrlRelease :: PrivState -> String -> (PrivState, String)
filterHttpUrlRelease = filterHttpUrlReleaseWith True

-- | The argument: False = only the query tokens (the selftest's NEG).
filterHttpUrlReleaseWith :: Bool -> PrivState -> String -> (PrivState, String)
filterHttpUrlReleaseWith keepOnly st0 url
  | keepOnly, not (any (`isPrefixOf` url) ["http://", "https://"]) = urlToken st0 url
  | otherwise =
      let (st1, url1) = filterHttpUrl st0 url
          (path, query) = break (== '?') url1
          (st2, path') = if keepOnly then address st1 path else (st1, path)
      in if null query then (st2, path') else
           let (st3, kvs) = foldl' tokKv (st2, []) (splitOn '&' (drop 1 query))
           in (st3, path' ++ "?" ++ intercalate "&" (reverse kvs))
  where
    address s p = case splitOn '/' p of
      (sch : "" : host : segs) | sch `elem` ["http:", "https:"] ->
        let (s1, h)    = hostOf s host
            (s2, back) = foldl' segment (s1, []) segs
        in (s2, intercalate "/" (sch : "" : h : reverse back))
      _ -> urlToken s p
    hostOf s h
      | any (`isSuffixOf` map toLower (takeWhile (/= ':') h)) releaseHosts = (s, h)
      | otherwise = urlToken s h
    segment (s, back) g
      | length g <= 4 && all isDigit g || map toLower g `elem` releasePathWords = (s, g : back)
      | Just b <- uuidFromText (BS8.pack g) =
          let link     = map (map toLower) (take 1 back) == ["cap"]   -- it opens a service: a stand-in in every record
              look     = bakePicture back                             -- and so is a picture of an avatar's look
              (s', b') | look && Set.member b commonPictures = (s, b)
                       | otherwise = placeId b (if link || look then learn b s else s)
          in (s', (if b' == b then g else BS8.unpack (uuidTextLower b')) : back)
      | otherwise = let (s', t) = urlToken s g in (s', t : back)
    bakePicture (_ : agent : "texture" : _) = maybe False isStandIn (uuidFromText (BS8.pack agent))
    bakePicture _                           = False
    tokKv (s, acc) kv =
      let (k, v) = break (== '=') kv
          val = drop 1 v
          lk  = map toLower k
          (sk, k') | not keepOnly || null k || lk `elem` releaseUrlNames = (s, k)
                   | otherwise = urlToken s k
          put (s', t) = (s', (k' ++ "=" ++ t) : acc)
          number = case val of { '-' : ds -> ds; _ -> val }
      in if null val then (sk, (k' ++ v) : acc)
         else if lk `elem` releaseUrlTokenParams then put (urlToken sk (map toLower val))
         else if not keepOnly || lk `elem` releaseUrlIdParams && isJust (uuidFromText (BS8.pack val)) then (sk, (k' ++ v) : acc)
         else case uuidFromText (BS8.pack val) of
           Just b -> put (let (s', b') = placeId b sk in (s', if b' == b then val else BS8.unpack (uuidTextLower b')))
           Nothing | all isDigit number && length number `elem` [1 .. 6] -> (sk, (k' ++ v) : acc)
                   | otherwise -> put (urlToken sk val)
    urlToken s t = let (s', k) = tokenOf s (BS8.pack t) in (s', concatMap (\c -> if c == '#' then "%23" else [c]) k)
    splitOn c s = case break (== c) s of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitOn c rest

-- | [KEEP-LIST] RELEASE: the ends of the host names that stay: Linden's own, and the reserved name of the selftests.
releaseHosts :: [String]
releaseHosts = [".lindenlab.com", ".secondlife.com", ".secondlife.io", ".invalid"]

-- | [KEEP-LIST] RELEASE: words of an address path that stay (lower-cased): Linden's services and the parts of a baked avatar.
releasePathWords :: [String]
releasePathWords = words "cap texture category children links head eyes hair upper lower skirt leftarm leftleg aux1 aux2 aux3"

-- | [KEEP-LIST] RELEASE: query parameters whose id stays: an asset the world drew or played.
releaseUrlIdParams :: [String]
releaseUrlIdParams = ["texture_id", "mesh_id", "animatn_id", "sound_id", "material_id", "asset_id"]

-- | [KEEP-LIST] RELEASE: the names of query parameters that stay: the two lists of ids and names, the other kinds of assets,
-- and the numbers of an environment request.
releaseUrlNames :: [String]
releaseUrlNames = releaseUrlIdParams ++ releaseUrlTokenParams ++ words
  "landmark_id notecard_id lsltext_id object_id gesture_id bodypart_id clothing_id callcard_id settings_id parcelid trackno"

-- | [KEEP-LIST] RELEASE: the content types of an answer that stay (without their parameters). Any other one that names LLSD is
-- written as @application/llsd+xml@, the rest as @application/octet-stream@.
releaseCtypes :: [BS.ByteString]
releaseCtypes =
  [ "application/llsd+xml", "application/llsd+binary", "application/llsd+notation", "application/xml", "application/json"
  , "application/octet-stream", "application/vnd.ll.mesh", "application/vnd.ll.animation", "application/x-j2c", "image/x-j2c"
  , "image/jpeg", "image/png", "audio/x-wav", "audio/ogg", "text/html", "text/plain", "text/xml" ]

-- | RELEASE: the content type as it is written.
filterCtypeRelease :: BS.ByteString -> BS.ByteString
filterCtypeRelease ct
  | BS.null ct = ct
  | mt `elem` releaseCtypes = mt
  | "llsd" `BS.isInfixOf` BS8.map toLower ct = "application/llsd+xml"
  | otherwise = "application/octet-stream"
  where mt = BS8.map toLower (fst (BS8.spanEnd (== ' ') (BS8.takeWhile (/= ';') ct)))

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

-- | RELEASE: filter an HTTP body, DENY BY DEFAULT. LLSD -> learn, rewrite, tokens, written
-- anew in the format it came in ('cleanLLSD', 'reserLike'); an LLSD-looking body that will not parse, and any
-- body that is neither LLSD nor an asset -> EMPTY (psBodiesCleared); an asset body (texture, mesh,
-- sound, animation) -> EMPTY (psAssetsStripped): the release capture carries no asset bytes.
filterHttpBodyRelease :: PrivState -> BS.ByteString -> BS.ByteString -> (PrivState, BS.ByteString)
filterHttpBodyRelease = filterHttpBodyReleaseWith releaseRules

-- | 'filterHttpBodyRelease' with the rules as an argument (as 'filterEqgReleaseWith').
filterHttpBodyReleaseWith :: ReleaseRules -> PrivState -> BS.ByteString -> BS.ByteString -> (PrivState, BS.ByteString)
filterHttpBodyReleaseWith rr st ctype body = case httpBodyClass ctype body of
  BodyEmpty -> (st, body)
  BodyLLSD ->
      case LLSDS.deserialize body of
        Left _ -> (st { psBodiesCleared = psBodiesCleared st + 1 }, BS.empty)
        Right v ->
          let (st1, v1, n) = cleanLLSD rr webBody hereTop st v
          in (st1 { psRedacted = psRedacted st1 + n }, reserLike body v1)   -- never the body itself: the reader skips words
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
