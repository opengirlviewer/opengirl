{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | DJ panel "Play my stream on this land": the pure half of the parcel music write.
--
-- Built from the protocol template (ParcelProperties High 23, ParcelPropertiesUpdate
-- Low 198), the public SL wiki (ParcelPropertiesUpdate_CAP) and our own code. The write
-- goes over the ParcelPropertiesUpdate capability: its body carries the 26 keys of the
-- public example, every one but music_url copied from ONE fresh ParcelProperties reply
-- (the MediaData block included, which the UDP update cannot carry: measured 10-24, the
-- UDP write turned Media Loop on). The UDP update is kept as a RESTORE-ONLY fallback,
-- never a write. A reply that cannot be copied exactly (a missing key, a value the update
-- cannot carry, a number our XML reader could not read) is a refusal: nothing is sent.
-- Preregs: memory/lanes/lane-ALPHA_DJ_MUSICURL_PREREG_2026-10-24.md (snapshot, readback,
-- restore) + memory/lanes/lane-ALPHA_DJ_MUSICURL_CAP_PREREG_2026-10-24.md (the CAP route).
module Viewer.ParcelMusicCore
  ( ParcelFields(..)
  , parcelFieldsFromReply
  , ParcelMedia(..)
  , parcelMediaFromReply
  , capBodyFromReply
  , CapType(..)
  , capKeyTypes
  , capBodyProblems
  , editablePaths
  , capBodyWithEdits
  , nothingToChange
  , editShapeProblem
  , editLabel
  , describeEdit
  , pathLabel
  , hiddenUrlProblem
  , Judge(..)
  , judgeReadback
  , judgeApplied
  , partialAfterWrite
  , replyValueAt
  , replyOwnerId
  , RestoreStep(..)
  , restoreStep
  , udpCarried
  , udpCarriedKeys
  , replyAABB
  , insideAABB
  , encodeParcelUpdateBody
  , decodeParcelUpdateBody
  , ReplyDiff(..)
  , parcelReplyDiff
  , replySequenceId
  , replyIsOwnLand
  , replyLocalId
  , replyMusicURL
  , listenerUrlProblem
  , xmlUnreadNumbers
  , markUnreadNumbers
  , unreadMarkerKey
  , fieldSummary
  , restoreCardText
  , utf8Bytes
  , bytesText
  , flagNames
  , ParcelGeneral(..)
  , parcelGeneralUnknown
  , parcelGeneralFromReply
  , generalSummary
  , parcelPermRows
  , parcelPermAnswer
  , parcelToastPerms
  , parcelForSaleBit
  , parcelForSaleText
  ) where

import Data.Bits (complement, shiftL, shiftR, (.|.), (.&.))
import Data.Char (isSpace, isControl, isAsciiLower, isDigit, toLower)
import Data.Int (Int32)
import Data.List (isInfixOf, isPrefixOf, intercalate)
import Data.Maybe (isJust, listToMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castWord32ToFloat)
import Numeric (showHex)

import LLCommon.LLSD (LLSD(..))
import LLCommon.UUID (LLUUID(..), uuidFromString, uuidToString)
import Viewer.LaunchManifest (maskAvatarId, maskGroupId, redactStreamUrl)

-- | The 18 ParcelData fields the update copies (LocalID included), as they ride the wire.
-- Strings are the UTF-8 bytes of the reply's text.
data ParcelFields = ParcelFields
  { pfLocalId        :: !Int32
  , pfParcelFlags    :: !Word32
  , pfSalePrice      :: !Int32
  , pfName           :: !BS.ByteString
  , pfDesc           :: !BS.ByteString
  , pfMusicURL       :: !BS.ByteString
  , pfMediaURL       :: !BS.ByteString
  , pfMediaID        :: !LLUUID
  , pfMediaAutoScale :: !Word8
  , pfGroupID        :: !LLUUID
  , pfPassPrice      :: !Int32
  , pfPassHours      :: !Float
  , pfCategory       :: !Word8
  , pfAuthBuyerID    :: !LLUUID
  , pfSnapshotID     :: !LLUUID
  , pfUserLocation   :: !(Float, Float, Float)
  , pfUserLookAt     :: !(Float, Float, Float)
  , pfLandingType    :: !Word8
  } deriving (Eq, Show)

-- | Body key EventQueue adds to a ParcelProperties event whose response text had a
-- number our XML reader could not read exactly ('markUnreadNumbers').
unreadMarkerKey :: String
unreadMarkerKey = "__OpenGirlUnreadNumbers"

utf8Bytes :: String -> BS.ByteString
utf8Bytes = TE.encodeUtf8 . T.pack

bytesText :: BS.ByteString -> T.Text
bytesText = TE.decodeUtf8With TEE.lenientDecode

-- ---------------------------------------------------------------------------
-- Reading a fresh reply

parcelData :: LLSD -> Either String (Map.Map String LLSD)
parcelData (LLSDMap top) = case Map.lookup "ParcelData" top of
  Just (LLSDArray v) | V.length v == 1, LLSDMap m <- V.head v -> Right m
  Just _  -> Left "ParcelData is not one block"
  Nothing -> Left "the reply has no ParcelData"
parcelData _ = Left "the reply is not a map"

-- | The fields the update copies, from ONE ParcelProperties reply body. Left = refuse.
parcelFieldsFromReply :: LLSD -> Either String ParcelFields
parcelFieldsFromReply body = do
  case body of
    LLSDMap top | Just (LLSDArray bad) <- Map.lookup unreadMarkerKey top ->
      Left ("the region's reply has numbers our reader could not read exactly ("
            ++ intercalate ", " (take 3 [ s | LLSDString s <- V.toList bad ]) ++ ")")
    _ -> Right ()
  pd <- parcelData body
  ParcelFields
    <$> s32 pd "LocalID"
    <*> u32 pd "ParcelFlags"
    <*> s32 pd "SalePrice"
    <*> str pd "Name"
    <*> str pd "Desc"
    <*> str pd "MusicURL"
    <*> str pd "MediaURL"
    <*> uuid pd "MediaID"
    <*> u8 pd "MediaAutoScale"
    <*> uuid pd "GroupID"
    <*> s32 pd "PassPrice"
    <*> f32 pd "PassHours"
    <*> u8 pd "Category"
    <*> uuid pd "AuthBuyerID"
    <*> uuid pd "SnapshotID"
    <*> vec3 pd "UserLocation"
    <*> vec3 pd "UserLookAt"
    <*> u8 pd "LandingType"

field :: Map.Map String LLSD -> String -> Either String LLSD
field m k = maybe (Left ("the reply has no " ++ k)) Right (Map.lookup k m)

s32 :: Map.Map String LLSD -> String -> Either String Int32
s32 m k = field m k >>= \v -> case v of
  LLSDInteger i -> Right i
  _ -> Left (k ++ " is not a whole number")

u8 :: Map.Map String LLSD -> String -> Either String Word8
u8 m k = s32 m k >>= \i ->
  if i >= 0 && i <= 255 then Right (fromIntegral i) else Left (k ++ " is out of range")

-- | A U32 in an EventQueue message: 4 bytes, BIG-endian. Proven 10-24 on our own TP logs
-- (memory/lanes/lanealpha_live_text): TeleportFinish's RegionHandle bytes read big-endian
-- equal the handle we asked for over UDP, 2/2; read little-endian they land off the grid.
u32 :: Map.Map String LLSD -> String -> Either String Word32
u32 m k = field m k >>= \v -> case v of
  LLSDBinary b | BS.length b == 4 -> Right (BS.foldl' (\a x -> (a `shiftL` 8) .|. fromIntegral x) 0 b)
  LLSDInteger i -> Right (fromIntegral i)
  _ -> Left (k ++ " is not 4 bytes")

finite :: Double -> Bool
finite d = not (isNaN d || isInfinite d)

f32 :: Map.Map String LLSD -> String -> Either String Float
f32 m k = field m k >>= \v -> case v of
  LLSDReal d | finite d -> Right (realToFrac d)
  _ -> Left (k ++ " is not a finite number")

vec3 :: Map.Map String LLSD -> String -> Either String (Float, Float, Float)
vec3 m k = field m k >>= \v -> case v of
  LLSDArray a | [LLSDReal x, LLSDReal y, LLSDReal z] <- V.toList a, all finite [x, y, z] ->
    Right (realToFrac x, realToFrac y, realToFrac z)
  _ -> Left (k ++ " is not 3 finite numbers")

uuid :: Map.Map String LLSD -> String -> Either String LLUUID
uuid m k = field m k >>= \v -> case v of
  LLSDUUID u | BS.length (uuidBytes u) == 16 -> Right u
  _ -> Left (k ++ " is not a UUID")

-- | Text both routes can carry back unchanged: a UDP Variable-1 field holds 254 bytes + NUL;
-- our XML writer prints a control character as '?', and XML readers turn CR LF into LF.
textProblem :: String -> String -> Maybe String
textProblem k s
  | '\xFFFD' `elem` s = Just (k ++ " has a character our reader could not decode")
  | "&#" `isInfixOf` s = Just (k ++ " has a character code our reader keeps as text")
  | '\0' `elem` s = Just (k ++ " has a NUL character")
  | '\r' `elem` s = Just (k ++ " has a carriage return the update could change")
  | any (\c -> c < ' ' && c /= '\t' && c /= '\n') s = Just (k ++ " has a control character the update could change")
  | BS.length (utf8Bytes s) > 254 = Just (k ++ " is longer than the update can carry (254 bytes)")
  | otherwise = Nothing

str :: Map.Map String LLSD -> String -> Either String BS.ByteString
str m k = field m k >>= \v -> case v of
  LLSDString s -> maybe (Right (utf8Bytes s)) Left (textProblem k s)
  _ -> Left (k ++ " is not text")

replySequenceId :: LLSD -> Maybe Int32
replySequenceId body = case parcelData body of
  Right pd | Just (LLSDInteger i) <- Map.lookup "SequenceID" pd -> Just i
  _ -> Nothing

-- | Is this reply about the land the avatar is in? A parcel it only bumped into answers too: not in its group (-20000),
-- banned (-30000), not on its access list (-40000).
replyIsOwnLand :: LLSD -> Bool
replyIsOwnLand body = maybe True (`notElem` [-20000, -30000, -40000]) (replySequenceId body)

replyLocalId :: LLSD -> Maybe Int32
replyLocalId body = case parcelData body of
  Right pd | Just (LLSDInteger i) <- Map.lookup "LocalID" pd -> Just i
  _ -> Nothing

replyMusicURL :: LLSD -> Maybe BS.ByteString
replyMusicURL body = case parcelData body of
  Right pd | Just (LLSDString s) <- Map.lookup "MusicURL" pd -> Just (utf8Bytes s)
  _ -> Nothing

-- | The parcel's box in x and y (AABBMin, AABBMax) from a reply.
replyAABB :: LLSD -> Maybe ((Double, Double), (Double, Double))
replyAABB body = case parcelData body of
  Right pd | Just lo <- xy =<< Map.lookup "AABBMin" pd, Just hi <- xy =<< Map.lookup "AABBMax" pd -> Just (lo, hi)
  _ -> Nothing
  where
    xy (LLSDArray a) | (LLSDReal x : LLSDReal y : _) <- V.toList a, finite x, finite y = Just (x, y)
    xy _ = Nothing

-- | A box is not the parcel's shape, so inside is necessary, not sufficient: it catches an
-- agent-parcel answer from before a teleport or for another region.
insideAABB :: ((Double, Double), (Double, Double)) -> (Double, Double) -> Bool
insideAABB ((x0, y0), (x1, y1)) (x, y) = x >= x0 && x <= x1 && y >= y0 && y <= y1

-- ---------------------------------------------------------------------------
-- About Land > General (prereg memory/lanes/lane-ALPHA_ABOUTLAND_GENERAL_PREREG_2026-10-24.md)

-- | What a ParcelProperties reply says about the parcel for About Land > General, the
-- parcel-change toast, /parcelinfo and Land Tools. Nothing = the reply had no such key or
-- an odd value: shown as "(unknown)", never as a false 0 or No. Forcing the record forces
-- every field (all strict, each value read with a bang), so it never holds the reply.
data ParcelGeneral = ParcelGeneral
  { pgOwner      :: !(Maybe LLUUID)
  , pgGroup      :: !(Maybe LLUUID)
  , pgGroupOwned :: !(Maybe Bool)
  , pgArea       :: !(Maybe Int32)
  , pgFlags      :: !(Maybe Word32)
  , pgSalePrice  :: !(Maybe Int32)
  , pgCategory   :: !(Maybe Word8)
  } deriving (Eq, Show)

parcelGeneralUnknown :: ParcelGeneral
parcelGeneralUnknown = ParcelGeneral Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | The General fields of one ParcelProperties reply (ParcelFlags = 4 bytes big-endian, 'u32').
parcelGeneralFromReply :: LLSD -> ParcelGeneral
parcelGeneralFromReply body = case parcelData body of
  Left _ -> parcelGeneralUnknown
  Right pd -> ParcelGeneral
    { pgOwner      = ok (uuid pd "OwnerID")
    , pgGroup      = ok (uuid pd "GroupID")
    , pgGroupOwned = case Map.lookup "IsGroupOwned" pd of
        Just (LLSDBool b) -> Just b
        _ -> Nothing
    , pgArea       = ok (s32 pd "Area")
    , pgFlags      = ok (u32 pd "ParcelFlags")
    , pgSalePrice  = ok (s32 pd "SalePrice")
    , pgCategory   = ok (u8 pd "Category") }
  where
    ok :: Either String a -> Maybe a
    ok (Right !x) = Just x
    ok (Left _) = Nothing

-- | One log line with the General fields, so a shot can be checked against the reply.
generalSummary :: ParcelGeneral -> String
generalSummary g = unwords
  [ "owner=" ++ maybe "?" (maskAvatarId . uuidToString) (pgOwner g)
  , "groupOwned=" ++ maybe "?" show (pgGroupOwned g)
  , "group=" ++ maybe "?" (maskGroupId . uuidToString) (pgGroup g)
  , "area=" ++ maybe "?" show (pgArea g)
  , "flags=" ++ maybe "?" hex32 (pgFlags g)
  , "salePrice=" ++ maybe "?" show (pgSalePrice g)
  , "category=" ++ maybe "?" show (pgCategory g) ]

-- | About Land's permission rows: (row label, toast word or "" = not in the toast, bit, the
-- row reads Yes when the bit is ON). Every bit is one of 'flagNames' with the same meaning
-- (QC parcelPermRows_matchCardTable), so the panel and the restore card cannot disagree.
-- "Show in Search" is not shown: no documented bit for it in our code or tables.
parcelPermRows :: [(String, String, Word32, Bool)]
parcelPermRows =
  [ ("Fly", "Fly", 0x00000001, True)
  , ("Outside scripts", "Script", 0x00000002, True)
  , ("Build (anyone)", "Build", 0x00000040, True)
  , ("Landmarks", "", 0x00000008, True)
  , ("Push", "", 0x00200000, False)                    -- the bit is "Restrict pushing"
  , ("Sound kept in parcel", "", 0x00008000, True)
  , ("Damage", "", 0x00000020, True) ]

-- | One row's answer: "Yes" / "No", or "(unknown)" when the flags never arrived.
parcelPermAnswer :: Maybe Word32 -> (String, String, Word32, Bool) -> String
parcelPermAnswer Nothing _ = "(unknown)"
parcelPermAnswer (Just fl) (_, _, b, onYes) = if (fl .&. b /= 0) == onYes then "Yes" else "No"

-- | The parcel-change toast's words, e.g. "[Fly|NoScript|Build]".
parcelToastPerms :: Maybe Word32 -> String
parcelToastPerms Nothing = "[permissions unknown]"
parcelToastPerms fl = "[" ++ intercalate "|"
  [ (if parcelPermAnswer fl r == "Yes" then "" else "No") ++ w | r@(_, w, _, _) <- parcelPermRows, not (null w) ]
  ++ "]"

-- | The for-sale parcel flag (the MAP-4 note in Viewer.GUI.MessageWiring). It, not the price,
-- decides For Sale: measured 10-24, our land has SalePrice 1 with this bit off.
parcelForSaleBit :: Word32
parcelForSaleBit = 0x00000004

-- | About Land's For Sale row.
parcelForSaleText :: ParcelGeneral -> String
parcelForSaleText g = case pgFlags g of
  Nothing -> "(unknown)"
  Just fl
    | fl .&. parcelForSaleBit == 0 -> "No"
    | otherwise -> maybe "Yes (price unknown)" (\p -> "L$" ++ show p) (pgSalePrice g)

-- ---------------------------------------------------------------------------
-- The CAP route (public wiki ParcelPropertiesUpdate_CAP: one example body, no stated types)

-- | The reply's MediaData block (the UDP update cannot carry it; the CAP body can).
data ParcelMedia = ParcelMedia
  { pmDesc         :: !BS.ByteString
  , pmType         :: !BS.ByteString
  , pmWidth        :: !Int32
  , pmHeight       :: !Int32
  , pmLoop         :: !Int32
  , pmObscureMedia :: !Int32
  , pmObscureMusic :: !Int32
  } deriving (Eq, Show)

mediaData :: LLSD -> Either String (Map.Map String LLSD)
mediaData (LLSDMap top) = case Map.lookup "MediaData" top of
  Just (LLSDArray v) | V.length v == 1, LLSDMap m <- V.head v -> Right m
  Just _  -> Left "MediaData is not one block"
  Nothing -> Left "the reply has no MediaData"
mediaData _ = Left "the reply is not a map"

parcelMediaFromReply :: LLSD -> Either String ParcelMedia
parcelMediaFromReply body = do
  md <- mediaData body
  ParcelMedia <$> str md "MediaDesc" <*> str md "MediaType" <*> s32 md "MediaWidth" <*> s32 md "MediaHeight"
              <*> s32 md "MediaLoop" <*> s32 md "ObscureMedia" <*> s32 md "ObscureMusic"

-- | The type of each key in the public example body (it states no other). parcel_flags and
-- flags are 4-byte base64 binary there. Prereg sec 10.
data CapType = CapInteger | CapString | CapUUID | CapBinary4 | CapReal | CapReal3
  deriving (Eq, Show)

capKeyTypes :: [(String, CapType)]
capKeyTypes =
  [ ("auth_buyer_id", CapUUID), ("auto_scale", CapInteger), ("category", CapInteger)
  , ("description", CapString), ("flags", CapBinary4), ("group_id", CapUUID)
  , ("landing_type", CapInteger), ("local_id", CapInteger), ("media_desc", CapString)
  , ("media_height", CapInteger), ("media_id", CapUUID), ("media_loop", CapInteger)
  , ("media_type", CapString), ("media_url", CapString), ("media_width", CapInteger)
  , ("music_url", CapString), ("name", CapString), ("obscure_media", CapInteger)
  , ("obscure_music", CapInteger), ("parcel_flags", CapBinary4), ("pass_hours", CapReal)
  , ("pass_price", CapInteger), ("sale_price", CapInteger), ("snapshot_id", CapUUID)
  , ("user_location", CapReal3), ("user_look_at", CapReal3) ]

-- | Everything wrong with a CAP body against 'capKeyTypes' (a missing key, an extra key, a
-- value of another type). [] = the body the product may send.
capBodyProblems :: LLSD -> [String]
capBodyProblems (LLSDMap m) =
  [ k ++ " is missing" | (k, _) <- capKeyTypes, not (Map.member k m) ]
  ++ [ k ++ " is not a documented key" | k <- Map.keys m, k `notElem` map fst capKeyTypes ]
  ++ [ k ++ " is not " ++ show t | (k, t) <- capKeyTypes, Just v <- [Map.lookup k m], not (ofType t v) ]
  where
    ofType t v = case (t, v) of
      (CapInteger, LLSDInteger _) -> True
      (CapString, LLSDString _) -> True
      (CapUUID, LLSDUUID u) -> BS.length (uuidBytes u) == 16
      (CapBinary4, LLSDBinary b) -> BS.length b == 4
      (CapReal, LLSDReal d) -> finite d
      (CapReal3, LLSDArray a) | [LLSDReal x, LLSDReal y, LLSDReal z] <- V.toList a -> all finite [x, y, z]
      _ -> False
capBodyProblems _ = ["the body is not a map"]

-- | CAP key <- ParcelData key, copied as the reply's own LLSD value.
capFromParcelData :: [(String, String)]
capFromParcelData =
  [ ("local_id", "LocalID"), ("name", "Name"), ("description", "Desc"), ("media_url", "MediaURL")
  , ("media_id", "MediaID"), ("auto_scale", "MediaAutoScale"), ("group_id", "GroupID")
  , ("sale_price", "SalePrice"), ("auth_buyer_id", "AuthBuyerID"), ("pass_price", "PassPrice")
  , ("pass_hours", "PassHours"), ("category", "Category"), ("snapshot_id", "SnapshotID")
  , ("landing_type", "LandingType"), ("user_location", "UserLocation"), ("user_look_at", "UserLookAt") ]

-- | CAP key <- MediaData key, copied as the reply's own LLSD value.
capFromMediaData :: [(String, String)]
capFromMediaData =
  [ ("media_desc", "MediaDesc"), ("media_type", "MediaType"), ("media_width", "MediaWidth")
  , ("media_height", "MediaHeight"), ("media_loop", "MediaLoop"), ("obscure_media", "ObscureMedia")
  , ("obscure_music", "ObscureMusic") ]

-- | The CAP body for one reply with MusicURL = @music@: the 26 documented keys, each the
-- reply's own value once 'parcelFieldsFromReply' and 'parcelMediaFromReply' accept it;
-- parcel_flags = the proven big-endian decode re-encoded big-endian (byte-identical to the
-- sim's 4 bytes); flags = 4 zero bytes (what the measured UDP write sent; undocumented).
-- Left = refuse, nothing sent.
capBodyFromReply :: LLSD -> BS.ByteString -> Either String LLSD
capBodyFromReply body music = do
  f <- parcelFieldsFromReply body
  _ <- parcelMediaFromReply body
  pd <- parcelData body
  md <- mediaData body
  maybe (Right ()) Left (textProblem "the music URL" (T.unpack (bytesText music)))
  let from m k = Map.findWithDefault LLSDUndefined k m
      b = LLSDMap $ Map.fromList $
            [ (ck, from pd rk) | (ck, rk) <- capFromParcelData ]
            ++ [ (ck, from md rk) | (ck, rk) <- capFromMediaData ]
            ++ [ ("music_url", LLSDString (T.unpack (bytesText music)))
               , ("parcel_flags", LLSDBinary (be32 (pfParcelFlags f)))
               , ("flags", LLSDBinary (BS.replicate 4 0)) ]
  case capBodyProblems b of
    [] -> Right b
    ps -> Left ("the update failed its own check (" ++ intercalate ", " ps ++ ")")
  where
    be32 w = BS.pack [ fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16)
                     , fromIntegral (w `shiftR` 8), fromIntegral w ]

-- ---------------------------------------------------------------------------
-- Edits a person makes (DJ panel Loop + About Land > Media; prereg
-- memory/lanes/lane-ALPHA_PARCEL_MEDIA_PREREG_2026-10-24.md)

-- | The CAP keys a person may change, with the readback path each one lands on.
editablePaths :: [(String, String)]
editablePaths =
  [ ("music_url", "ParcelData.0.MusicURL"), ("media_url", "ParcelData.0.MediaURL")
  , ("auto_scale", "ParcelData.0.MediaAutoScale"), ("media_type", "MediaData.0.MediaType")
  , ("media_desc", "MediaData.0.MediaDesc"), ("media_width", "MediaData.0.MediaWidth")
  , ("media_height", "MediaData.0.MediaHeight"), ("media_loop", "MediaData.0.MediaLoop")
  , ("obscure_media", "MediaData.0.ObscureMedia"), ("obscure_music", "MediaData.0.ObscureMusic") ]

-- | The CAP body = the reply's own with the edits laid over it, and the edits that really
-- change something (one equal to the reply's value is dropped). Left = refuse, nothing
-- sent: a key that is not editable, a value of another type than the example's, text the
-- update could change, or nothing left to change.
capBodyWithEdits :: LLSD -> [(String, LLSD)] -> Either String (LLSD, [(String, LLSD)])
capBodyWithEdits reply edits0 = do
  f <- parcelFieldsFromReply reply
  base <- capBodyFromReply reply (pfMusicURL f)
  bm <- case base of
    LLSDMap m -> Right m
    _ -> Left "the update body is not a map"
  let edits = Map.toList (Map.fromList edits0)
  case [ k | (k, _) <- edits, k `notElem` map fst editablePaths ] of
    [] -> Right ()
    ks -> Left ("not editable here: " ++ intercalate ", " ks)
  mapM_ (\(k, v) -> case v of
           LLSDString s -> maybe (Right ()) Left (textProblem k s)
           _ -> Right ()) edits
  let changed = [ (k, v) | (k, v) <- edits, Map.lookup k bm /= Just v ]
      body = LLSDMap (foldr (\(k, v) -> Map.insert k v) bm changed)
  if null changed then Left nothingToChange else Right ()
  case capBodyProblems body of
    [] -> Right (body, changed)
    ps -> Left ("the update failed its own check (" ++ intercalate ", " ps ++ ")")

-- | 'capBodyWithEdits' refusal when every edit equals the land's value (not a danger: the
-- panel says it plainly instead of "Not safe").
nothingToChange :: String
nothingToChange = "nothing to change: the land already has these values"

-- | Plain-words name of an editable CAP key (status lines; the About Land labels).
editLabel :: String -> String
editLabel k = maybe k id (lookup k labels)
  where
    labels =
      [ ("music_url", "Music URL"), ("media_url", "Media URL"), ("auto_scale", "Auto-scale")
      , ("media_type", "Media type"), ("media_desc", "Media description")
      , ("media_width", "Media width"), ("media_height", "Media height"), ("media_loop", "Loop media")
      , ("obscure_media", "Hide the media URL"), ("obscure_music", "Hide the music URL") ]

-- | One change in plain words: "Loop media: off", "Media width: 640", "Music URL: none".
describeEdit :: (String, LLSD) -> String
describeEdit (k, v) = editLabel k ++ ": " ++ case v of
  LLSDInteger n
    | k `elem` ["media_loop", "auto_scale", "obscure_media", "obscure_music"] -> if n /= 0 then "on" else "off"
    | otherwise -> show n
  LLSDString s -> if null s then "none" else s
  other -> show other

-- | A readback path (or note) in plain words: an editable path -> its label, otherwise the
-- key without its "Block.0." prefix ("SeeAVs", "MusicURL became ..."); notes stay as they are.
pathLabel :: String -> String
pathLabel p = case [ editLabel k | (k, rp) <- editablePaths, rp == p ] of
  (l : _) -> l
  [] -> case break (== '.') p of
          (blk, '.' : rest) | blk `elem` ["ParcelData", "MediaData"], (_, '.' : key) <- break (== '.') rest -> key
          _ -> p

-- | GUI review #5 (10-24): a URL the land hides from us may arrive EMPTY, and every write
-- copies the snapshot's value back, so it could erase the hidden URL with nothing in the
-- readback to show it. Not measured whether an agent with rights gets the real URL, so:
-- refuse any write while a hide switch is on and its URL reads empty.
hiddenUrlProblem :: LLSD -> Maybe String
hiddenUrlProblem reply
  | hidden "MediaData.0.ObscureMusic" "ParcelData.0.MusicURL" =
      Just "This land hides its music URL from you, so a change here could erase it."
  | hidden "MediaData.0.ObscureMedia" "ParcelData.0.MediaURL" =
      Just "This land hides its media URL from you, so a change here could erase it."
  | otherwise = Nothing
  where
    hidden sw url = switchOn sw && emptyAt url
    switchOn p = case replyValueAt reply p of
      Just (LLSDInteger n) -> n /= 0
      Just (LLSDBool b) -> b
      _ -> False
    emptyAt p = case replyValueAt reply p of
      Just (LLSDString s) -> null s
      Just LLSDUndefined -> True
      Nothing -> True
      _ -> False

-- | Rules for a value a person TYPED (the land's own values are never held to them, Envy
-- 10-24): a URL empty or http(s):// with no space and no user name; a media type empty or
-- type/subtype of [a-z0-9.+*-]; a size 0..65535 (ours, not documented); a switch 0 or 1.
editShapeProblem :: (String, LLSD) -> Maybe String
editShapeProblem (k, v) = case v of
  LLSDString s
    | k `elem` ["music_url", "media_url"] -> fmap (\m -> editLabel k ++ " " ++ m) (urlShape s)
    | k == "media_type" ->
        if null s || mimeShape s then Nothing
        else Just "The media type must look like type/subtype in lower case (for example video/* or text/html), or be empty."
    | k == "media_desc" -> Nothing
  LLSDInteger i
    | k `elem` ["media_width", "media_height"] ->
        if i >= 0 && i <= 65535 then Nothing else Just "Media width and height must be whole numbers from 0 to 65535."
    | k `elem` ["media_loop", "auto_scale", "obscure_media", "obscure_music"] ->
        if i == 0 || i == 1 then Nothing else Just (editLabel k ++ " must be on or off.")
  _ -> Just (editLabel k ++ " has a value of the wrong kind.")
  where
    urlShape s
      | null s = Nothing
      | not (any (`isPrefixOf` map toLower s) ["http://", "https://"]) =
          Just "must start with http:// or https:// (or be empty)."
      | any isSpace s = Just "must not contain spaces."
      | '@' `elem` takeWhile (/= '/') (drop 2 (dropWhile (/= '/') s)) =
          Just "must not carry a user name or password."
      | otherwise = Nothing
    mimeShape s = case break (== '/') s of
      (a, '/' : b) -> not (null a) && not (null b) && all ok a && all ok b
      _ -> False
    ok c = isAsciiLower c || isDigit c || c `elem` (".+*-" :: String)

-- | One readback against the snapshot and the changed paths (path, the value wanted, the
-- values it may still hold while the region applies the write).
data Judge = Judge
  { jOutside :: ![String]  -- ^ keys outside the changed set that moved (counters excepted)
  , jBecame  :: ![String]  -- ^ changed paths at a value nobody wrote ("p became v")
  , jNotYet  :: ![String]  -- ^ changed paths still at an earlier value
  } deriving (Eq, Show)

judgeReadback :: LLSD -> [(String, LLSD, [LLSD])] -> LLSD -> Judge
judgeReadback snap targets rb =
  Judge outside [ b | Right b <- st ] [ p | Left p <- st ]
  where
    fs = flatten snap
    fr = flatten rb
    paths = [ p | (p, _, _) <- targets ]
    isVolatile k = k `elem` map ("ParcelData.0." ++) volatileKeys
    outside = [ k | k <- Map.keys (Map.union fs fr), k `notElem` paths, not (isVolatile k)
                  , not (sameV (Map.lookup k fs) (Map.lookup k fr)) ]
    st = [ s | Just s <- map status targets ]
    status (p, want, earlier) =
      let v = Map.lookup p fr
      in if sameV v (Just want) then Nothing
         else if any (sameV v . Just) earlier then Just (Left p)
         else Just (Right (p ++ " became " ++ show v))

judgeApplied :: Judge -> Bool
judgeApplied (Judge o b n) = null o && null b && null n

-- | After a write's last readback, when nothing outside moved and nothing became a value
-- nobody wrote: Nothing = NOT APPLIED (no changed path landed); Just moved = PARTIAL, a STOP
-- (all-or-nothing): the paths that landed + a "partial:" note (no "(": it is readable), so
-- 'restoreStep' goes over UDP only when a UDP-carried path landed. UDP cannot put MediaData
-- back and turns Media Loop on, so a MediaData-only PARTIAL goes back over the CAP.
partialAfterWrite :: [String] -> [String] -> Maybe [String]
partialAfterWrite changed notYet
  | null landed = Nothing
  | otherwise = Just (landed ++ ["partial: " ++ show notYet ++ " did not land"])
  where landed = filter (`notElem` notYet) changed

-- | One flattened path of a reply ("MediaData.0.MediaLoop").
replyValueAt :: LLSD -> String -> Maybe LLSD
replyValueAt body p = Map.lookup p (flatten body)

replyOwnerId :: LLSD -> Maybe LLUUID
replyOwnerId body = case parcelData body of
  Right pd | Just (LLSDUUID u) <- Map.lookup "OwnerID" pd -> Just u
  _ -> Nothing

-- | Readback paths of the ParcelData fields the UDP update carries (MusicURL included).
udpCarriedKeys :: [String]
udpCarriedKeys = map ("ParcelData.0." ++)
  [ "LocalID", "ParcelFlags", "SalePrice", "Name", "Desc", "MusicURL", "MediaURL", "MediaID"
  , "MediaAutoScale", "GroupID", "PassPrice", "PassHours", "Category", "AuthBuyerID", "SnapshotID"
  , "UserLocation", "UserLookAt", "LandingType" ]

-- | A moved key (or a readback note) the UDP restore would put back: a UDP-carried path
-- (UserLocation.1 included), "MusicURL became ...", or a "(...)" note = nothing readable.
udpCarried :: String -> Bool
udpCarried k = "(" `isPrefixOf` k
  || any (\p -> k == p || (p ++ ".") `isPrefixOf` k || (p ++ " ") `isPrefixOf` k) udpCarriedKeys

data RestoreStep = UdpRestore | CapRestore
  deriving (Eq, Show)

-- | How to put the snapshot back after a readback named @moved@. Any UDP-carried key (the
-- flags above all), MusicURL a value nobody wrote, nothing readable, or an empty list ->
-- the proven UDP restore AT ONCE: the cap is never trusted to fix its own misread. Only
-- keys the UDP update cannot carry (MediaData, SeeAVs, ...) -> the CAP restore.
restoreStep :: [String] -> RestoreStep
restoreStep moved
  | null moved || any udpCarried moved = UdpRestore
  | otherwise = CapRestore

-- ---------------------------------------------------------------------------
-- The update (template: ParcelPropertiesUpdate Low 198, AgentData + ParcelData)

-- | AgentData + ParcelData of the update, every field from @f@. Nothing if a field cannot
-- ride the message unchanged (text over 254 bytes or with a NUL, a UUID not 16 bytes).
-- RESTORE-ONLY: it cannot carry MediaData (the sim then turns Media Loop on), so it never
-- writes new music; it puts a snapshot back when the CAP may have misread a field.
encodeParcelUpdateBody :: LLUUID -> LLUUID -> ParcelFields -> Maybe BS.ByteString
encodeParcelUpdateBody agent session f
  | not (all okText [pfName f, pfDesc f, pfMusicURL f, pfMediaURL f]) = Nothing
  | not (all ((== 16) . BS.length . uuidBytes)
          [agent, session, pfMediaID f, pfGroupID f, pfAuthBuyerID f, pfSnapshotID f]) = Nothing
  | otherwise = Just $ BL.toStrict $ BB.toLazyByteString $ mconcat
      [ uuidB agent, uuidB session
      , BB.int32LE (pfLocalId f)
      , BB.word32LE 0             -- Flags: not documented in the template or wiki; 0 asks for nothing extra
      , BB.word32LE (pfParcelFlags f)
      , BB.int32LE (pfSalePrice f)
      , var1 (pfName f), var1 (pfDesc f), var1 (pfMusicURL f), var1 (pfMediaURL f)
      , uuidB (pfMediaID f), BB.word8 (pfMediaAutoScale f), uuidB (pfGroupID f)
      , BB.int32LE (pfPassPrice f), BB.floatLE (pfPassHours f), BB.word8 (pfCategory f)
      , uuidB (pfAuthBuyerID f), uuidB (pfSnapshotID f)
      , vec (pfUserLocation f), vec (pfUserLookAt f), BB.word8 (pfLandingType f)
      ]
  where
    okText s = BS.length s <= 254 && BS.notElem 0 s
    uuidB = BB.byteString . uuidBytes
    var1 s = BB.word8 (fromIntegral (BS.length s + 1)) <> BB.byteString s <> BB.word8 0
    vec (x, y, z) = BB.floatLE x <> BB.floatLE y <> BB.floatLE z

newtype Rd a = Rd (BS.ByteString -> Maybe (a, BS.ByteString))

instance Functor Rd where
  fmap g (Rd p) = Rd $ \s -> fmap (\(a, r) -> (g a, r)) (p s)
instance Applicative Rd where
  pure a = Rd $ \s -> Just (a, s)
  Rd pg <*> Rd pa = Rd $ \s -> do
    (g, r) <- pg s
    (a, r') <- pa r
    Just (g a, r')
instance Monad Rd where
  Rd p >>= k = Rd $ \s -> do
    (a, r) <- p s
    let Rd q = k a in q r

takeR :: Int -> Rd BS.ByteString
takeR n = Rd $ \s -> if BS.length s >= n then Just (BS.splitAt n s) else Nothing

failR :: Rd a
failR = Rd (const Nothing)

le32R :: Rd Word32
le32R = BS.foldr (\x a -> (a `shiftL` 8) .|. fromIntegral x) 0 <$> takeR 4

-- | Inverse of 'encodeParcelUpdateBody' (the desk QC's reader): agent, session, Flags, fields.
decodeParcelUpdateBody :: BS.ByteString -> Maybe (LLUUID, LLUUID, Word32, ParcelFields)
decodeParcelUpdateBody bs = case p bs of
  Just (x, rest) | BS.null rest -> Just x
  _ -> Nothing
  where
    Rd p = do
      agent <- uuidR; session <- uuidR
      lid <- s32R; flags <- le32R; pflags <- le32R; sale <- s32R
      name <- var1R; desc <- var1R; music <- var1R; media <- var1R
      mediaId <- uuidR; autoScale <- u8R; group <- uuidR
      passPrice <- s32R; passHours <- f32R; category <- u8R
      buyer <- uuidR; snapshot <- uuidR
      loc <- v3R; look <- v3R; landing <- u8R
      pure (agent, session, flags, ParcelFields lid pflags sale name desc music media
                                     mediaId autoScale group passPrice passHours category
                                     buyer snapshot loc look landing)
    uuidR = LLUUID <$> takeR 16
    s32R = fromIntegral <$> le32R
    u8R = BS.head <$> takeR 1
    f32R = castWord32ToFloat <$> le32R
    v3R = (,,) <$> f32R <*> f32R <*> f32R
    var1R = do
      n <- u8R
      s <- takeR (fromIntegral n)
      if n >= 1 && BS.last s == 0 then pure (BS.init s) else failR

-- ---------------------------------------------------------------------------
-- Readback diff

data ReplyDiff = ReplyDiff
  { rdMusicChanged :: !Bool      -- ^ MusicURL differs
  , rdStopKeys     :: ![String]  -- ^ any other key that differs (or is on one side only)
  , rdVolatileKeys :: ![String]  -- ^ counters/echoes that differ: logged, not a stop
  } deriving (Eq, Show)

-- | Counters and request echoes that may differ between two replies of an unchanged parcel.
volatileKeys :: [String]
volatileKeys =
  [ "RequestResult", "SequenceID", "SnapSelection", "SelfCount", "OtherCount", "PublicCount"
  , "TotalPrims", "OwnerPrims", "GroupPrims", "OtherPrims", "SelectedPrims", "SimWideTotalPrims" ]

-- | Every key of every block of two replies, compared. Only MusicURL may move.
parcelReplyDiff :: LLSD -> LLSD -> ReplyDiff
parcelReplyDiff a b =
  let fa = flatten a
      fb = flatten b
      changed = [ k | k <- Map.keys (Map.union fa fb), not (same (Map.lookup k fa) (Map.lookup k fb)) ]
      isMusic k = k == "ParcelData.0.MusicURL"
      isVolatile k = k `elem` map ("ParcelData.0." ++) volatileKeys
  in ReplyDiff (any isMusic changed)
               [ k | k <- changed, not (isMusic k), not (isVolatile k) ]
               [ k | k <- changed, isVolatile k ]
  where
    same = sameV

sameV :: Maybe LLSD -> Maybe LLSD -> Bool
sameV (Just (LLSDReal x)) (Just (LLSDReal y)) = x == y || (isNaN x && isNaN y)
sameV x y = x == y

flatten :: LLSD -> Map.Map String LLSD
flatten = go ""
  where
    go p (LLSDMap m) | not (Map.null m) = Map.unions [ go (dot p k) v | (k, v) <- Map.toList m ]
    go p (LLSDArray v) | not (V.null v) =
      Map.unions [ go (dot p (show i)) x | (i, x) <- zip [0 :: Int ..] (V.toList v) ]
    go p x = Map.singleton p x
    dot "" k = k
    dot p k = p ++ "." ++ k

-- ---------------------------------------------------------------------------
-- Listener URL: the ONLY thing published (never the source login or password)

listenerUrlProblem :: T.Text -> T.Text -> BS.ByteString -> Maybe T.Text
listenerUrlProblem url0 password current
  | T.null url = Just "Enter the public listener URL in the destination profile first."
  | not (any (`T.isPrefixOf` T.toLower url) ["http://", "https://"]) =
      Just "The listener URL must start with http:// or https://."
  | T.any (\c -> isSpace c || isControl c) url = Just "The listener URL has a space or control character in it."
  | T.any (== '@') authority =
      Just "The listener URL must not carry a user name or password. Publish the listener address only."
  | T.length password >= 3 && password `T.isInfixOf` url =
      Just "The listener URL contains the source password. Publish the listener address only."
  | BS.length bytes > 254 = Just "The listener URL is too long for a parcel (254 bytes)."
  | bytes == current = Just "This land already plays that URL."
  | otherwise = Nothing
  where
    url = T.strip url0
    authority = T.takeWhile (/= '/') (T.drop 2 (T.dropWhile (/= '/') url))
    bytes = TE.encodeUtf8 url

-- ---------------------------------------------------------------------------
-- Strict numbers (Envy rule 10-24: never write a 0 we invented onto his land)

-- | Every @<real>@, @<integer>@ or @<uuid>@ in an LLSD XML text whose content our XML
-- reader would NOT read exactly (it reads such a number as 0, such a UUID as null).
-- Empty content is the LLSD default (0 / null UUID), not a made-up value: accepted.
xmlUnreadNumbers :: BS.ByteString -> [String]
xmlUnreadNumbers = go
  where
    go s = case BS.breakSubstring (BS8.pack "<") s of
      (_, r) | BS.null r -> []
      (_, r) ->
        let r' = BS.drop 1 r
        in case listToMaybe [ t | t <- ["real", "integer", "uuid"], BS8.pack (t ++ ">") `BS.isPrefixOf` r' ] of
             Nothing -> go r'
             Just t ->
               let (content, rest) = BS.breakSubstring (BS8.pack ("</" ++ t ++ ">")) (BS.drop (length t + 1) r')
                   c = BS8.unpack content
               in [ t ++ ":" ++ take 40 c | not (readsExactly t c) ] ++ go rest
    readsExactly :: String -> String -> Bool
    readsExactly t c
      | all isSpace c = True
      | t == "real" = c `elem` ["nan", "inf", "-inf"]
                      || case (reads c :: [(Double, String)]) of [(_, "")] -> True; _ -> False
      | t == "integer" = case (reads c :: [(Integer, String)]) of
                           [(i, "")] -> i >= -2147483648 && i <= 2147483647
                           _ -> False
      | otherwise = isJust (uuidFromString c)

-- | Mark every ParcelProperties event of one EventQueue response whose text has a number
-- our reader could not read exactly. Costs one substring test unless the response names
-- ParcelProperties; the parcel write refuses on the mark ('parcelFieldsFromReply').
markUnreadNumbers :: BS.ByteString -> LLSD -> LLSD
markUnreadNumbers raw llsd
  | not (BS8.pack "ParcelProperties" `BS.isInfixOf` raw) = llsd
  | null bad = llsd
  | otherwise = case llsd of
      LLSDMap top | Just (LLSDArray evs) <- Map.lookup "events" top ->
        LLSDMap (Map.insert "events" (LLSDArray (V.map mark evs)) top)
      _ -> llsd
  where
    bad = xmlUnreadNumbers raw
    marker = LLSDArray (V.fromList (map LLSDString bad))
    mark (LLSDMap e)
      | Map.lookup "message" e == Just (LLSDString "ParcelProperties")
      , Just (LLSDMap b) <- Map.lookup "body" e
      = LLSDMap (Map.insert "body" (LLSDMap (Map.insert unreadMarkerKey marker b)) e)
    mark ev = ev

-- ---------------------------------------------------------------------------
-- Words for people

-- | Public LSL names (llGetParcelFlags) for the parcel flag bits, in plain words.
flagNames :: [(Word32, String)]
flagNames =
  [ (0x00000001, "Allow flying"), (0x00000002, "Allow outside scripts")
  , (0x00000008, "Allow landmarks"), (0x00000010, "Allow anyone to terraform")
  , (0x00000020, "Damage (unsafe)"), (0x00000040, "Allow anyone to create objects")
  , (0x00000100, "Access limited to a group"), (0x00000200, "Access limited to a list of residents")
  , (0x00000400, "Uses a ban list"), (0x00000800, "Sells passes")
  , (0x00008000, "Spatial sound kept inside the parcel"), (0x00200000, "Restrict pushing")
  , (0x02000000, "Allow group scripts"), (0x04000000, "Allow group members to create objects")
  , (0x08000000, "Allow all objects to enter"), (0x10000000, "Allow group objects to enter")
  , (0x20000000, "Voice chat allowed"), (0x40000000, "Voice chat uses the estate's channel")
  ]

-- | Reply keys no route can set, in plain words (the restore card's hand-fix list).
cannotCarry :: [(String, String)]
cannotCarry =
  [ ("SeeAVs", "Avatars on other parcels can see and chat with avatars here")
  , ("AnyAVSounds", "Avatar sounds from anyone")
  , ("GroupAVSounds", "Avatar sounds from the group") ]

hex32 :: Word32 -> String
hex32 w = let h = showHex w "" in "0x" ++ replicate (8 - length h) '0' ++ h

showV3 :: (Float, Float, Float) -> String
showV3 (x, y, z) = show x ++ ", " ++ show y ++ ", " ++ show z

quoted :: BS.ByteString -> String
quoted = show . T.unpack . bytesText

-- | A parcel's music / media address in a log line: scheme + host only (never a
-- user name, password, path or query; 'redactStreamUrl').
quotedUrl :: BS.ByteString -> String
quotedUrl = show . redactStreamUrl . T.unpack . bytesText

-- | One log line: the decoded fields Envy reads before the first write.
fieldSummary :: ParcelFields -> String
fieldSummary f = unwords
  [ "name=" ++ quoted (pfName f), "desc=" ++ quoted (pfDesc f)
  , "landingType=" ++ show (pfLandingType f)
  , "userLocation=(" ++ showV3 (pfUserLocation f) ++ ")"
  , "userLookAt=(" ++ showV3 (pfUserLookAt f) ++ ")"
  , "parcelFlags=" ++ hex32 (pfParcelFlags f)
  , "musicURL=" ++ quotedUrl (pfMusicURL f), "mediaURL=" ++ quotedUrl (pfMediaURL f)
  , "salePrice=" ++ show (pfSalePrice f), "groupID=" ++ maskGroupId (uuidToString (pfGroupID f)) ]

-- | The restore card: every field the update carries in plain words, then the whole reply.
-- Written before any write, so a person could re-enter the land's settings by hand.
restoreCardText :: String -> String -> Word64 -> LLSD -> ParcelFields -> String
restoreCardText stamp region handle body f = unlines $
  [ "OpenGirl parcel restore card"
  , "Written " ++ stamp ++ ", BEFORE any change. Writing this card changed nothing on the land."
  , "Region: " ++ region ++ " (handle " ++ show handle ++ ")   Parcel local ID: " ++ show (pfLocalId f)
  , "If this land's settings ever need putting back by hand (About Land), these were there:"
  , ""
  , "Name:              " ++ txt (pfName f)
  , "Description:       " ++ txt (pfDesc f)
  , "Music URL:         " ++ orNone (pfMusicURL f)
  , "Media URL:         " ++ orNone (pfMediaURL f)
  , "Media texture ID:  " ++ uuidToString (pfMediaID f)
  , "Media auto scale:  " ++ show (pfMediaAutoScale f)
  , "Group:             " ++ uuidToString (pfGroupID f)
  , "Sale price:        L$" ++ show (pfSalePrice f) ++ "   authorized buyer " ++ uuidToString (pfAuthBuyerID f)
  , "Pass:              L$" ++ show (pfPassPrice f) ++ " for " ++ show (pfPassHours f) ++ " hours"
  , "Category:          " ++ show (pfCategory f)
  , "Snapshot ID:       " ++ uuidToString (pfSnapshotID f)
  , "Landing point:     " ++ showV3 (pfUserLocation f) ++ "   look at " ++ showV3 (pfUserLookAt f)
  , "Landing type:      " ++ show (pfLandingType f)
  , "Parcel flags:      " ++ hex32 (pfParcelFlags f)
  ]
  ++ [ "  ON:  " ++ n | (b, n) <- flagNames, pfParcelFlags f .&. b /= 0 ]
  ++ [ "  off: " ++ n | (b, n) <- flagNames, pfParcelFlags f .&. b == 0 ]
  ++ [ "  other bits on (no public name): " ++ hex32 rest | rest /= 0 ]
  ++ [ "" ] ++ mediaLines
  ++ [ "", "The update cannot set these. If a STOP names one, set it by hand in About Land:" ]
  ++ [ "  " ++ what ++ ": " ++ now k | (k, what) <- cannotCarry ]
  ++ [ "  Extended parcel options (ParcelExtendedFlags): " ++ block "ParcelExtendedFlags"
     , "  Parcel environment (ParcelEnvironmentBlock): " ++ block "ParcelEnvironmentBlock"
     , "  Access and ban lists: not in this reply; unchanged by the update" ]
  ++ [ "", "Everything the region sent (raw):", show body ]
  where
    txt = T.unpack . bytesText
    orNone s = if BS.null s then "(none)" else txt s
    rest = pfParcelFlags f .&. complement (foldr ((.|.) . fst) 0 flagNames)
    onOff i = if i == 0 then "off" else "on (" ++ show i ++ ")"
    mediaLines = case parcelMediaFromReply body of
      Right m ->
        [ "Media type:        " ++ orNone (pmType m)
        , "Media description: " ++ orNone (pmDesc m)
        , "Media size:        " ++ show (pmWidth m) ++ " x " ++ show (pmHeight m)
        , "Loop media:        " ++ onOff (pmLoop m)
        , "Hide media URL:    " ++ onOff (pmObscureMedia m)
        , "Hide music URL:    " ++ onOff (pmObscureMusic m) ]
      Left why -> [ "Media settings:    not readable (" ++ why ++ ")" ]
    now k = case parcelData body of
      Right pd | Just v <- Map.lookup k pd -> case v of
        LLSDBool b -> if b then "on" else "off"
        other -> show other
      _ -> "(not in this reply)"
    block k = case body of
      LLSDMap top | Just v <- Map.lookup k top -> show v
      _ -> "(not in this reply)"
