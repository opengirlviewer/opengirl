-- | Profile edit + Save, pure (lane-ALPHA 2026-10-24).
--
-- AvatarPropertiesUpdate carries EVERY profile field, so Save must send back each one as
-- last read from the server (AvatarPropertiesReply) and change only what the user edited
-- (the About). Until 10-24 the update hard-coded FLImageID null, FLAboutText "", ProfileURL
-- "" and the two publish flags, so every Save blanked them on the server.
--
-- The About box is the engine's About input buffer (501 bytes = 500 + NUL, its own size since
-- 10-26; every other field is 256; set with setInputBuf, read with getInputBuf), so an About
-- longer than 500 bytes cannot be put in the box whole: it stays read-only and Save refuses,
-- rather than cutting it.
--
-- [PROFILE-CUT] 2026-12-21: the grid keeps far longer texts than the old reply can carry (it gives at
-- most 500 bytes of About and one length byte's worth of first life text), and the update REPLACES
-- what the grid holds. Until 12-21 a Save, even with no edit, sent such a cut text back and the rest
-- was gone in every viewer. Now a text that may be only the start of a longer one is never sent back:
-- Save refuses in plain words and sends nothing. With no edit nothing is sent at all.
module Viewer.GUI.ProfileEdit
  ( aboutEditByteCap
  , aboutWholeCap
  , fieldWholeCap
  , aboutByteLength
  , aboutEditable
  , aboutReadOnlyNote
  , ProfileFields(..)
  , ProfileSaveRefusal(..)
  , refusalText
  , sendBackRisk
  , profileSave
  , publishFlagsFromReply
  , avatarPropertiesUpdateBody
  , parseBornOn
  , bornOnLabel
  ) where

import Data.Bits ((.&.), shiftR)
import Data.Char (isDigit, isSpace)
import Data.Time.Calendar (Day, fromGregorianValid, diffDays)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import LLCommon.UUID (LLUUID(..))

-- | Bytes the About box holds = the server's About cap, MEASURED 10-26 (BoxName aboutprobe: 600 ASCII
-- bytes on the wire, 500 kept; exactly 500 kept whole; 501 cut to 500). The engine's About buffer
-- is 501 bytes including the NUL (engine/ui_input_buffers.h kAboutBytes). LLMessage.DBStrings
-- DB_USER_ABOUT_STR_LEN (511) is NOT what the server enforces: a 511-byte About came back as 498.
-- Until 10-26 the cap was 255 (the shared 256-byte buffer), and a 300-byte About the server had
-- stored could not be edited.
aboutEditByteCap :: Int
aboutEditByteCap = 500

utf8Len :: T.Text -> Int
utf8Len = BS.length . TE.encodeUtf8

-- | UTF-8 bytes of a text (what the box and the wire count).
{-# INLINE aboutByteLength #-}
aboutByteLength :: T.Text -> Int
aboutByteLength = utf8Len

-- | The longest About that is surely whole when it is read back. The reply keeps at most 500 bytes, cut
-- at a whole character (10-26: 600 -> 500, 511 -> 498) and a character has at most 4 bytes, so an About
-- of 497 to 500 bytes may be the start of a longer one.
aboutWholeCap :: Int
aboutWholeCap = aboutEditByteCap - 4

-- | The same for the first life text and the profile URL. Their field holds 254 bytes; where the grid
-- cuts them is NOT measured (it cuts the About at 500, not at the old constant 511), so this keeps a
-- margin for a cut at 240 or later.
fieldWholeCap :: Int
fieldWholeCap = 236

-- | Whether an About can be edited here: it is surely whole and fits the box; longer stays read-only.
{-# INLINE aboutEditable #-}
aboutEditable :: T.Text -> Bool
aboutEditable t = utf8Len t <= aboutWholeCap

-- | The line under an About that stays read-only.
{-# INLINE aboutReadOnlyNote #-}
aboutReadOnlyNote :: T.Text -> T.Text
aboutReadOnlyNote t
  | n > aboutEditByteCap = T.pack ("This About is " ++ show n ++ " bytes; editing here holds "
                                   ++ show aboutEditByteCap ++ ", so it stays read-only for now.")
  | otherwise = T.pack ("This About may be longer than OpenGirl can read, so it stays read-only for now: "
                        ++ "saving it here could cut it.")
  where n = utf8Len t

-- | The fields AvatarPropertiesUpdate sends, as read back from AvatarPropertiesReply.
data ProfileFields = ProfileFields
  { pfImage         :: !LLUUID
  , pfFLImage       :: !LLUUID
  , pfAbout         :: !T.Text
  , pfFLAbout       :: !T.Text
  , pfURL           :: !T.Text
  , pfAllowPublish  :: !Bool
  , pfMaturePublish :: !Bool
  } deriving (Eq, Show)

data ProfileSaveRefusal
  = AboutTooLong !Int            -- ^ bytes; the box holds more than an About that can be read back whole
  | FieldTooLong !String !Int    -- ^ a Var1 field over 254 bytes (cannot come from a reply)
  | AboutMayBeCut                -- ^ the About read back may be only the start of the stored one
  | FieldMayBeCut !String        -- ^ the same for the first life text or the profile URL
  | NotReadWhole                 -- ^ the reply ended early, or a picture id could not be read
  | ChangedMeanwhile             -- ^ the About read now is not the one the edit started from
  deriving (Eq, Show)

-- | The refusal in plain words, for the toast under "Profile not saved". Never the constructor:
-- shots7b (10-25) showed the raw "AboutTooLong 300".
{-# INLINE refusalText #-}
refusalText :: ProfileSaveRefusal -> T.Text
refusalText r = T.pack $ case r of
  AboutTooLong n   -> "About is " ++ show n ++ " bytes, the limit is " ++ show aboutWholeCap ++ "."
  FieldTooLong f n -> "The " ++ f ++ " is " ++ show n ++ " bytes, the limit is 254."
  AboutMayBeCut    -> "Your About may be longer than OpenGirl can read, and saving it here could cut it. "
                      ++ "Nothing was changed."
  FieldMayBeCut f  -> "The " ++ f ++ " in your profile may be longer than OpenGirl can read, and a Save here "
                      ++ "could cut it. Nothing was changed. Use another viewer to edit your profile for now."
  NotReadWhole     -> "OpenGirl could not read your whole profile. Nothing was changed. "
                      ++ "Close the profile, open it again and try once more."
  ChangedMeanwhile -> "Your profile changed while you were editing. Nothing was saved. "
                      ++ "Copy your text, press Cancel, then Edit Profile again."

-- | A field the person does NOT edit here (first life text, profile URL) that a Save could cut: the
-- update sends it back as read, and what was read may be only its start. Asked before the edit begins,
-- so nobody types an About that can't be saved, and again by 'profileSave'.
{-# INLINE sendBackRisk #-}
sendBackRisk :: ProfileFields -> Maybe ProfileSaveRefusal
sendBackRisk readBack = case [ risk | (name, t) <- fields, Just risk <- [riskOf name (utf8Len t)] ] of
    (r : _) -> Just r
    []      -> Nothing
  where
    fields = [("first life text", pfFLAbout readBack), ("profile URL", pfURL readBack)]
    riskOf name n
      | n > 254           = Just (FieldTooLong name n)
      | n > fieldWholeCap = Just (FieldMayBeCut name)
      | otherwise         = Nothing

-- | Save: @startedFrom@ = the About the edit began with, the fields as last read, the box's text.
-- 'Nothing' = the box holds what the grid holds: there is nothing to send. Otherwise every field as
-- read, with only the About replaced. Refused (nothing is sent) when a text read back may be only the
-- start of the stored one, when the box is too long, or when the About was read again meanwhile and is
-- different now (the box then never held it).
{-# INLINE profileSave #-}
profileSave :: T.Text -> ProfileFields -> T.Text -> Either ProfileSaveRefusal (Maybe ProfileFields)
profileSave startedFrom readBack box
  | box == pfAbout readBack                = Right Nothing
  | startedFrom /= pfAbout readBack        = Left ChangedMeanwhile
  | utf8Len (pfAbout readBack) > aboutEditByteCap = Left (AboutTooLong (utf8Len (pfAbout readBack)))
  | not (aboutEditable (pfAbout readBack)) = Left AboutMayBeCut
  | not (aboutEditable box)                = Left (AboutTooLong (utf8Len box))
  | Just risk <- sendBackRisk readBack     = Left risk
  | otherwise                              = Right (Just readBack { pfAbout = box })

-- | (AllowPublish, MaturePublish) from the reply's Flags word: bit 0x1 and bit 0x2.
{-# INLINE publishFlagsFromReply #-}
publishFlagsFromReply :: Word32 -> (Bool, Bool)
publishFlagsFromReply fl = (fl .&. 0x1 /= 0, fl .&. 0x2 /= 0)

-- | The PropertiesData block of AvatarPropertiesUpdate: ImageID, FLImageID, AboutText (Var2),
-- FLAboutText (Var1), AllowPublish, MaturePublish, ProfileURL (Var1). Strings carry their NUL.
{-# INLINE avatarPropertiesUpdateBody #-}
avatarPropertiesUpdateBody :: ProfileFields -> [Word8]
avatarPropertiesUpdateBody pf = concat
  [ BS.unpack (uuidBytes (pfImage pf))
  , BS.unpack (uuidBytes (pfFLImage pf))
  , var2 (pfAbout pf)
  , var1 (pfFLAbout pf)
  , [boolByte (pfAllowPublish pf)]
  , [boolByte (pfMaturePublish pf)]
  , var1 (pfURL pf)
  ]
  where
    bytesZ t = BS.unpack (TE.encodeUtf8 t) ++ [0]
    var1 t = let b = bytesZ t in fromIntegral (length b) : b
    var2 t = let b = bytesZ t; n = length b
             in fromIntegral (n .&. 0xFF) : fromIntegral (n `shiftR` 8) : b
    boolByte b = if b then 1 else 0

-- | The born date as AvatarPropertiesReply sends it: the live grid sends @M/D/YYYY@
-- ("8/17/2026", measured 10-25); @YYYY-MM-DD@ is accepted too. Anything else, or a date
-- that does not exist, is 'Nothing': never a guessed default date.
{-# INLINE parseBornOn #-}
parseBornOn :: String -> Maybe Day
parseBornOn raw = case splitOn '/' s of
    [m, d, y] | digits 1 2 m && digits 1 2 d && digits 4 4 y -> valid y m d
    _ -> case splitOn '-' s of
      [y, m, d] | digits 4 4 y && digits 1 2 m && digits 1 2 d -> valid y m d
      _ -> Nothing
  where
    s = reverse (dropWhile blank (reverse (dropWhile blank raw)))
    blank c = isSpace c || c == '\0'
    digits lo hi t = all isDigit t && length t >= lo && length t <= hi
    valid y m d = fromGregorianValid (read y) (read m) (read d)
    splitOn c t = case break (== c) t of
      (a, [])     -> [a]
      (a, _:rest) -> a : splitOn c rest

-- | The Profile header's born line: the server's date, then the age when the date parses
-- ("8/17/2026 (2mo)"). An unparseable date is shown as sent, with NO age.
{-# INLINE bornOnLabel #-}
bornOnLabel :: Day -> String -> String
bornOnLabel today raw = case parseBornOn raw of
    Nothing   -> raw
    Just born -> raw ++ " (" ++ ageText (diffDays today born) ++ ")"
  where
    ageText days
      | years >= 1 = show (floor years :: Int) ++ "y"
      | otherwise  = show (max 0 (days `div` 30)) ++ "mo"
      where years = fromIntegral days / 365.25 :: Double
