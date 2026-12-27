{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
-- | The text a shape, skin, hair ... is stored as on Second Life's servers ("LLWearable version 22"): read it, change
-- the name or some numbers, write it back.
--
-- Lossless is the rule above all others: an unedited text goes out byte for byte as it came in, and an edit touches
-- only the lines it names. So the raw bytes are kept, and nothing that was not edited is ever written anew.
--
-- Ported from Linden's viewer, commit 7cf7086a: indra/llappearance/llwearable.cpp (exportStream, importStream,
-- getNextPopulatedLine, terse_F32_to_string). Copyright (C) 2010, Linden Research, Inc., LGPL 2.1.
-- lane-AVATAR, 2026-12-22; test: app/WearableTextSelftest.hs.
module Viewer.Avatar.Wearable
  ( Wearable
    -- * Reading and writing
  , parseWearable
  , printWearable
    -- * What a text says
  , wearableVersion
  , wearableType
  , wearableName
  , wearableDescription
  , wearableParams
    -- * Edits
  , setWearableName
  , setWearableParams
  , formatWeight
  ) where

import Control.Monad (guard, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM

import LLAppearance.AppearanceDefines (pattern TEX_NUM_INDICES)
import LLAppearance.WearableType (pattern WT_COUNT)
import LLMessage.DBStrings (pattern DB_INV_ITEM_NAME_STR_LEN)

-- | A text that was read, in pieces. The pieces in this order are the whole text.
data Wearable = Wearable
  { wVersion :: !Int
  , wType    :: !Int
  , wHead    :: !ByteString   -- up to the name line
  , wName    :: !Line
  , wDesc    :: !Line
  , wMiddle  :: !ByteString   -- permissions, sale info, type
  , wCount   :: !NumLine      -- "parameters N"
  , wParams  :: ![ParamLine]
  , wTail    :: !ByteString   -- from the textures to the end
  } deriving (Eq)

-- | A line: its text, and the bytes that end it (a newline, with or without a carriage return; nothing at the very end).
data Line = Line
  { lnText :: !ByteString
  , lnEnd  :: !ByteString
  } deriving (Eq)

-- | A line cut around the one number an edit may replace. Blank lines in front of it belong to 'nlBefore'.
data NumLine = NumLine
  { nlBefore :: !ByteString
  , nlNumber :: !ByteString
  , nlAfter  :: !ByteString
  } deriving (Eq)

data ParamLine = ParamLine
  { plId     :: !Int
  , plWeight :: !Float
  , plLine   :: !NumLine
  } deriving (Eq)

-- | Linden's caps (importStream): a line buffer of 2048 bytes with its end mark, 1000 parameters, 100 textures.
maxLine, maxParams, maxTextures :: Int
maxLine     = 2047
maxParams   = 1000
maxTextures = 100

-- | Our own cap on the whole text.
maxBytes :: Int
maxBytes = 64 * 1024

-- | 22 is what viewers write today (avatar_lad.xml, wearable_definition_version). Linden's reader also takes 24.
versionOk :: Int -> Bool
versionOk v = (v >= 1 && v <= 22) || v == 24

-- ---------------------------------------------------------------------------
-- Reading and writing
-- ---------------------------------------------------------------------------

-- | Read a text the way Linden's viewer does, or say in plain words why it can't be read. We refuse some broken texts
-- that theirs lets pass: a count below zero, more texture lines than the count says, a version below 1, and weights
-- that are no plain decimal number ("nan", "inf", "0x10", "1.5abc").
parseWearable :: ByteString -> Either String Wearable
parseWearable whole = do
  when (B.length whole > maxBytes) $ Left "The text is bigger than 64 KiB."
  (header, s1) <- filledLine "its first line" whole
  version <- orElse "This is not a wearable text: it has to start with \"LLWearable version\" and a number."
                    (headerVersion (plain header))
  unless (versionOk version) $ Left ("Version " ++ show version ++ " of the format is not one we can read.")
  (name, s2) <- nextLine "the name" s1
  (desc, s3) <- nextLine "the description" s2
  s4 <- skipBlock "permissions" s3 >>= skipBlock "sale_info"
  (typeLine, s5) <- filledLine "the type" s4
  (kind, _, _) <- orElse "The line \"type N\" is not where it belongs." (wordThenInt "type" (plain typeLine))
  unless (kind >= 0 && kind < fromIntegral WT_COUNT) $ Left ("There is no wearable type " ++ show kind ++ ".")
  (countLine, s6) <- filledLine "the parameters" s5
  (count, from, after) <- orElse "The line \"parameters N\" is not where it belongs."
                                 (wordThenInt "parameters" (plain countLine))
  unless (count >= 0 && count <= maxParams) $
    Left ("The text claims " ++ show count ++ " parameters; only 0 to " ++ show maxParams ++ " can be right.")
  (params, s7) <- paramLines count s6
  checkTextures s7
  pure $! Wearable
    { wVersion = version
    , wType    = kind
    , wHead    = consumed whole s1
    , wName    = name
    , wDesc    = desc
    , wMiddle  = consumed s3 s5
    , wCount   = cut (consumed s5 s6) countLine from after
    , wParams  = params
    , wTail    = s7
    }

-- | The text again. Without an edit in between: the very bytes that were read.
printWearable :: Wearable -> ByteString
printWearable w = B.concat $
  [wHead w] ++ raw (wName w) ++ raw (wDesc w) ++ [wMiddle w] ++ rawNum (wCount w)
    ++ concatMap (rawNum . plLine) (wParams w) ++ [wTail w]
  where
    raw l    = [lnText l, lnEnd l]
    rawNum n = [nlBefore n, nlNumber n, nlAfter n]

-- ---------------------------------------------------------------------------
-- What a text says
-- ---------------------------------------------------------------------------

-- | The version of the format, 22 in anything a viewer writes today.
wearableVersion :: Wearable -> Int
wearableVersion = wVersion

-- | 0 is a shape, 1 a skin, 2 hair, 3 eyes; the clothes follow.
wearableType :: Wearable -> Int
wearableType = wType

-- | The name line as it stands, with its spaces and without its line end.
wearableName :: Wearable -> ByteString
wearableName = plain . wName

-- | The description line, likewise.
wearableDescription :: Wearable -> ByteString
wearableDescription = plain . wDesc

-- | The numbers as they stand in the text, not held to any slider's range. When an id is there twice, the last line
-- counts, as in Linden's reader.
wearableParams :: Wearable -> IntMap Float
wearableParams w = IM.fromList [ (plId p, plWeight p) | p <- wParams w ]

-- ---------------------------------------------------------------------------
-- Edits
-- ---------------------------------------------------------------------------

-- | Change the name line and nothing else. The name is cleaned the way Linden's viewer cleans the names of inventory
-- items: every byte that is not printable ASCII and every "|" becomes a space, spaces at both ends go, 63 bytes stay
-- (DB_INV_ITEM_NAME_STR_LEN, the length llagentwearables.cpp:397 and llviewerwearable.cpp:114 cut to). A newline
-- becomes a space too, because the name is one line here. When nothing is left the old name stays.
setWearableName :: ByteString -> Wearable -> Wearable
setWearableName new w
  | B.null cleaned = w
  | otherwise      = reread w (printWearable w { wName = (wName w) { lnText = cleaned } })
  where
    cleaned = B.take (fromIntegral DB_INV_ITEM_NAME_STR_LEN) (trimmed (B8.map printable new))
    trimmed = B8.dropWhileEnd (== ' ') . B8.dropWhile (== ' ')
    printable c
      | c < ' ' || c > '~' || c == '|' = ' '
      | otherwise                      = c

-- | Set the given numbers. An id that is in the text gets the new weight on its line (on the last one, if it is there
-- twice); a line that already says the number stays as it is written. Ids that are not in the text are added behind
-- the last parameter, and the count line is corrected. Every other byte stays.
--
-- A weight that is not a finite number is left out: its line stays as it was.
--
-- Only the given ids change. Some sliders drive other numbers that have lines of their own in a shape (105 drives 626,
-- 627 and 843); Linden's viewer writes those lines too, so the caller has to give them as well:
-- 'Viewer.Avatar.ShapeTable.withDriven' adds them.
setWearableParams :: IntMap Float -> Wearable -> Wearable
setWearableParams asked w
  | IM.null wanted = w
  | otherwise      = reread w (printWearable w { wCount = countLine, wParams = edited ++ added })
  where
    wanted = IM.filter (\v -> not (isNaN v || isInfinite v)) asked
    lastAt = IM.fromList (zip (map plId (wParams w)) [0 :: Int ..])
    edited = zipWith edit [0 ..] (wParams w)
    edit i p = case IM.lookup (plId p) wanted of
      Just v | IM.lookup (plId p) lastAt == Just i -> setWeight v p
      _                                            -> p
    added = [ newParam (lineEnd (wCount w)) k v | (k, v) <- IM.toAscList (wanted `IM.difference` lastAt) ]
    countLine
      | null added = wCount w
      | otherwise  = (wCount w) { nlNumber = B8.pack (show (length edited + length added)) }

-- | A weight as Linden's viewer writes it (terse_F32_to_string): two decimals, without the zeros at the end and
-- without the zero in front of the point: "1.2", "24", ".59", "-.59", "0". A tiny number below zero gives "-0", as
-- there. The C format it uses rounds the exact value and takes the even digit on a tie, and so does 'round'.
--
-- Huge numbers keep all their digits, as in C, and never get an exponent. For values that are no finite number C
-- writes words; we write "0" for not-a-number and the biggest Float for an infinity, so the text always holds digits.
formatWeight :: Float -> ByteString
formatWeight f
  | isNaN f      = "0"
  | isInfinite f = formatWeight (signum f * 3.4028235e38)
  | otherwise    = B8.pack (minus ++ units ++ cents)
  where
    (u, c) = (round (abs (toRational f) * 100) :: Integer) `quotRem` 100
    minus = if f < 0 || isNegativeZero f then "-" else ""
    units = if u == 0 && c /= 0 then "" else show u
    cents
      | c == 0          = ""
      | c `rem` 10 == 0 = '.' : show (c `quot` 10)
      | c < 10          = ".0" ++ show c
      | otherwise       = '.' : show c

-- | The edited text, read again, so a 'Wearable' always says what its text says. An edit that would make a text
-- nobody can read (more than 1000 parameters, more than 64 KiB) is not made: the old one comes back.
reread :: Wearable -> ByteString -> Wearable
reread old = either (const old) id . parseWearable

setWeight :: Float -> ParamLine -> ParamLine
setWeight v p
  | v == plWeight p || fmap fst (scanWeight written) == Just (plWeight p) = p
  | otherwise = p { plLine = (plLine p) { nlNumber = written } }
  where
    written = formatWeight v

newParam :: ByteString -> Int -> Float -> ParamLine
newParam end k v = ParamLine k v (NumLine (B8.pack (show k) <> " ") (formatWeight v) end)

-- | The bytes that end a line.
lineEnd :: NumLine -> ByteString
lineEnd = B8.takeWhileEnd (\c -> c == '\r' || c == '\n') . nlAfter

-- ---------------------------------------------------------------------------
-- Lines
-- ---------------------------------------------------------------------------

orElse :: String -> Maybe a -> Either String a
orElse why = maybe (Left why) Right

-- | What was read between two points: the bytes of @s@ in front of @rest@, which is the end of @s@.
consumed :: ByteString -> ByteString -> ByteString
consumed s rest = B.take (B.length s - B.length rest) s

-- | A line's text as C sees it: up to the first zero byte.
plain :: Line -> ByteString
plain = B.takeWhile (/= 0) . lnText

-- | The next line and the text behind it. @what@ names the line in the reason.
nextLine :: String -> ByteString -> Either String (Line, ByteString)
nextLine what s
  | B.null s                = Left ("The text ends before " ++ what ++ ".")
  | B.length body > maxLine = Left ("A line is longer than " ++ show maxLine ++ " bytes, at " ++ what ++ ".")
  | otherwise               = Right (Line text end, B.drop (B.length body + 1) s)
  where
    body = B8.takeWhile (/= '\n') s
    text = B8.dropWhileEnd (== '\r') body
    end  = B.take (B.length body + 1 - B.length text) (B.drop (B.length text) s)

-- | The next line that is not empty (getNextPopulatedLine).
filledLine :: String -> ByteString -> Either String (Line, ByteString)
filledLine what s = do
  (l, rest) <- nextLine what s
  if B.null (plain l) then filledLine what rest else Right (l, rest)

-- | Past a block: "permissions 0" or "sale_info 0", then lines up to the one that says "}". Linden's readers skip the
-- words they don't know in there, so a block may hold anything.
skipBlock :: ByteString -> ByteString -> Either String ByteString
skipBlock word s = do
  (l, inside) <- filledLine ("the " ++ block) s
  case wordThenInt word (skipSpace (plain l)) of
    Just (0, _, _) -> toEnd inside
    _              -> Left ("There is no " ++ block ++ " where one belongs.")
  where
    block = B8.unpack word ++ " block"
    toEnd t = do
      (l, rest) <- nextLine ("the end of the " ++ block) t
      if firstWord (plain l) == "}" then Right rest else toEnd rest

-- | As many parameter lines as the count says.
paramLines :: Int -> ByteString -> Either String ([ParamLine], ByteString)
paramLines count = go 1 []
  where
    go n done s
      | n > count = Right (reverse done, s)
      | otherwise = do
          let which = " " ++ show n ++ " of " ++ show count
          (l, rest) <- filledLine ("parameter" ++ which) s
          p <- orElse ("Parameter" ++ which ++ " is not a number and a weight.") (paramLine (consumed s rest) l)
          p `seq` go (n + 1) (p : done) rest

-- | "id weight". What stands behind the weight is not looked at, only kept.
paramLine :: ByteString -> Line -> Maybe ParamLine
paramLine rawLine l = do
  (k, behind) <- scanInt (plain l)
  guard (startsWithSpace behind)
  let from = skipSpace behind
  (weight, after) <- scanWeight from
  pure (ParamLine k weight (cut rawLine l from after))

-- | Cut a line around its number. @rawLine@ ends with the line and may hold blank lines in front of it; @from@ is the
-- line's plain text from the number on, @after@ the plain text behind the number.
cut :: ByteString -> Line -> ByteString -> ByteString -> NumLine
cut rawLine l from after = NumLine (B.take at rawLine) num behind
  where
    lineAt = B.length rawLine - B.length (lnText l) - B.length (lnEnd l)
    at     = lineAt + B.length (plain l) - B.length from
    (num, behind) = B.splitAt (B.length from - B.length after) (B.drop at rawLine)

-- | The textures line and the lines it counts. Nothing in there is ever edited, so it is only checked.
checkTextures :: ByteString -> Either String ()
checkTextures s = do
  (l, inside) <- filledLine "the textures" s
  (count, _, _) <- orElse "The line \"textures N\" is not where it belongs, or there are more parameters than the text says."
                          (wordThenInt "textures" (plain l))
  unless (count >= 0 && count <= maxTextures) $
    Left ("The text claims " ++ show count ++ " textures; only 0 to " ++ show maxTextures ++ " can be right.")
  behind <- go count 1 inside
  case filledLine "" behind of
    Right (extra, _) | isTexture (plain extra) -> Left "There are more textures than the text says."
    _                                          -> Right ()
  where
    go count n t
      | n > count = Right t
      | otherwise = do
          let which = " " ++ show n ++ " of " ++ show count
          (l, rest) <- filledLine ("texture" ++ which) t
          unless (isTexture (plain l)) $ Left ("Texture" ++ which ++ " is not a number and a picture id.")
          go count (n + 1 :: Int) rest

-- ---------------------------------------------------------------------------
-- Words and numbers, as sscanf takes them
-- ---------------------------------------------------------------------------

isSpaceC :: Char -> Bool
isSpaceC c = c == ' ' || (c >= '\t' && c <= '\r')

skipSpace :: ByteString -> ByteString
skipSpace = B8.dropWhile isSpaceC

startsWithSpace, atWordEnd :: ByteString -> Bool
startsWithSpace = maybe False (isSpaceC . fst) . B8.uncons
atWordEnd       = maybe True (isSpaceC . fst) . B8.uncons

firstWord :: ByteString -> ByteString
firstWord = B8.takeWhile (not . isSpaceC) . skipSpace

headerVersion :: ByteString -> Maybe Int
headerVersion s = do
  behind <- B.stripPrefix "LLWearable" s
  (version, _, _) <- wordThenInt "version" (skipSpace behind)
  pure version

-- | A word, then a whole number. Also gives the text from the number on, and the text behind it.
wordThenInt :: ByteString -> ByteString -> Maybe (Int, ByteString, ByteString)
wordThenInt word s = do
  from <- skipSpace <$> B.stripPrefix word s
  (n, after) <- scanInt from
  guard (atWordEnd after)
  pure (n, from, after)

-- | "index picture-id". Linden's reader still takes the old ids that lack the last dash.
isTexture :: ByteString -> Bool
isTexture s = case scanInt s of
  Nothing          -> False
  Just (n, behind) -> n >= 0 && n < fromIntegral TEX_NUM_INDICES && startsWithSpace behind && isUuid (firstWord behind)
  where
    isUuid u = map B.length (B8.split '-' u) `elem` [[8, 4, 4, 4, 12], [8, 4, 4, 16]]
                 && B8.all (\c -> c == '-' || isHexDigit c) u

-- | A whole number of at most 32 bits, white space in front of it allowed.
scanInt :: ByteString -> Maybe (Int, ByteString)
scanInt s = do
  let (negative, unsigned) = sign (skipSpace s)
      (digits, rest)       = B8.span isDigit unsigned
      value                = (if negative then negate else id) (digitsValue digits)
  guard (not (B.null digits) && value >= -2147483648 && value <= 2147483647)
  pure (fromInteger value, rest)

-- | A decimal number up to the next white space, with or without an exponent (old viewers wrote "1e-005"). It must fit
-- a Float. 64 digits are more than any Float needs; the cap keeps a hostile line from costing time.
scanWeight :: ByteString -> Maybe (Float, ByteString)
scanWeight s = do
  let (negative, unsigned) = sign (skipSpace s)
      (units, behindUnits) = B8.span isDigit unsigned
      (part, behindPart)   = case B8.uncons behindUnits of
                               Just ('.', r) -> B8.span isDigit r
                               _             -> (B.empty, behindUnits)
      digits               = units <> part
  guard (not (B.null digits) && B.length digits <= 64)
  (ten, rest) <- scanExponent behindPart
  guard (atWordEnd rest)
  let size = fromRational (fromInteger (digitsValue digits) * 10 ^^ (ten - B.length part))
  guard (not (isInfinite size))
  pure (if negative then negate size else size, rest)

scanExponent :: ByteString -> Maybe (Int, ByteString)
scanExponent s = case B8.uncons s of
  Just (c, r) | c == 'e' || c == 'E' -> do
    let (negative, unsigned) = sign r
        (digits, rest)       = B8.span isDigit unsigned
        size                 = fromInteger (digitsValue digits)
    guard (not (B.null digits) && B.length digits <= 3)
    pure (if negative then negate size else size, rest)
  _ -> Just (0, s)

sign :: ByteString -> (Bool, ByteString)
sign s = case B8.uncons s of
  Just ('-', r) -> (True, r)
  Just ('+', r) -> (False, r)
  _             -> (False, s)

digitsValue :: ByteString -> Integer
digitsValue = B8.foldl' (\n c -> n * 10 + toInteger (digitToInt c)) 0
