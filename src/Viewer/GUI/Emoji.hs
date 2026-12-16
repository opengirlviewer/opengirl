{-# LANGUAGE OverloadedStrings #-}
-- | Emoji shortcode → Unicode replacement for chat display.
module Viewer.GUI.Emoji (replaceEmoji, sendEmoji, emojiList) where

import qualified Data.Text as T
import Data.Text (Text)

-- | Replace :shortcode: patterns in text with Unicode emoji, and drop the emoji presentation selector (U+FE0F) and
-- the zero-width joiner (U+200D) for display: our monochrome emoji font draws each as a blank glyph, so "❤️"
-- showed a gap after the heart (emF1, 2026-09-30). Display only: what we send keeps them.
replaceEmoji :: Text -> Text
replaceEmoji = stripJoiners . replaceCodes

stripJoiners :: Text -> Text
stripJoiners t
  | T.any isJoiner t = T.filter (not . isJoiner) t
  | otherwise        = t
  where isJoiner c = c == '\xFE0F' || c == '\x200D'

replaceCodes :: Text -> Text
replaceCodes = replaceCodesWith lookupEmoji

-- | Send side (emoji fix 0, 2026-11-07): turn the :codes: our tables know into the emoji before the text goes to
-- the region, so other viewers see the emoji, not ":smile:". Picker table first, then the display table, so what
-- we show for our own line is what everyone gets. U+FE0F / U+200D are kept (only display strips them).
-- Display-side replacement is unchanged.
sendEmoji :: Text -> Text
sendEmoji = replaceCodesWith (\c -> case lookup c pickerCodes of
                                      Just e  -> Just e
                                      Nothing -> lookupEmoji c)

pickerCodes :: [(Text, Text)]
pickerCodes = concatMap snd emojiList

replaceCodesWith :: (Text -> Maybe Text) -> Text -> Text
replaceCodesWith lookupEmoji' t
  | T.null t        = t
  | not (hasColon t) = t  -- fast path: no colons, nothing to replace
  | otherwise        = go t
  where
    hasColon = T.any (== ':')
    go txt = case T.breakOn ":" txt of
      (before, rest)
        | T.null rest -> before
        | otherwise ->
          let after = T.tail rest  -- skip the opening ':'
          in case T.breakOn ":" after of
            (code, rest2)
              | T.null rest2 -> before <> ":" <> after  -- no closing ':'
              | otherwise ->
                case lookupEmoji' code of
                  Just emoji -> before <> emoji <> go (T.tail rest2)
                  Nothing    -> before <> ":" <> go after  -- not a known code, skip

-- | Lookup a shortcode (without colons) in the emoji table.
lookupEmoji :: Text -> Maybe Text
lookupEmoji code = case code of
  -- Smileys & People
  "smile"         -> Just "\x1F604"
  "grinning"      -> Just "\x1F600"
  "grin"          -> Just "\x1F601"
  "joy"           -> Just "\x1F602"
  "laughing"      -> Just "\x1F606"
  "sweat_smile"   -> Just "\x1F605"
  "rofl"          -> Just "\x1F923"
  "wink"          -> Just "\x1F609"
  "blush"         -> Just "\x1F60A"
  "innocent"      -> Just "\x1F607"
  "heart_eyes"    -> Just "\x1F60D"
  "kissing_heart" -> Just "\x1F618"
  "tongue"        -> Just "\x1F61B"
  "stuck_out_tongue" -> Just "\x1F61B"
  "thinking"      -> Just "\x1F914"
  "sunglasses"    -> Just "\x1F60E"
  "smirk"         -> Just "\x1F60F"
  "unamused"      -> Just "\x1F612"
  "pensive"       -> Just "\x1F614"
  "worried"       -> Just "\x1F61F"
  "confused"      -> Just "\x1F615"
  "frowning"      -> Just "\x2639\xFE0F"
  "disappointed"  -> Just "\x1F61E"
  "cry"           -> Just "\x1F622"
  "sob"           -> Just "\x1F62D"
  "angry"         -> Just "\x1F620"
  "rage"          -> Just "\x1F621"
  "scream"        -> Just "\x1F631"
  "hot_face"      -> Just "\x1F975"
  "skull"         -> Just "\x1F480"
  "ghost"         -> Just "\x1F47B"
  "alien"         -> Just "\x1F47D"
  "robot"         -> Just "\x1F916"
  "clown"         -> Just "\x1F921"
  "poop"          -> Just "\x1F4A9"
  "eyes"          -> Just "\x1F440"
  "wave"          -> Just "\x1F44B"
  "ok_hand"       -> Just "\x1F44C"
  "thumbsup"      -> Just "\x1F44D"
  "+1"            -> Just "\x1F44D"
  "thumbsdown"    -> Just "\x1F44E"
  "-1"            -> Just "\x1F44E"
  "clap"          -> Just "\x1F44F"
  "raised_hands"  -> Just "\x1F64C"
  "pray"          -> Just "\x1F64F"
  "muscle"        -> Just "\x1F4AA"
  "shrug"         -> Just "\x1F937"
  "facepalm"      -> Just "\x1F926"
  -- Hearts & Symbols
  "heart"         -> Just "\x2764\xFE0F"
  "red_heart"     -> Just "\x2764\xFE0F"
  "blue_heart"    -> Just "\x1F499"
  "green_heart"   -> Just "\x1F49A"
  "purple_heart"  -> Just "\x1F49C"
  "broken_heart"  -> Just "\x1F494"
  "fire"          -> Just "\x1F525"
  "100"           -> Just "\x1F4AF"
  "sparkles"      -> Just "\x2728"
  "star"          -> Just "\x2B50"
  "star2"         -> Just "\x1F31F"
  "zap"           -> Just "\x26A1"
  "boom"          -> Just "\x1F4A5"
  "check"         -> Just "\x2705"
  "x"             -> Just "\x274C"
  "question"      -> Just "\x2753"
  "exclamation"   -> Just "\x2757"
  "warning"       -> Just "\x26A0\xFE0F"
  -- Nature & Animals
  "sun"           -> Just "\x2600\xFE0F"
  "moon"          -> Just "\x1F319"
  "cloud"         -> Just "\x2601\xFE0F"
  "rainbow"       -> Just "\x1F308"
  "snowflake"     -> Just "\x2744\xFE0F"
  "dog"           -> Just "\x1F436"
  "cat"           -> Just "\x1F431"
  "fox"           -> Just "\x1F98A"
  "unicorn"       -> Just "\x1F984"
  "butterfly"     -> Just "\x1F98B"
  "rose"          -> Just "\x1F339"
  "sunflower"     -> Just "\x1F33B"
  "tree"          -> Just "\x1F333"
  -- Food & Drink
  "coffee"        -> Just "\x2615"
  "beer"          -> Just "\x1F37A"
  "wine_glass"    -> Just "\x1F377"
  "cocktail"      -> Just "\x1F378"
  "pizza"         -> Just "\x1F355"
  "cake"          -> Just "\x1F370"
  "cookie"        -> Just "\x1F36A"
  "icecream"      -> Just "\x1F368"
  -- Objects & Activities
  "gift"          -> Just "\x1F381"
  "trophy"        -> Just "\x1F3C6"
  "medal"         -> Just "\x1F3C5"
  "crown"         -> Just "\x1F451"
  "gem"           -> Just "\x1F48E"
  "money"         -> Just "\x1F4B0"
  "moneybag"      -> Just "\x1F4B0"
  "music"         -> Just "\x1F3B5"
  "notes"         -> Just "\x1F3B6"
  "camera"        -> Just "\x1F4F7"
  "phone"         -> Just "\x1F4F1"
  "laptop"        -> Just "\x1F4BB"
  "key"           -> Just "\x1F511"
  "lock"          -> Just "\x1F512"
  "bulb"          -> Just "\x1F4A1"
  "megaphone"     -> Just "\x1F4E3"
  "bell"          -> Just "\x1F514"
  "rocket"        -> Just "\x1F680"
  "airplane"      -> Just "\x2708\xFE0F"
  "house"         -> Just "\x1F3E0"
  "party"         -> Just "\x1F389"
  "balloon"       -> Just "\x1F388"
  "tada"          -> Just "\x1F389"
  -- Arrows & Misc
  "arrow_up"      -> Just "\x2B06\xFE0F"
  "arrow_down"    -> Just "\x2B07\xFE0F"
  "arrow_left"    -> Just "\x2B05\xFE0F"
  "arrow_right"   -> Just "\x27A1\xFE0F"
  -- Faces (extras commonly used)
  "smiley"        -> Just "\x1F603"
  "slightly_smiling" -> Just "\x1F642"
  "upside_down"   -> Just "\x1F643"
  "winking"       -> Just "\x1F609"
  "relaxed"       -> Just "\x263A\xFE0F"
  "yum"           -> Just "\x1F60B"
  "hugging"       -> Just "\x1F917"
  "hug"           -> Just "\x1F917"
  "zipper_mouth"  -> Just "\x1F910"
  "sleeping"      -> Just "\x1F634"
  "zzz"           -> Just "\x1F4A4"
  "sick"          -> Just "\x1F912"
  "nerd"          -> Just "\x1F913"
  "devil"         -> Just "\x1F608"
  "imp"           -> Just "\x1F47F"
  "angel"         -> Just "\x1F607"
  "kiss"          -> Just "\x1F48B"
  "100_percent"   -> Just "\x1F4AF"
  "lol"           -> Just "\x1F602"
  "xd"            -> Just "\x1F606"
  "o/"            -> Just "\x1F44B"
  "ok"            -> Just "\x1F44C"
  "cool"          -> Just "\x1F60E"
  "sad"           -> Just "\x1F622"
  "mad"           -> Just "\x1F620"
  "love"          -> Just "\x2764\xFE0F"
  "haha"          -> Just "\x1F602"
  "wow"           -> Just "\x1F62E"
  "omg"           -> Just "\x1F631"
  "brb"           -> Just "\x1F3C3"
  "gg"            -> Just "\x1F3C6"
  "ty"            -> Just "\x1F64F"
  "np"            -> Just "\x1F44D"
  _               -> Nothing

-- | All emoji shortcodes grouped by category for the picker.
-- Returns [(category, [(shortcode, unicode)])]
emojiList :: [(Text, [(Text, Text)])]
emojiList =
  [ ("Smileys", [ ("smile", "\x1F604"), ("grin", "\x1F601"), ("joy", "\x1F602")
                , ("wink", "\x1F609"), ("blush", "\x1F60A"), ("heart_eyes", "\x1F60D")
                , ("sunglasses", "\x1F60E"), ("thinking", "\x1F914"), ("smirk", "\x1F60F")
                , ("unamused", "\x1F612"), ("cry", "\x1F622"), ("sob", "\x1F62D")
                , ("angry", "\x1F620"), ("scream", "\x1F631"), ("sleeping", "\x1F634")
                , ("nerd", "\x1F913"), ("hug", "\x1F917"), ("yum", "\x1F60B")
                , ("cool", "\x1F60E"), ("wow", "\x1F62E"), ("devil", "\x1F608")
                , ("hot_face", "\x1F975") ])
  , ("Gestures", [ ("thumbsup", "\x1F44D"), ("thumbsdown", "\x1F44E"), ("wave", "\x1F44B")
                 , ("ok_hand", "\x1F44C"), ("clap", "\x1F44F"), ("pray", "\x1F64F")
                 , ("muscle", "\x1F4AA"), ("shrug", "\x1F937"), ("facepalm", "\x1F926") ])
  , ("Hearts", [ ("heart", "\x2764\xFE0F"), ("blue_heart", "\x1F499"), ("green_heart", "\x1F49A")
               , ("purple_heart", "\x1F49C"), ("broken_heart", "\x1F494"), ("kiss", "\x1F48B") ])
  , ("Symbols", [ ("fire", "\x1F525"), ("100", "\x1F4AF"), ("sparkles", "\x2728")
                , ("star", "\x2B50"), ("zap", "\x26A1"), ("boom", "\x1F4A5")
                , ("check", "\x2705"), ("x", "\x274C"), ("warning", "\x26A0\xFE0F") ])
  , ("Nature", [ ("sun", "\x2600\xFE0F"), ("moon", "\x1F319"), ("rainbow", "\x1F308")
               , ("snowflake", "\x2744\xFE0F"), ("rose", "\x1F339"), ("cat", "\x1F431")
               , ("dog", "\x1F436"), ("fox", "\x1F98A"), ("unicorn", "\x1F984") ])
  , ("Objects", [ ("coffee", "\x2615"), ("beer", "\x1F37A"), ("pizza", "\x1F355")
                , ("gift", "\x1F381"), ("trophy", "\x1F3C6"), ("crown", "\x1F451")
                , ("gem", "\x1F48E"), ("money", "\x1F4B0"), ("rocket", "\x1F680")
                , ("party", "\x1F389"), ("music", "\x1F3B5"), ("bell", "\x1F514") ])
  , ("SL Chat", [ ("lol", "\x1F602"), ("gg", "\x1F3C6"), ("ty", "\x1F64F")
                , ("np", "\x1F44D"), ("brb", "\x1F3C3"), ("zzz", "\x1F4A4")
                , ("o/", "\x1F44B"), ("xd", "\x1F606"), ("omg", "\x1F631") ])
  ]
