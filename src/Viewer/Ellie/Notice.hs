{-# LANGUAGE OverloadedStrings #-}

-- | The notice before the first question to a company: what is sent, to whom, whose plan
-- pays. Until the user presses its OK button no request leaves: 'Viewer.Ellie.submitEllieText'
-- holds the question, and 'Viewer.Ellie.Providers.installCompanyProvider' refuses to send.
-- Shown once per company and way of paying.
--
-- The words must agree with the Ellie part of https://opengirlviewer.com/privacy.html.
-- FREE: pure.
module Viewer.Ellie.Notice
  ( EllieNotice(..)
  , EllieHeld(..)
  , ellieNoticeVersion
  , ellieNoticeKey
  , ellieNoticeOwed
  , ellieNoticeLookups
  , ellieNoticeLines
  , ellieNoticeQuestion
  , ellieNoticeOkLabel
  ) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Who gets the question. Made from the provider's own config
-- ('Viewer.Ellie.Config.ellieNoticeForConfig').
data EllieNotice = EllieNotice
  { enWay     :: !Text  -- ^ provider kind + host: one OK covers this way only
  , enCompany :: !Text  -- ^ who receives it, e.g. @OpenAI@
  , enAnswers :: !Text  -- ^ what answers, e.g. @ChatGPT (OpenAI)@
  , enPays    :: !Text  -- ^ whose plan or key pays, and whose terms apply
  , enTool    :: !Text  -- ^ what the company's own program sends along by itself, "" = there is none
  } deriving (Eq, Show)

-- | A question that waits for the OK, and the notice shown with it.
data EllieHeld = EllieHeld
  { ehQuestion :: !Text
  , ehNotice   :: !EllieNotice
  } deriving (Eq, Show)

-- | Raise it when Ellie starts to send something the notice did not name: everybody is
-- asked once more.
ellieNoticeVersion :: Int
ellieNoticeVersion = 3   -- 2: the region and parcel (place.here); 3: what OpenAI's own tool adds

-- | What an OK is stored as.
ellieNoticeKey :: EllieNotice -> Text
ellieNoticeKey notice = enWay notice <> " v" <> T.pack (show ellieNoticeVersion)

-- | The rule. @oks@ = the stored OKs, @installed@ = the installed provider's notice
-- (Nothing = the offline scripted provider, which sends nothing).
ellieNoticeOwed :: Set.Set Text -> Maybe EllieNotice -> Maybe EllieNotice
ellieNoticeOwed oks installed = case installed of
  Just notice | ellieNoticeKey notice `Set.notMember` oks -> Just notice
  _ -> Nothing

-- | Every look-up a provider may ask for, and the words for it. ellie-privacy-selftest
-- (NOTICE words) compares the names with the command registry, so a new look-up fails until
-- it is named here (then raise 'ellieNoticeVersion').
ellieNoticeLookups :: [([Text], Text)]
ellieNoticeLookups =
  [ (["nearby.avatars"], "people near you (up to 100) and where they stand")
  , (["inv.search", "inv.recent"], "your inventory")
  , (["outfit.list"], "outfits")
  , (["inv.worn"], "what you wear")
  , (["landmark.list", "region.population"], "landmarks and how busy they are")
  , (["place.here"], "the region and parcel you are in")
  , (["parcel.music"], "the music where you are")
  ]

-- | The notice, one paragraph per element.
ellieNoticeLines :: EllieNotice -> [Text]
ellieNoticeLines notice = filter (not . T.null)
  [ "Before your first question: my answers come from "
      <> enAnswers notice <> "."
  , "When you ask me something, OpenGirl sends this to " <> enCompany notice <> ":\n"
      <> "- what you type and our conversation\n"
      <> "- what I look up, only when your question needs it: " <> T.intercalate ", " (map snd ellieNoticeLookups)
  , "OpenGirl sends no avatar IDs, and people it knows go as \"avatar 1\", \"avatar 2\". It can "
      <> "miss a name: one it has never seen goes as you typed it."
  , enTool notice
  , enPays notice
  , "More: opengirlviewer.com/privacy.html"
  ]

-- | The waiting question as it stands above the notice. Her smallest window shows about 6 lines
-- of 35 letters, so a long question is cut here: the notice's first line stays in sight. The
-- whole question is in the chat once it is sent, and back in her box after "Not now".
ellieNoticeQuestion :: Text -> Text
ellieNoticeQuestion question
  | T.length line > 80 = T.stripEnd (T.take 77 line) <> "..."
  | otherwise = line
  where line = T.unwords (T.words question)

ellieNoticeOkLabel :: EllieNotice -> Text
ellieNoticeOkLabel notice = "OK, send it to " <> enCompany notice
