{-# LANGUAGE OverloadedStrings #-}

-- | The last step before a completion request leaves the viewer. 'sealOutbound' is the
-- only maker of an 'OutboundRequest', and a 'CompletionProvider' accepts nothing else, so
-- no query, command or provider added later can skip it.
--
-- Per part of the request:
--   * what the owner typed : a name the viewer knows leaves as its handle ("avatar N").
--   * earlier chat         : the same; words that read like a name nobody here knows
--                            leave as "someone".
--   * query rows           : a known name leaves as its handle; a row the filter cannot
--                            place is left out and counted. A result that is not a JSON
--                            array is left out whole.
--   * any UUID             : "[id]".
--
-- Not covered, by design: a name the owner types that the viewer has never seen. It
-- cannot be told from a place or an item, so it leaves as typed.
--
-- PIN_RENDER: the known names come from render-thread IORefs, so the caller seals AND
-- forces the result on hs-render before the worker gets it.
module Viewer.Ellie.Outbound
  ( KnownAvatar(..)
  , SealReport(..)
  , sealOutbound
  ) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isAlphaNum, isHexDigit, isUpper)
import Data.List (mapAccumL)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V

import Viewer.Ellie.Types

-- | One avatar the viewer knows, best known first (nearby, friends, IM partners, calling
-- cards, then every other name it has resolved).
data KnownAvatar = KnownAvatar
  { kaUuid  :: !Text
  , kaName  :: !Text
  , kaSelf  :: !Bool
  , kaClose :: !Bool   -- ^ the owner, or somebody nearby, a friend, an IM partner, a calling card
  } deriving (Eq, Show)

data SealReport = SealReport
  { srRowsLeftOut :: !Int               -- ^ rows left out of this request
  , srTypedNames  :: ![(Int, Text)]     -- ^ handle number -> the words the owner typed for it
  } deriving (Eq, Show)

data Mode = Typed | History | Row deriving (Eq)

-- | Names that may occur in this request, by lower-cased words.
data Table = Table
  { tPairs :: !(Map.Map (Text, Text) KnownAvatar)  -- ^ first + last (any short separator)
  , tWhole :: !(Map.Map Text KnownAvatar)          -- ^ one word that IS a username
  , tPart  :: !(Map.Map Text KnownAvatar)          -- ^ a first or last name on its own
  }

data Acc = Acc !AvatarHandles ![(Int, Text)]

-- | (is a word, text) pieces; T.concat (map snd (chunksOfText t)) == t.
chunksOfText :: Text -> [(Bool, Text)]
chunksOfText = map (\g -> (T.any isAlphaNum (T.take 1 g), g))
  . T.groupBy (\a b -> isAlphaNum a == isAlphaNum b)

lowerWords :: Text -> [Text]
lowerWords t = [ T.toLower w | (True, w) <- chunksOfText t ]

buildTable :: Set.Set Text -> [KnownAvatar] -> Table
buildTable tokens known = Table (firstWins pairs) (firstWins wholes) (firstWins parts)
  where
    firstWins :: Ord k => [(k, KnownAvatar)] -> Map.Map k KnownAvatar
    firstWins = Map.fromListWith (\_new old -> old)
    named = [ (ka, ws) | ka <- known, let ws = lowerWords (kaName ka)
                       , not (null ws), not (isUuidWords ws), any (`Set.member` tokens) (glued ws ++ ws) ]
    glued [a, b] | b /= "resident", T.length a + T.length b >= 8 = [a <> b]
    glued _ = []
    pairs = [ (p, ka) | (ka, ws) <- named, p@(a, b) <- zip ws (drop 1 ws)
                      , length ws == 2 || not (commonWord a && commonWord b) ]
    -- (whether a match counts: 'strong' in 'scrubText')
    wholes = [ (w, ka) | (ka, ws) <- named, w <- wholeWords ws ]
    wholeWords ws = case ws of
      [a] -> [a]
      [a, "resident"] -> [a]
      _ -> glued ws
    parts = [ (w, ka) | (ka, ws) <- named, length ws >= 2, w <- ws
                      , w /= "resident", T.length w >= 4, not (commonWord w) ]

isUuidWords :: [Text] -> Bool
isUuidWords ws = T.all isHexDigit (T.concat ws)
  && (map T.length ws == [8, 4, 4, 4, 12] || map T.length ws == [32])

-- | The rest of the pieces when they start with a UUID (dashed, or 32 hex digits).
afterUuid :: [(Bool, Text)] -> Maybe [(Bool, Text)]
afterUuid pieces = case pieces of
  (True, a) : rest | isUuidWords [a] -> Just rest
  (True, a) : (False, "-") : (True, b) : (False, "-") : (True, c) : (False, "-") : (True, d)
    : (False, "-") : (True, e) : rest | isUuidWords [a, b, c, d, e] -> Just rest
  _ -> Nothing

-- | Nothing = "cannot tell" ('Row' only: the row is left out).
--
-- A first + last name or a username always counts, except when it is made of everyday
-- words ("Black Cat"): then it counts in a name's place only ("from Raven", "Raven's", the
-- whole text). So does a first or last name alone, unless its owner is close ('kaClose'):
-- products are named Bella and Harper too.
scrubText :: Mode -> Table -> Acc -> Text -> Maybe (Acc, Text)
scrubText mode table acc0 text0 = fmap T.concat <$> go acc0 "" (chunksOfText text0)
  where
    oneWord = length (filter fst (chunksOfText text0)) == 1
    emit piece = fmap (fmap (piece :))
    go acc _ [] = Just (acc, [])
    go acc prev pieces@((isWord, a) : rest)
      | Just after <- afterUuid pieces = emit "[id]" (go acc "" after)
      | not isWord = emit a (go acc (afterGap prev a) rest)
      | Just (gap, b, rest2) <- nextWord rest
      , Just ka <- Map.lookup (la, T.toLower b) (tPairs table)
      , kaClose ka || not (commonWord la && commonWord (T.toLower b)) || inPlace rest2 =
          known acc ka (a <> gap <> b) rest2
      | Just ka <- Map.lookup la (tWhole table), not (commonWord la) || inPlace rest = known acc ka a rest
      | Just ka <- Map.lookup la (tPart table), kaClose ka || inPlace rest = case mode of
          Row | isCap a || inPlace rest -> Nothing
              | otherwise -> plain
          _ -> known acc ka a rest
      | mode /= Typed, Just (gap, b, rest2) <- nextWord rest
      , T.toLower b == "resident" || (prev /= "://" && dottedName gap a b rest2) || leadName gap a b || ownerName gap a b rest2 =
          unsure acc rest2
      | mode /= Typed, prev == "@" || (prev == "from" && isCap a), not (commonWord la) = unsure acc rest
      | otherwise = plain
      where
        la = T.toLower a
        plain = emit a (go acc (if prev == "://" then prev else la) rest)
        inPlace after = oneWord || prev == "@" || prev `elem` leadWords || possessive after
        leadName gap x y = gap == " "
          && (prev `elem` leadWords && nameWord x && nameWord y
              || mode == Row && prev == "from" && plainWord x && plainWord y)
    known (Acc handles typed) ka original rest =
      let (n, handles')
            | kaSelf ka = (0, setSelfHandle (kaUuid ka) (kaName ka) handles)
            | otherwise = avatarHandleFor (kaUuid ka) (kaName ka) handles
          typed' = if mode == Typed then (n, original) : typed else typed
      in emit (avatarHandleText n) (go (Acc handles' typed') "" rest)
    unsure acc rest
      | mode == Row = Nothing
      | otherwise = emit "someone" (go acc "" rest)
    -- a word right after a short separator ("First Last", "first.last", "first_last")
    nextWord ((False, gap) : (True, b) : rest) | T.length gap <= 3, not (T.any (== '\n') gap) = Just (gap, b, rest)
    nextWord _ = Nothing
    afterGap prev gap
      | "@" `T.isSuffixOf` gap = "@"
      | "://" `T.isSuffixOf` gap || (prev == "://" && gap == ".") = "://"   -- inside a web address's host
      | T.all (\c -> c == ' ' || c == ':') gap = prev
      | otherwise = ""
    dottedName gap x y rest = gap == "." && all plainWord [x, y] && T.toLower y `notElem` webEndings
      && not (startsWith "." rest || startsWith "/" rest)
    ownerName gap x y rest = gap == " " && nameWord x && nameWord y && possessive rest
    possessive ((False, gap) : (True, s) : _) = gap `elem` ["'", "\x2019"] && T.toLower s == "s"
    possessive _ = False
    startsWith mark ((False, gap) : _) = mark `T.isPrefixOf` gap
    startsWith _ _ = False
    plainWord w = T.length w >= 3 && T.all isAlpha w && not (commonWord (T.toLower w))
    nameWord w = isCap w && plainWord w
    isCap w = T.any isUpper (T.take 1 w)
    leadWords = [ "from", "by", "for", "to", "with", "owner", "creator", "manager", "host", "contact"
                , "im", "message", "msg" ] :: [Text]
    webEndings = ["com", "net", "org", "info", "txt", "lsl", "png", "jpg", "html"] :: [Text]

-- | Every string of a row. An argument object ({name, type, value}) carries viewer data in
-- "value" only; any other shape is scrubbed whole.
scrubValue :: Table -> Acc -> Value -> Maybe (Acc, Value)
scrubValue table = walk
  where
    walk acc value = case value of
      String s -> fmap String <$> scrubText Row table acc s
      Array xs -> fmap (Array . V.fromList) <$> walkAll acc (V.toList xs)
      Object o
        | Just inner <- argumentValue o -> fmap (\v -> Object (KM.insert "value" v o)) <$> walk acc inner
        | otherwise ->
            let (keys, values) = unzip (KM.toList o)
            in fmap (Object . KM.fromList . zip keys) <$> walkAll acc values
      _ -> Just (acc, value)
    walkAll acc [] = Just (acc, [])
    walkAll acc (v : vs) = do
      (acc1, v') <- walk acc v
      (acc2, vs') <- walkAll acc1 vs
      Just (acc2, v' : vs')

argumentValue :: KM.KeyMap Value -> Maybe Value
argumentValue o = case (KM.lookup "name" o, KM.lookup "type" o, KM.lookup "value" o) of
  (Just (String _), Just (String _), Just inner) | KM.size o == 3 -> Just inner
  _ -> Nothing

-- | A message on its way out: a query result as decoded rows, anything else as text.
data Part = PartText !Text | PartRows ![Value] | PartUnreadable

partOf :: CompletionMessage -> Part
partOf message = case completionMessageRole message of
  CompletionQueryResult -> case Aeson.eitherDecodeStrict' (TE.encodeUtf8 (completionMessageText message)) of
    Right (Array rows) -> PartRows (V.toList rows)
    _ -> PartUnreadable
  _ -> PartText (completionMessageText message)

partTokens :: Part -> [Text]
partTokens part = case part of
  PartText t -> lowerWords t
  PartRows rows -> concatMap valueTokens rows
  PartUnreadable -> []
  where
    valueTokens value = case value of
      String s -> lowerWords s
      Array xs -> concatMap valueTokens (V.toList xs)
      Object o -> maybe (concatMap valueTokens (KM.elems o)) valueTokens (argumentValue o)
      _ -> []

-- | The one maker of an 'OutboundRequest'.
sealOutbound :: AvatarHandles -> [KnownAvatar] -> CompletionRequest
             -> (AvatarHandles, SealReport, OutboundRequest)
sealOutbound handles0 known request =
  (handles2, SealReport (sum lefts) typed, unsafeSealOutbound sealed)
  where
    parts = map partOf (completionHistory request)
    tokens = Set.fromList (lowerWords (completionOwnerText request) ++ concatMap partTokens parts)
    table = buildTable tokens known
    (acc1, sent) = mapAccumL one (Acc handles0 []) (zip (completionHistory request) parts)
    (lefts, history) = unzip sent
    -- last, so its words win in 'srTypedNames'
    (Acc handles2 typed, ownerText) = scrubOr Typed acc1 (completionOwnerText request)
    sealed = request { completionOwnerText = ownerText, completionHistory = history }
    scrubOr mode acc t = maybe (acc, "") id (scrubText mode table acc t)
    one acc (message, part) = case part of
      PartText t ->
        let mode = if completionMessageRole message == CompletionOwner then Typed else History
            (acc', t') = scrubOr mode acc t
        in (acc', (0 :: Int, message { completionMessageText = t' }))
      PartUnreadable -> (acc, (1, message { completionMessageText = rowsText [leftOutRow 1] }))
      PartRows rows ->
        let (acc', verdicts) = mapAccumL row acc rows
            kept = concat verdicts
            left = length rows - length kept
        in (acc', (left, message { completionMessageText =
             rowsText (kept ++ [ leftOutRow left | left > 0 ]) }))
    row acc value = case scrubValue table acc value of
      Just (acc', value') -> (acc', [value'])
      Nothing -> (acc, [])
    rowsText = TE.decodeUtf8 . BL.toStrict . Aeson.encode
    leftOutRow n = Aeson.toJSON
      [ Aeson.object [ "name" Aeson..= ("left_out_for_privacy" :: Text), "type" Aeson..= ("int" :: Text)
                     , "value" Aeson..= (n :: Int) ] ]

-- | Everyday and shopping words that are also somebody's name: never read as a name on
-- their own (a first + last name still is).
commonWord :: Text -> Bool
commonWord w = w `Set.member` commonWords

commonWords :: Set.Set Text
commonWords = Set.fromList $ concatMap T.words
  [ "the and you your our are was not all any new old one two three ball big small tall short long good best"
  , "item note folder"   -- the viewer's own words for a row's kind
  , "home house club beach island isle land region parcel place store shop mall market city town park garden"
  , "forest lake river ocean mountain valley harbor castle tower bar cafe lounge theater theatre gallery"
  , "landmark sandbox hub world life second linden avatar resident friend friends group owner creator"
  , "red blue black white green pink purple yellow orange brown grey gray gold golden silver bronze copper"
  , "scarlet crimson violet lavender lilac rose ruby amber jade pearl ivory ebony teal cyan coral sapphire"
  , "emerald crystal diamond opal onyx raven dark light bright shadow storm rain snow frost winter spring"
  , "summer autumn sunny sky star stars moon sun dawn night day morning evening midnight sunset sunrise"
  , "angel devil demon fairy witch vampire wolf fox cat dog bunny tiger lion dragon phoenix unicorn horse bird"
  , "love heart sweet honey candy sugar cherry berry apple peach lemon mint ginger pepper coffee chocolate"
  , "dress dresses skirt shirt blouse jeans pants shorts jacket coat hoodie sweater suit tuxedo gown lingerie"
  , "bra panties bikini swimsuit shoes boots heels sandals sneakers socks stockings gloves hat cap scarf belt"
  , "bag purse glasses mask necklace earrings ring bracelet watch jewelry tattoo makeup lipstick eyeliner"
  , "eyeshadow skin shape hair hairbase eyes eyelashes nails ears tail wings horns head body hands feet"
  , "mesh bento bom applier alpha system layer texture demo fatpack pack box boxed gift gifts free hunt vip"
  , "classic modern vintage gothic goth punk casual formal party wedding bridal school office sport gym dance"
  , "animation animations pose poses gesture gestures hud huds script scripts notecard object objects folder"
  , "women woman men man girl girls boy boys male female unisex adult kids baby mom mother dad father sister"
  , "brother king queen prince princess lady lord sir miss mister valentine valentines christmas xmas santa"
  , "halloween easter thanksgiving year years birthday happy merry holiday holidays saint patrick black friday"
  , "maitreya lara larax legacy reborn kupra belleza freya isis venus hourglass slink signature gianni geralt"
  , "jake lelutka genus catwa omega logo akeruka evo evox petite perky ebody tmp aesthetic inithium kalhene"
  , "fitted fitmesh rigged unrigged copy mod trans transfer update updated version left right front back top"
  , "bottom upper lower full half set sets style styles outfit outfits color colors colour colours size sizes"
  , "small medium large extra read please open wear here there everyone someone anyone nobody unknown loading"
  , "waiting from with for sale special edition limited exclusive event events fair weekend sales designs"
  , "design creations fashion couture original originals product products collection official live music radio"
  , "chair table sofa couch bed lamp rug plant tree flower flowers grass rock wall door window floor kitchen"
  , "gate gates fence bridge road street bath bedroom living room car bike boat plane sword gun shield armor magic mystic royal secret wild"
  , "faith hope grace joy destiny harmony melody serenity crystal autumn april may june august chance chase"
  , "real evil boutique truth steel iron metal lucky charm charms tiffany velvet silk leather lace denim cotton"
  , "collabor88 fameshed uber equal10 epoque belle blueberry cosmic"
  , "take bring visit find show search where what who when why how tell help give make want need near nearby"
  ]
