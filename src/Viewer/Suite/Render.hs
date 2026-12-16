{-# LANGUAGE OverloadedStrings #-}

-- | [SUITE] The OpenSuite window's frame (MENU_SPEC_r1 rules 1-21), pure: 'SuiteState' -> ['UICmd'].
--
-- Shape (the r16 pictures): a fixed top bar (title + theme mark, the theme names, the newcomer button in the
-- centre, Refresh on the right); under it a body that scrolls when the work area is too small (rule 18) and
-- is centred in the reserved rect (rule 10): the left column (persona frame + caption, the big button(s),
-- their switch cards) and the right column (the honest line, the hero cards, the tile columns); then the
-- reserved strip with its one dim line. Every word comes from the menu file except four of the spec's own
-- (the strip line, "Refresh", "running...", "Show folder") and the switch chip ("ON" / "OFF").
--
-- Colours, depth and the theme's drawings are the engine's (the @KitSuite*@ ops in "Viewer.UITypes" draw
-- with the live theme from engine/ui_pick_theme.h): this module places things and picks roles, it never
-- carries a colour.
--
-- PIN class: FREE (POD in, [UICmd] out). The submit, in Viewer.Suite.Run, is PIN_RENDER.
module Viewer.Suite.Render
  ( SuiteState (..), RunStatus (..)
  , SuiteHit (..), hitId, hitFromId
  , Rect (..), ColumnItem (..), SuiteLayout (..), suiteLayout
  , renderSuite
  , suiteWindowTitle, stripLine, pickerIndex, newcomerLive
  , fieldSep, boldMark, captionMarked
  ) where

import Data.Char (isAlphaNum)
import Data.List (findIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)

import qualified Viewer.Suite.Menu as SM
import Viewer.UITypes (KitOp (..), UICmd (..))

------------------------------------------------------------------------------------------------------------
-- State

-- | One frame's inputs. Run owns every field; nothing here is retained between frames.
data SuiteState = SuiteState
  { ssMenu         :: !SM.SuiteMenu
  , ssGates        :: !SM.Gates
  , ssSettings     :: !SM.Settings
  , ssClientW      :: !Float
  , ssClientH      :: !Float
  , ssReserve      :: !Float                      -- rule 10: the bottom strip, px ('SM.reserveBottomPx')
  , ssDpi          :: !Float                      -- 1 = 96 dpi
  , ssPersonaTex   :: !Word64                     -- this theme's persona picture; 0 = none (frame only)
  , ssRuns         :: !(Map.Map Text RunStatus)   -- by row id (rules 8, 9)
  , ssTicks        :: !(Map.Map Text [Bool])      -- rule 7 option boxes by row id
  , ssPressed      :: !(Maybe Text)               -- rule 17a: this row is drawn pressed (press_ms)
  , ssClaudeOpen   :: !Bool                       -- rule 21 Q6: a Suite-opened Claude Code window is running
  , ssToast        :: !(Maybe Text)               -- rule 17b (Run times it)
  , ssNotice       :: !(Maybe Text)               -- one line under the honest line (a refusal, a failed Refresh)
  }

data RunStatus
  = RunRunning                   -- rule 8
  | RunDone !Int !(Maybe Text)   -- rule 9: exit code, first line of the newest summary file
  | RunRefused !Text             -- rule 5 / 6 refusal or a start failure, in words
  deriving (Eq, Show)

------------------------------------------------------------------------------------------------------------
-- Click ids

-- | Everything a click can mean. Ids are positional over the menu (data order), so they are stable for one
-- menu file and need no table.
data SuiteHit
  = HitRow !Text            -- a row's button / tile / big button / second card button
  | HitOption !Text !Int    -- rule 7: option box k of that row (a CheckboxToggled event)
  | HitToggle !Text         -- rule 15: the switch of that toggle id
  | HitTheme !Text          -- rule 16: that option id
  | HitStartHere            -- rule 17
  | HitShowFolder !Text     -- rule 9: that row's output folder
  | HitRefresh              -- rule 4
  deriving (Eq, Show)

hitBase :: Word32
hitBase = 0x53550000
{-# INLINE hitBase #-}

hitKind :: Word32 -> Word32
hitKind k = hitBase + k * 0x1000
{-# INLINE hitKind #-}

menuToggles :: SM.SuiteMenu -> [SM.Toggle]
menuToggles m = concatMap SM.secToggles (SM.smSections m)
{-# INLINE menuToggles #-}

themeOptions :: SM.SuiteMenu -> [SM.ThemeOption]
themeOptions m = maybe [] SM.tpOptions (SM.smThemePicker m)
{-# INLINE themeOptions #-}

rowIndex :: SM.SuiteMenu -> Text -> Maybe Int
rowIndex m i = findIndex ((== i) . SM.rowId) (SM.menuRows m)
{-# INLINE rowIndex #-}

-- | The id a hit is drawn with; 'Nothing' for a name the menu does not have.
hitId :: SM.SuiteMenu -> SuiteHit -> Maybe Word32
hitId m h = case h of
  HitRow r -> at 1 <$> rowIndex m r
  HitOption r k | k >= 0 && k < 16 -> (\i -> at 2 (i * 16 + k)) <$> rowIndex m r
                | otherwise -> Nothing
  HitToggle t -> at 3 <$> findIndex ((== t) . SM.tgId) (menuToggles m)
  HitTheme o -> at 4 <$> findIndex ((== o) . SM.toId) (themeOptions m)
  HitStartHere -> Just (hitKind 5)
  HitShowFolder r -> at 6 <$> rowIndex m r
  HitRefresh -> Just (hitKind 7)
  where at k i = hitKind k + fromIntegral i
{-# INLINE hitId #-}

-- | The inverse of 'hitId' (an id from another window = 'Nothing').
hitFromId :: SM.SuiteMenu -> Word32 -> Maybe SuiteHit
hitFromId m w
  | w < hitBase = Nothing
  | otherwise = case (w - hitBase) `divMod` 0x1000 of
      (1, i) -> HitRow . SM.rowId <$> nth (SM.menuRows m) i
      (2, i) -> let (r, k) = i `divMod` 16 in (\row -> HitOption (SM.rowId row) (fromIntegral k)) <$> nth (SM.menuRows m) r
      (3, i) -> HitToggle . SM.tgId <$> nth (menuToggles m) i
      (4, i) -> HitTheme . SM.toId <$> nth (themeOptions m) i
      (5, 0) -> Just HitStartHere
      (6, i) -> HitShowFolder . SM.rowId <$> nth (SM.menuRows m) i
      (7, 0) -> Just HitRefresh
      _ -> Nothing
  where
    nth xs i = case drop (fromIntegral i) xs of
      (x : _) -> Just x
      [] -> Nothing
{-# INLINE hitFromId #-}

------------------------------------------------------------------------------------------------------------
-- Layout

data Rect = Rect { rX :: !Float, rY :: !Float, rW :: !Float, rH :: !Float } deriving (Eq, Show)

-- | A thing in one of the tile columns (rule 14: the small groups in columns under the cards).
data ColumnItem
  = ColHeader !Text !Rect       -- the section title
  | ColToggle !Text !Rect       -- a switch card of a section that is not under_art (toggle id)
  | ColTile !Text !Rect         -- a row drawn as a tile (row id)
  deriving (Eq, Show)

-- | Where everything goes. Body rects are in the body's scrolling coordinates (0 = the top of the body).
data SuiteLayout = SuiteLayout
  { slScale      :: !Float
  , slW          :: !Float         -- client width
  , slH          :: !Float         -- client height
  , slTopH       :: !Float         -- the fixed top bar
  , slStripY     :: !Float         -- top of the reserved strip (rule 10)
  , slBodyH      :: !Float         -- visible body height (top bar to strip)
  , slStacked    :: !Bool          -- narrow: the left column sits above the right one
  , slPersona    :: !Rect
  , slCaptionY   :: !Float
  , slCaption    :: !Bool          -- the caption is drawn (whole) or dropped whole when the body is short (B6)
  , slBigs      :: ![(Text, Rect)]   -- under_art rows (rule 2b), shown ones
  , slLeftSwitch :: ![(Text, Rect)]   -- under_art toggles (rule 15: directly below the big button)
  , slHonest     :: !Rect
  , slCards      :: ![(Text, Rect)]   -- hero rows (rule 21 Q2), shown ones
  , slColumns    :: ![ColumnItem]
  , slContentH   :: !Float         -- the body's scroll extent
  } deriving (Eq, Show)

-- | Design units are the r16 picture at 1920 x 1080 with the default strip (756 px above it).
designW, designAbove :: Float
designW = 1920
designAbove = 756

-- | Rough text widths, only to size boxes (the engine measures for real when it draws).
estLines :: Float -> Float -> Text -> Int
estLines charW width t
  | T.null t = 0
  | otherwise = max 1 (ceiling (fromIntegral (T.length t) * charW / max 1 width))

suiteLayout :: SuiteState -> SuiteLayout
suiteLayout st =
  let w = max 320 (ssClientW st)
      h = max 240 (ssClientH st)
      stripY = max 160 (h - max 0 (ssReserve st))
      dpi = max 1 (ssDpi st)
      s = dpi * max 0.85 (min 1.6 (min (w / dpi / designW) (stripY / dpi / designAbove)))
      topH = 64 * s
      bodyH = stripY - topH
      first = layoutBody st s w bodyH 0
      -- Rule 18: when the body scrolls, keep the content clear of the scrollbar.
      l | bodyContent first > bodyH = layoutBody st s w bodyH (16 * s)
        | otherwise = first
  in l { slW = w, slH = h, slTopH = topH, slStripY = stripY, slBodyH = bodyH }
{-# INLINE suiteLayout #-}

bodyContent :: SuiteLayout -> Float
bodyContent = slContentH

layoutBody :: SuiteState -> Float -> Float -> Float -> Float -> SuiteLayout
layoutBody st s w bodyH scrollbar =
  let m = ssMenu st
      dg = SM.smDefaultGreyed m
      gates = ssGates st
      view r = SM.rowView dg gates r
      avail = w - scrollbar
      margin = 36 * s
      leftW = 372 * s
      gap = 28 * s
      gapS = 14 * s
      contentW = min avail (designW * s)
      x0 = (avail - contentW) / 2
      rightW2 = contentW - 2 * margin - leftW - gap
      stacked = rightW2 < 560 * s
      leftX | stacked = (avail - leftW) / 2
            | otherwise = x0 + margin
      rightX | stacked = x0 + margin
             | otherwise = leftX + leftW + gap
      rightW | stacked = contentW - 2 * margin
             | otherwise = rightW2
      top = 22 * s

      -- Left column: persona frame (always), caption (only with a persona), big buttons, their switches.
      -- Rule 18 + Envy's leg-5 rulings: the persona shrinks to fit the body. First choice: persona + caption +
      -- bigs + switches all fit; then the switches may scroll but the caption stays; then the caption is
      -- dropped WHOLE (never cut, B6) and the persona goes down to its floor. The big buttons stay above
      -- the fold at any window height >= 720.
      captionLines = maybe 0 (length . SM.psCaptionLines) (SM.smPersona m)
      underArt = [ sec | sec <- SM.smSections m, SM.secUnderArt sec ]
      bigRows = [ r | sec <- underArt, r <- SM.secRows sec, SM.rowShown (view r) ]
      bigH = 148 * s
      switchH = 82 * s
      leftToggles = concatMap SM.secToggles underArt
      nBig = length bigRows
      bigsH = if nBig == 0 then 0 else fromIntegral nBig * (bigH + gapS) - gapS
      switchesH = fromIntegral (length leftToggles) * (switchH + gapS)
      capBlock = if captionLines > 0 then 12 * s + fromIntegral captionLines * 19 * s else 0
      pMax = 336 * s
      room extra pad = bodyH - top - 18 * s - bigsH - extra - pad
      fitsAt = [ (min pMax p, cap)
               | (extra, cap, pad, pMin) <- [ (capBlock + switchesH, True, 22 * s, 200 * s)
                                            , (capBlock, True, 22 * s, 200 * s)
                                            , (0, False, 22 * s, 64 * s)
                                            , (0, False, 8 * s, 64 * s) ]
               , let p = room extra pad, p >= pMin ]
      (pSize, capFits) = firstOr (64 * s, False) fitsAt
      captionShown = capFits && captionLines > 0
      personaR = Rect (leftX + (leftW - pSize) / 2) top pSize pSize
      captionY = top + pSize + 12 * s
      bigTop = top + pSize + (if captionShown then capBlock else 0) + 18 * s
      bigs = [ (SM.rowId r, Rect leftX (bigTop + fromIntegral i * (bigH + gapS)) leftW bigH)
             | (i, r) <- zip [0 :: Int ..] bigRows ]
      afterBigs = bigTop + fromIntegral (length bigs) * (bigH + gapS)
      switches = [ (SM.tgId t, Rect leftX (afterBigs + fromIntegral i * (switchH + gapS)) leftW switchH)
                 | (i, t) <- zip [0 :: Int ..] leftToggles ]
      -- no gap under the last thing in the column
      leftBottom = afterBigs + fromIntegral (length switches) * (switchH + gapS) - (if null bigs && null switches then 0 else gapS)

      -- Right column: honest line, hero cards, tile columns.
      rightTop | stacked = leftBottom + 14 * s
               | otherwise = top
      honestText = SM.smHonestLine m
      honestInner = rightW - 44 * s
      noticeLines = maybe 0 (estLines (7.2 * s) honestInner) (ssNotice st)
      honestLines = estLines (7.2 * s) honestInner honestText + noticeLines
      honestH = max (40 * s) (22 * s + fromIntegral honestLines * 19 * s)
      honest = Rect rightX rightTop rightW honestH

      heroRows = [ r | i <- SM.smHero m, Just r <- [SM.findRow m i], SM.rowShown (view r) ]
      nCards = length heroRows
      cardColsFor c = (rightW - fromIntegral (c - 1) * gapS) / fromIntegral c
      cardCols = firstOr 1 [ c | c <- [nCards, 2, 1], c >= 1, c <= max 1 nCards, cardColsFor c >= 230 * s ]
      cardW = cardColsFor cardCols
      cardTop = rightTop + honestH + gapS
      cardH = maximum (200 * s : [ cardHeight st s cardW r | r <- heroRows ])
      cards = [ (SM.rowId r, Rect (rightX + fromIntegral c * (cardW + gapS)) (cardTop + fromIntegral rr * (cardH + gapS)) cardW cardH)
              | (i, r) <- zip [0 :: Int ..] heroRows, let (rr, c) = i `divMod` cardCols ]
      cardRowsN = if nCards == 0 then 0 else (nCards + cardCols - 1) `div` cardCols
      cardsBottom = cardTop + fromIntegral cardRowsN * (cardH + gapS)

      -- Tile columns: each section with tiles (or its own switches) is one group; groups go to the shortest
      -- column, in data order (r17: Capture and replay | Test and measure | Your repo).
      groups = [ (sec, tgs, tiles)
               | sec <- SM.smSections m, not (SM.secUnderArt sec)
               , let tgs = SM.secToggles sec
               , let tiles = [ r | r <- SM.secRows sec, SM.rowPlacement m sec r == SM.PlaceTile, SM.rowShown (view r) ]
               , not (null tgs && null tiles) ]
      nGroups = length groups
      colWFor c = (rightW - fromIntegral (c - 1) * gapS) / fromIntegral c
      tileCols = firstOr 1 [ c | c <- [min 3 (max 1 nGroups), 2, 1], c >= 1, colWFor c >= 300 * s ]
      colW = colWFor tileCols
      colTop = cardsBottom + 4 * s
      headerH = 26 * s
      tileH = 46 * s
      tileGap = 8 * s
      place (ys, acc) (sec, tgs, tiles) =
        let c = snd (minimum (zip ys [0 :: Int ..]))
            x = rightX + fromIntegral c * (colW + gapS)
            y0 = ys !! c
            hdr = ColHeader (SM.secTitle sec) (Rect x y0 colW headerH)
            ySw = y0 + headerH
            sws = [ ColToggle (SM.tgId t) (Rect x (ySw + fromIntegral i * (switchH + tileGap)) colW switchH)
                  | (i, t) <- zip [0 :: Int ..] tgs ]
            yT = ySw + fromIntegral (length tgs) * (switchH + tileGap)
            tls = [ ColTile (SM.rowId r) (Rect x (yT + fromIntegral i * (tileH + tileGap)) colW tileH)
                  | (i, r) <- zip [0 :: Int ..] tiles ]
            yEnd = yT + fromIntegral (length tiles) * (tileH + tileGap) + 10 * s
        in (take c ys ++ [yEnd] ++ drop (c + 1) ys, acc ++ [hdr] ++ sws ++ tls)
      (colEnds, items) = foldl' place (replicate tileCols colTop, []) groups
      rightBottom = maximum (cardsBottom : colEnds)
      contentH = max leftBottom rightBottom + 22 * s
      -- Rule 10: re-centred in the reserved rect when there is room to spare.
      dy = max 0 ((bodyH - contentH) / 2)
      sh (Rect x y rw rh) = Rect x (y + dy) rw rh
      shItem it = case it of
        ColHeader t r -> ColHeader t (sh r)
        ColToggle t r -> ColToggle t (sh r)
        ColTile t r -> ColTile t (sh r)
  in SuiteLayout
       { slScale = s, slW = w, slH = 0, slTopH = 0, slStripY = 0, slBodyH = bodyH
       , slStacked = stacked
       , slPersona = sh personaR
       , slCaptionY = captionY + dy
       , slCaption = captionShown
       , slBigs = [ (i, sh r) | (i, r) <- bigs ]
       , slLeftSwitch = [ (i, sh r) | (i, r) <- switches ]
       , slHonest = sh honest
       , slCards = [ (i, sh r) | (i, r) <- cards ]
       , slColumns = map shItem items
       , slContentH = max contentH bodyH
       }

-- | A hero card's height for its words at this width (the tallest card sets the row).
cardHeight :: SuiteState -> Float -> Float -> SM.Row -> Float
cardHeight st s cw r =
  let pad = 16 * s
      inner = cw - 2 * pad
      v = SM.rowView (SM.smDefaultGreyed (ssMenu st)) (ssGates st) r
      titleL = estLines (9.6 * s) inner (SM.rvLabel v)
      lineL = estLines (6.6 * s) inner (SM.rvLine v)
      statusL = length (cardStatusLines st (SM.rowId r))
  in pad + 42 * s + 12 * s + fromIntegral titleL * 26 * s + 4 * s + fromIntegral lineL * 18 * s
       + fromIntegral statusL * 18 * s + 10 * s + 34 * s + pad

------------------------------------------------------------------------------------------------------------
-- Frame

suiteWindowTitle :: Text
suiteWindowTitle = "##babysuite"
{-# INLINE suiteWindowTitle #-}

-- | Rule 10's one dim line in the reserved strip (the spec's words).
stripLine :: Text
stripLine = "Claude Code opens here"
{-# INLINE stripLine #-}

-- | Fields of one Kit op's text.
fieldSep :: Char
fieldSep = '\x1f'
{-# INLINE fieldSep #-}

-- | Bold on / off inside a caption line.
boldMark :: Char
boldMark = '\x1e'
{-# INLINE boldMark #-}

fields :: [Text] -> Text
fields = T.intercalate (T.singleton fieldSep) . map (T.filter (\c -> c /= fieldSep && c /= boldMark))

-- | Rule 16: the selected option's index (unknown / no picker = 0, the pastel default).
pickerIndex :: SM.SuiteMenu -> SM.Settings -> Int
pickerIndex m settings = case SM.smThemePicker m of
  Nothing -> 0
  Just tp -> fromMaybe 0 (findIndex ((== SM.settingsTheme (Just tp) settings) . SM.toId) (SM.tpOptions tp))
{-# INLINE pickerIndex #-}

-- | Rule 17: the newcomer button does something = (b) a Claude Code window to focus, or (a) its row is live.
newcomerLive :: SuiteState -> SM.StartHere -> Bool
newcomerLive st sh = ssClaudeOpen st || isJust (SM.startHereAction (ssMenu st) (ssGates st) sh)
{-# INLINE newcomerLive #-}

-- | Rule 21 Q1: every word listed in @caption_bold@ is wrapped in 'boldMark' (whole words, punctuation kept
-- outside the mark).
captionMarked :: [Text] -> Text -> Text
captionMarked bold line = T.intercalate " " (map mark (T.splitOn " " line))
  where
    mark tok =
      let (lead, rest) = T.span (not . isAlphaNum) tok
          (core, trailing) = T.span (\c -> isAlphaNum c || c == '\'' || c == '-') rest
      in if not (T.null core) && core `elem` bold && T.all (not . isAlphaNum) trailing
           then lead <> T.singleton boldMark <> core <> T.singleton boldMark <> trailing
           else tok
{-# INLINE captionMarked #-}

-- Button kinds and flags (the KitSuiteButton / KitSuiteTile contract in Viewer.UITypes).
kSmall, kBig, kNewcomer, kQuiet, kLink, fGreyed, fPressed, fCentred, fMono, fLiveIcon :: Float
kSmall = 0
kBig = 1
kNewcomer = 2
kQuiet = 3
kLink = 4
fGreyed = 16
fPressed = 32
fCentred = 64
fMono = 128
fLiveIcon = 256

inkBody, inkMuted, inkTitle, inkCaps, inkDim, inkAccent :: Float
inkBody = 0
inkMuted = 1
inkTitle = 2
inkCaps = 3
inkDim = 4
inkAccent = 5

kit :: KitOp -> Word32 -> Text -> Float -> Float -> Float -> UICmd
kit = Kit

inked :: Float -> Float -> Bool -> [UICmd] -> [UICmd]
inked role px semibold items =
  [PushFont px semibold, kit KitSuiteInk 0 "" role 0 0] ++ items ++ [kit KitSuiteInkPop 0 "" 0 0 0, PopFont]

renderSuite :: SuiteState -> [UICmd]
renderSuite st =
  let l = suiteLayout st
      s = slScale l
      w = slW l
  in [ SetWindowPosAlways 0 0
     , SetWindowSizeAlways w (slH l)
     , BeginWindow "##babysuite"   -- = suiteWindowTitle; literal for the gate's named window exemption
     , kit KitSuiteBegin 0 "" s 0 0
     ]
     ++ topBar st l
     ++ [ SetCursorPos 0 (slTopH l)
        , BeginChild "##babysuite-body" w (slBodyH l) False ]
     ++ body st l
     ++ [ SetCursorPos 0 (slContentH l), Spacer 0, kit KitSuiteMore 0 "" 0 0 0, EndChild ]
     ++ [ SetCursorPos (36 * s) (slStripY l + 14 * s) ]
     ++ inked inkDim (13 * s) False [UIText stripLine]
     ++ maybe [] (\t -> [kit KitSuiteToast 0 (T.take 120 t) (w / 2) (slTopH l + 12 * s) 0]) (ssToast st)
     ++ [ kit KitSuiteEnd 0 "" 0 0 0, EndWindow ]
{-# INLINE renderSuite #-}

topBar :: SuiteState -> SuiteLayout -> [UICmd]
topBar st l =
  let m = ssMenu st
      s = slScale l
      w = slW l
      topH = slTopH l
      margin = 36 * s
      hid h = fromMaybe 0 (hitId m h)
      picker = case SM.smThemePicker m of
        Nothing -> []
        Just tp ->
          [ SameLine
          , kit KitSuiteThemePicker (hid (HitTheme (maybe "" SM.toId (headMay (SM.tpOptions tp)))))
              (fields (map SM.toLabel (SM.tpOptions tp))) (fromIntegral (pickerIndex m (ssSettings st))) 0 0 ]
      newcomer = case SM.smStartHere m of
        Nothing -> []
        Just sh ->
          let live = newcomerLive st sh
          in [ SetCursorPos (w / 2) ((topH - 40 * s) / 2)
             , kit KitSuiteButton (hid HitStartHere) (SM.shLabel sh) 0 (40 * s)
                 (kNewcomer + fCentred + (if live then 0 else fGreyed)) ]
  in [ SetCursorPos 0 0, kit KitSuitePlate 0 "" w topH 2
     , SetCursorPos margin ((topH - 34 * s) / 2) ]
     ++ suiteName (28 * s) (SM.smTitle m)
     ++ [ SameLine, kit KitSuiteMark 0 "" (18 * s) 0 0 ]
     ++ picker
     ++ newcomer
     ++ [ SetCursorPos (w - margin - 110 * s) ((topH - 32 * s) / 2)
        , kit KitSuiteButton (hid HitRefresh) "Refresh" (110 * s) (32 * s) kQuiet ]

-- | The Suite's name in the top bar, two-tone like the OpenSuite mockup (Yeuph 12-14, "OpenSuite"): the part
-- before a trailing "Suite" in the theme's text ink, "Suite" in its title colour (the Caption op's bold run;
-- width 0 = the text's own width, left-aligned). A name without that suffix draws whole in the title colour.
suiteName :: Float -> Text -> [UICmd]
suiteName px t = case T.stripSuffix "Suite" t of
  Just pre | not (T.null (T.strip pre)) ->
    inked inkBody px True [kit KitSuiteCaption 0 (pre <> T.singleton boldMark <> "Suite") 0 0 0]
  _ -> inked inkTitle px True [UIText t]
{-# INLINE suiteName #-}

firstOr :: a -> [a] -> a
firstOr d xs = maybe d id (headMay xs)

headMay :: [a] -> Maybe a
headMay (x : _) = Just x
headMay [] = Nothing

body :: SuiteState -> SuiteLayout -> [UICmd]
body st l =
  persona st l
  ++ concatMap (bigButton st l) (slBigs l)
  ++ concatMap (switchCard st l) (slLeftSwitch l)
  ++ honestBar st l
  ++ concatMap (card st l) (slCards l)
  ++ concatMap (columnItem st l) (slColumns l)

persona :: SuiteState -> SuiteLayout -> [UICmd]
persona st l =
  let s = slScale l
      Rect px py pw _ = slPersona l
      tex = ssPersonaTex st
      leftW = 372 * s
      leftX = px - (leftW - pw) / 2
  in [ SetCursorPos px py
     , kit KitSuitePersona 0 (if tex == 0 then "" else T.pack (show tex)) pw 0 0 ]
     ++ case SM.smPersona (ssMenu st) of
          Nothing -> []
          Just _ | not (slCaption l) -> []
          Just p -> concat
            [ [ SetCursorPos leftX (slCaptionY l + fromIntegral i * 19 * s) ]
              ++ inked inkMuted (13.5 * s) False
                   [kit KitSuiteCaption 0 (captionMarked (SM.psCaptionBold p) ln) leftW 0 0]
            | (i, ln) <- zip [0 :: Int ..] (SM.psCaptionLines p) ]

rowViewOf :: SuiteState -> Text -> Maybe SM.RowView
rowViewOf st i = SM.rowView (SM.smDefaultGreyed (ssMenu st)) (ssGates st) <$> SM.findRow (ssMenu st) i

-- | A row's button can be pressed now: live and not running (rules 3, 8).
pressable :: SuiteState -> SM.RowView -> Bool
pressable st v = SM.rvLive v && Map.lookup (SM.rowId (SM.rvRow v)) (ssRuns st) /= Just RunRunning

statusText :: SM.Row -> RunStatus -> Text
statusText r rs = case rs of
  RunRunning -> "running..."
  RunDone code summary -> SM.exitMeaning r code <> maybe "" (\t -> " \x00b7 " <> t) summary
  RunRefused t -> t

-- | Status lines a card shows: its own row, then each second button's row (prefixed with its button word).
cardStatusLines :: SuiteState -> Text -> [(SM.Row, Text)]
cardStatusLines st rid =
  [ (r, prefix <> statusText r rs)
  | (r, prefix) <- own ++ seconds
  , Just rs <- [Map.lookup (SM.rowId r) (ssRuns st)] ]
  where
    m = ssMenu st
    own = [ (r, "") | Just r <- [SM.findRow m rid] ]
    seconds = [ (r, fromMaybe (SM.rowLabel r) (SM.rowButton r) <> ": ") | r <- SM.cardSecondRows m rid ]

buttonWord :: SM.Row -> Text
buttonWord r = fromMaybe "Start" (SM.rowButton r)

bigButton :: SuiteState -> SuiteLayout -> (Text, Rect) -> [UICmd]
bigButton st _ (rid, Rect x y bw bh) = case rowViewOf st rid of
  Nothing -> []
  Just v ->
    let m = ssMenu st
        r = SM.rvRow v
        notes = [ n | t <- menuToggles m, SM.tgRow t == Just rid, SM.settingsToggle (ssSettings st) t
                    , Just n <- [SM.tgRowNoteOn t] ]
        status = statusText r <$> Map.lookup rid (ssRuns st)
        note = fromMaybe (T.intercalate " \x00b7 " notes) status
        live = pressable st v
        flags = kBig + (if live then 0 else fGreyed) + (if ssPressed st == Just rid then fPressed else 0)
    in [ SetCursorPos x y
       , kit KitSuiteButton (fromMaybe 0 (hitId m (HitRow rid))) (fields [SM.rvLabel v, SM.rvLine v, note]) bw bh flags ]

switchCard :: SuiteState -> SuiteLayout -> (Text, Rect) -> [UICmd]
switchCard st _ (tid, Rect x y sw sh) =
  case [ t | t <- menuToggles (ssMenu st), SM.tgId t == tid ] of
    (t : _) ->
      let on = SM.settingsToggle (ssSettings st) t
      in [ SetCursorPos x y
         , kit KitSuiteSwitch (fromMaybe 0 (hitId (ssMenu st) (HitToggle tid)))
             (fields [SM.tgLabel t, SM.tgLine t, if on then "ON" else "OFF"]) sw sh (if on then 1 else 0) ]
    [] -> []

honestBar :: SuiteState -> SuiteLayout -> [UICmd]
honestBar st l =
  let s = slScale l
      Rect x y hw hh = slHonest l
      padX = 22 * s
  in [ SetCursorPos x y, kit KitSuitePlate 0 "" hw hh 1
     , SetCursorPos (x + padX) (y + 10 * s)
     , BeginChild "##babysuite-honest" (hw - 2 * padX) (hh - 14 * s) False ]
     ++ inked inkBody (14 * s) False [UIText (SM.smHonestLine (ssMenu st))]
     ++ maybe [] (\t -> inked inkAccent (14 * s) False [UIText t]) (ssNotice st)
     ++ [ EndChild ]

card :: SuiteState -> SuiteLayout -> (Text, Rect) -> [UICmd]
card st l (rid, Rect x y cw ch) = case rowViewOf st rid of
  Nothing -> []
  Just v ->
    let m = ssMenu st
        s = slScale l
        pad = 16 * s
        innerW = cw - 2 * pad
        innerH = ch - 2 * pad
        btnH = 34 * s
        hid h = fromMaybe 0 (hitId m h)
        live = pressable st v
        mainBtn = kit KitSuiteButton (hid (HitRow rid)) (buttonWord (SM.rvRow v)) 0 btnH
                    (kSmall + (if live then 0 else fGreyed) + (if ssPressed st == Just rid then fPressed else 0))
        secondViews = [ sv | r2 <- SM.cardSecondRows m rid
                           , let sv = SM.rowView (SM.smDefaultGreyed m) (ssGates st) r2, SM.rowShown sv ]
        secondBtns = concat
          [ [ SameLine
            , kit KitSuiteButton (hid (HitRow (SM.rowId (SM.rvRow sv)))) (buttonWord (SM.rvRow sv)) 0 btnH
                (kSmall + (if pressable st sv then 0 else fGreyed)) ]
          | sv <- secondViews ]
        opts = case SM.rvAction v of
          Just a | live -> concat
            [ [ SameLine, Checkbox (hid (HitOption rid k)) (SM.roLabel o)
                  (fromMaybe False (lookupIx k =<< Map.lookup rid (ssTicks st))) ]
            | (k, o) <- zip [0 ..] (take 16 (SM.acOptions a)) ]
          _ -> []
        statusLines = cardStatusLines st rid
        folderLinks =
          [ [ kit KitSuiteButton (hid (HitShowFolder (SM.rowId r))) "Show folder" 0 0 kLink ]
          | (r, _) <- statusLines
          , isJust (SM.rowOutputDir r)
          , case Map.lookup (SM.rowId r) (ssRuns st) of
              Just (RunDone _ _) -> True
              _ -> False ]
    in [ SetCursorPos x y, kit KitSuitePlate 0 "" cw ch 0
       , SetCursorPos (x + pad) (y + pad)
       , BeginChild ("##babysuite-card-" <> rid) innerW innerH False
       , SetCursorPos 0 0
       , kit KitSuiteCardIcon 0 (T.singleton (SM.rowIcon rid)) (42 * s) 0 (if SM.rvLive v then 1 else 0)
       , SetCursorPos 0 (54 * s) ]
       ++ inked inkTitle (20 * s) True [UIText (SM.rvLabel v)]
       ++ inked inkMuted (13.5 * s) False [UIText (SM.rvLine v)]
       ++ concat [ inked inkAccent (13 * s) False [UIText t] | (_, t) <- statusLines ]
       ++ concat folderLinks
       ++ [ SetCursorPos 0 (innerH - btnH - 4 * s), mainBtn ] ++ secondBtns ++ opts
       ++ [ EndChild ]

lookupIx :: Int -> [a] -> Maybe a
lookupIx k xs = case drop k xs of
  (x : _) | k >= 0 -> Just x
  _ -> Nothing

columnItem :: SuiteState -> SuiteLayout -> ColumnItem -> [UICmd]
columnItem st l it = case it of
  ColHeader t (Rect x y _ _) ->
    SetCursorPos x (y + 6 * s) : inked inkCaps (12.5 * s) True [UIText (T.toUpper t)]
  ColToggle tid r -> switchCard st l (tid, r)
  ColTile rid (Rect x y tw th) -> case rowViewOf st rid of
    Nothing -> []
    Just v ->
      let r = SM.rvRow v
          live = pressable st v
          chip | SM.rowClaude r = fromMaybe "" (SM.rowCommand r)
               | otherwise = buttonWord r
          line = maybe (SM.rvLine v) (statusText r) (Map.lookup rid (ssRuns st))
          flags = (if live then 0 else fGreyed) + (if SM.rowClaude r then fMono else 0)
                  + (if SM.rvLive v then fLiveIcon else 0)
      in [ SetCursorPos x y
         , kit KitSuiteTile (fromMaybe 0 (hitId (ssMenu st) (HitRow rid)))
             (fields [T.singleton (SM.rowIcon rid), chip, SM.rvLabel v, line]) tw th flags ]
  where s = slScale l
