{-# LANGUAGE OverloadedStrings #-}

-- | [SUITE] The OpenSuite menu (@opengirl.exe --suite <suiteRoot>@), pure half: the model of
-- @<suiteRoot>\\suite_menu.json@ and the menu's rules (MENU_SPEC_r1 r1.17 + GUI_ANSWERS_r0 = rule 21).
-- lane-SUITE owns the JSON and every script it names; this module only reads it. Every word on screen
-- comes from the file: nothing here retypes it.
--
-- Reading is lenient the way 'Viewer.BetaManifest' is: a field of the wrong JSON type reads as absent, so
-- one bad field never sinks the menu. Only a file that is not a JSON object with a @title@ string and a
-- @sections@ array is "no menu" (rule: the launch screen then shows one line and the normal screen).
--
-- PIN class: everything here is FREE (POD in, POD out).
module Viewer.Suite.Menu
  ( -- * suite_menu.json
    SuiteMenu (..), ThemePicker (..), ThemeOption (..), StartHere (..), Persona (..)
  , Section (..), Toggle (..), Row (..), Action (..), Pick (..), RowOption (..), GateFalse (..)
  , decodeMenu, menuRows, findRow
    -- * gates.json (rule 3), settings.json (rules 15 / 16), claude_session.json (rule 21 Q6)
  , Gates (..), noGates, gateTrue, decodeGates
  , Settings, decodeSettings, encodeSettings
  , settingsToggle, settingsSetToggle, settingsTheme, settingsSetTheme
  , ClaudeSession (..), decodeClaudeSession
  , DockFile (..), decodeDockFile, DockOnExit (..), dockOnExit
    -- * Row rules (2d, 3, 3b) and placement (rule 21 Q2)
  , RowView (..), rowView, greyedTextFor, rowShown
  , Placement (..), rowPlacement, cardSecondRows
    -- * Running (rules 5, 6, 7, 9, 11, 17a)
  , SubstEnv (..), substitute, substituteAll
  , scriptArgv, optionArgs, exitMeaning, quietExit, startHereAction
    -- * Theme (rule 16) and layout (rules 10, 18)
  , themeEngineIndex, reserveBottomPx, reservedRect
  , rowIcon
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, toLower)
import Data.Foldable (toList)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

------------------------------------------------------------------------------------------------------------
-- The menu

data SuiteMenu = SuiteMenu
  { smTitle          :: !Text
  , smHonestLine     :: !Text
  , smThemePicker    :: !(Maybe ThemePicker)   -- rule 16; absent = pastel, no picker drawn
  , smStartHere      :: !(Maybe StartHere)     -- rule 17; absent = no newcomer button
  , smPersona        :: !(Maybe Persona)       -- rule 21 Q1; absent = the frame, no caption
  , smHero           :: ![Text]                -- rule 21 Q2; absent = no cards, every row a tile
  , smSections       :: ![Section]
  , smDefaultGreyed  :: !Text
  } deriving (Eq, Show)

data ThemePicker = ThemePicker
  { tpLabel :: !Text, tpDefault :: !Text, tpKey :: !Text, tpOptions :: ![ThemeOption] }
  deriving (Eq, Show)

data ThemeOption = ThemeOption { toId :: !Text, toLabel :: !Text } deriving (Eq, Show)

data StartHere = StartHere
  { shLabel :: !Text, shLine :: !Text, shPresses :: !Text, shCommand :: !Text, shPressMs :: !Int
  , shClipboard :: !Text, shToast :: !Text
  , shId :: !Text   -- its own id (default start_here): what suite.log names when it runs the @presses@ row
  }
  deriving (Eq, Show)

-- | Rule 21 Q1: one picture per theme id (paths relative to the suite root) and the caption.
data Persona = Persona { psArt :: ![(Text, Text)], psCaptionLines :: ![Text], psCaptionBold :: ![Text] }
  deriving (Eq, Show)

data Section = Section
  { secTitle :: !Text, secUnderArt :: !Bool, secToggles :: ![Toggle], secRows :: ![Row] }
  deriving (Eq, Show)

data Toggle = Toggle
  { tgId :: !Text, tgLabel :: !Text, tgLine :: !Text, tgDefault :: !Bool
  , tgRow :: !(Maybe Text), tgRowNoteOn :: !(Maybe Text) }
  deriving (Eq, Show)

data Row = Row
  { rowId            :: !Text
  , rowLabel         :: !Text
  , rowLine          :: !Text
  , rowButton        :: !(Maybe Text)          -- rule 20: the word on a direct row's button
  , rowState         :: !Text
  , rowGates         :: ![Text]
  , rowGreyedText    :: !(Maybe Text)
  , rowGreyedByGate  :: ![(Text, Text)]        -- rule 3b
  , rowAction        :: !(Maybe Action)
  , rowBig           :: !Bool                  -- style primary_big (rule 2b)
  , rowClaude        :: !Bool                  -- kind claude (rule 14)
  , rowCommand       :: !(Maybe Text)          -- the /command chip (rule 14)
  , rowWhenGateFalse :: !(Maybe GateFalse)     -- rule 2d
  , rowOutputDir     :: !(Maybe Text)
  , rowSummaryGlob   :: !(Maybe Text)
  , rowExitCodes     :: ![(Int, Text)]
  , rowMinimise      :: !Bool                  -- rule 21 Q3
  , rowOnCard        :: !(Maybe Text)          -- rule 21 Q2
  , rowHideWhenGreyed :: !Bool                 -- rule 21 Q2
  } deriving (Eq, Show)

data GateFalse = GateFalse { gfGate :: !Text, gfLabel :: !Text, gfLine :: !Text, gfAction :: !Action }
  deriving (Eq, Show)

data Action = Action
  { acScript :: !Text, acArgs :: ![Text], acConsole :: !Bool, acPick :: !(Maybe Pick), acOptions :: ![RowOption] }
  deriving (Eq, Show)

data Pick = Pick { pkFilter :: !Text, pkStartDir :: !(Maybe Text) } deriving (Eq, Show)

data RowOption = RowOption { roLabel :: !Text, roArgs :: ![Text] } deriving (Eq, Show)

-- Lenient field readers: a wrong JSON type = absent.
fText :: KM.KeyMap Value -> Text -> Maybe Text
fText o k = case KM.lookup (K.fromText k) o of
  Just (String t) -> Just t
  _               -> Nothing

fBool :: KM.KeyMap Value -> Text -> Maybe Bool
fBool o k = case KM.lookup (K.fromText k) o of
  Just (Bool b) -> Just b
  _             -> Nothing

fInt :: KM.KeyMap Value -> Text -> Maybe Integer
fInt o k = case KM.lookup (K.fromText k) o of
  Just (Number n) | fromInteger (truncate n) == n -> Just (truncate n)
  _                                               -> Nothing

fObj :: KM.KeyMap Value -> Text -> Maybe (KM.KeyMap Value)
fObj o k = case KM.lookup (K.fromText k) o of
  Just (Object x) -> Just x
  _               -> Nothing

fArr :: KM.KeyMap Value -> Text -> [Value]
fArr o k = case KM.lookup (K.fromText k) o of
  Just (Array a) -> toList a
  _              -> []

fTexts :: KM.KeyMap Value -> Text -> [Text]
fTexts o k = [t | String t <- fArr o k]

fObjs :: KM.KeyMap Value -> Text -> [KM.KeyMap Value]
fObjs o k = [x | Object x <- fArr o k]

-- | Text-valued entries of an object, in key order.
textPairs :: KM.KeyMap Value -> [(Text, Text)]
textPairs o = [(K.toText k, t) | (k, String t) <- KM.toList o]

-- | PowerShell 5.1's @Out-File@ writes a UTF-8 byte-order mark; skip one.
stripBom :: BS.ByteString -> BS.ByteString
stripBom bs = fromMaybe bs (BS.stripPrefix (BS.pack [0xEF, 0xBB, 0xBF]) bs)
{-# INLINE stripBom #-}

decodeObject :: BS.ByteString -> Maybe (KM.KeyMap Value)
decodeObject bs
  | BS.length bs > 1024 * 1024 = Nothing
  | otherwise = case eitherDecodeStrict' (stripBom bs) of
      Right (Object o) -> Just o
      _                -> Nothing

-- | @Left@ = no menu (the caller shows its one line and the normal launch screen).
decodeMenu :: BS.ByteString -> Either Text SuiteMenu
decodeMenu bs = case decodeObject bs of
  Nothing -> Left "suite_menu.json is not a JSON object"
  Just o -> case (fText o "title", KM.lookup "sections" o) of
    (Just title, Just (Array _)) -> Right SuiteMenu
      { smTitle = title
      , smHonestLine = fromMaybe "" (fText o "honest_line")
      , smThemePicker = themePicker <$> fObj o "theme_picker"
      , smStartHere = fObj o "start_here" >>= startHere
      , smPersona = persona <$> fObj o "persona"
      , smHero = fTexts o "hero"
      , smSections = map section (fObjs o "sections")
      , smDefaultGreyed = fromMaybe "" (fText o "default_greyed_text")
      }
    _ -> Left "suite_menu.json has no title or no sections"
  where
    themePicker p = ThemePicker
      { tpLabel = fromMaybe "" (fText p "label")
      , tpDefault = fromMaybe "pastel" (fText p "default")
      , tpKey = fromMaybe "theme" (fObj p "remember" >>= \r -> fText r "key")
      , tpOptions = [ThemeOption i (fromMaybe i (fText x "label")) | x <- fObjs p "options", Just i <- [fText x "id"]]
      }
    startHere s = do
      label <- fText s "label"
      presses <- fText s "presses"
      command <- fText s "command"
      let open = fromMaybe KM.empty (fObj s "when_claude_open")
      pure StartHere
        { shLabel = label, shLine = fromMaybe "" (fText s "line"), shPresses = presses, shCommand = command
        , shPressMs = maybe 180 fromIntegral (fInt s "press_ms")
        , shClipboard = fromMaybe "" (fText open "clipboard"), shToast = fromMaybe "" (fText open "toast")
        , shId = fromMaybe "start_here" (fText s "id") }
    persona p = Persona
      { psArt = maybe [] textPairs (fObj p "art")
      , psCaptionLines = fTexts p "caption_lines"
      , psCaptionBold = fTexts p "caption_bold" }
    section s = Section
      { secTitle = fromMaybe "" (fText s "title")
      , secUnderArt = fText s "placement" == Just "under_art"
      , secToggles = mapMaybe toggle (fObjs s "toggles")
      , secRows = mapMaybe row (fObjs s "rows")
      }
    toggle t = do
      i <- fText t "id"
      pure Toggle
        { tgId = i, tgLabel = fromMaybe i (fText t "label"), tgLine = fromMaybe "" (fText t "line")
        , tgDefault = fromMaybe True (fBool t "default")   -- default-on rule
        , tgRow = fText t "row", tgRowNoteOn = fText t "row_note_on" }
    row r = do
      i <- fText r "id"
      label <- fText r "label"
      pure Row
        { rowId = i, rowLabel = label, rowLine = fromMaybe "" (fText r "line")
        , rowButton = fText r "button"
        , rowState = fromMaybe "" (fText r "state")
        , rowGates = fTexts r "gates"
        , rowGreyedText = fText r "greyed_text"
        , rowGreyedByGate = maybe [] textPairs (fObj r "greyed_text_by_gate")
        , rowAction = fObj r "action" >>= action
        , rowBig = fText r "style" == Just "primary_big"
        , rowClaude = fText r "kind" == Just "claude"
        , rowCommand = fText r "command"
        , rowWhenGateFalse = fObj r "when_gate_false" >>= gateFalse
        , rowOutputDir = fText r "output_dir"
        , rowSummaryGlob = fText r "summary_glob"
        , rowExitCodes = [ (read (T.unpack k), t) | (k, t) <- maybe [] textPairs (fObj r "exit_codes")
                                                  , not (T.null k), T.all isDigit k, T.length k < 6 ]
        , rowMinimise = fromMaybe False (fBool r "minimise_while_running")
        , rowOnCard = fText r "on_card"
        , rowHideWhenGreyed = fromMaybe False (fBool r "hide_when_greyed")
        }
    gateFalse g = GateFalse <$> fText g "gate" <*> fText g "label" <*> pure (fromMaybe "" (fText g "line"))
                            <*> (fObj g "action" >>= action)
    action a = do
      script <- fText a "script"
      pure Action
        { acScript = script, acArgs = fTexts a "args", acConsole = fromMaybe False (fBool a "console")
        , acPick = case fObj a "pick" of
            Just p | fText p "kind" == Just "file" ->
              Just (Pick (fromMaybe "*.*" (fText p "filter")) (fText p "start_dir"))
            _ -> Nothing
        , acOptions = [ RowOption l (fTexts x "args") | x <- fObjs a "options", Just l <- [fText x "label"] ] }

menuRows :: SuiteMenu -> [Row]
menuRows = concatMap secRows . smSections
{-# INLINE menuRows #-}

findRow :: SuiteMenu -> Text -> Maybe Row
findRow m i = find ((== i) . rowId) (menuRows m)
{-# INLINE findRow #-}

------------------------------------------------------------------------------------------------------------
-- gates.json / settings.json / claude_session.json

data Gates = Gates { gGates :: !(Map.Map Text Bool), gPaths :: !(Map.Map Text Text), gMode :: !(Maybe Text) }
  deriving (Eq, Show)

noGates :: Gates
noGates = Gates Map.empty Map.empty Nothing
{-# INLINE noGates #-}

-- | Rule 3: a missing file, missing key or non-bool value counts as false.
gateTrue :: Gates -> Text -> Bool
gateTrue g name = Map.findWithDefault False name (gGates g)
{-# INLINE gateTrue #-}

decodeGates :: BS.ByteString -> Gates
decodeGates bs = case decodeObject bs of
  Nothing -> noGates
  Just o -> Gates
    { gGates = Map.fromList [ (K.toText k, b) | (k, Bool b) <- maybe [] KM.toList (fObj o "gates") ]
    , gPaths = Map.fromList (maybe [] textPairs (fObj o "paths"))
    , gMode = fText o "mode" }
{-# INLINE decodeGates #-}

-- | Rule 15 / 16: the flat settings object. Unknown keys ride along untouched on every write.
type Settings = KM.KeyMap Value

-- | Missing, unreadable or not-an-object = empty (every toggle at its default, the theme at its default).
decodeSettings :: BS.ByteString -> Settings
decodeSettings = fromMaybe KM.empty . decodeObject
{-# INLINE decodeSettings #-}

encodeSettings :: Settings -> BL.ByteString
encodeSettings = encode . Object
{-# INLINE encodeSettings #-}

settingsToggle :: Settings -> Toggle -> Bool
settingsToggle s t = fromMaybe (tgDefault t) (fBool s (tgId t))
{-# INLINE settingsToggle #-}

settingsSetToggle :: Text -> Bool -> Settings -> Settings
settingsSetToggle k b = KM.insert (K.fromText k) (Bool b)
{-# INLINE settingsSetToggle #-}

-- | Rule 16: the remembered option id; missing key / unknown id = the picker's default; no picker = pastel.
settingsTheme :: Maybe ThemePicker -> Settings -> Text
settingsTheme Nothing _ = "pastel"
settingsTheme (Just p) s = case fText s (tpKey p) of
  Just i | i `elem` map toId (tpOptions p) -> i
  _ -> tpDefault p
{-# INLINE settingsTheme #-}

settingsSetTheme :: ThemePicker -> Text -> Settings -> Settings
settingsSetTheme p i = KM.insert (K.fromText (tpKey p)) (String i)
{-# INLINE settingsSetTheme #-}

-- | Rule 21 Q6: written by tools/claude_launch.ps1 inside the terminal; running is decided in IO
-- (pid alive AND its start second == 'csStartedUtc').
data ClaudeSession = ClaudeSession
  { csPid :: !Int, csStartedUtc :: !Text, csConsoleHwnd :: !Integer, csTopHwnd :: !Integer, csCommand :: !Text }
  deriving (Eq, Show)

decodeClaudeSession :: BS.ByteString -> Maybe ClaudeSession
decodeClaudeSession bs = do
  o <- decodeObject bs
  pid <- fInt o "pid"
  started <- fText o "started_utc"
  pure ClaudeSession
    { csPid = fromIntegral pid, csStartedUtc = started
    , csConsoleHwnd = fromMaybe 0 (fInt o "console_hwnd"), csTopHwnd = fromMaybe 0 (fInt o "top_hwnd")
    , csCommand = fromMaybe "" (fText o "command") }
{-# INLINE decodeClaudeSession #-}

-- | @.suite/dock.json@, written by tools/dock_terminal.ps1 (the docked terminal in the bottom strip). Live is decided
-- in IO, as for 'ClaudeSession' (pid alive AND its start second == 'dfStartedUtc'). @claude_running@ is true while
-- Claude Code runs in that terminal; a file without it reads as idle.
data DockFile = DockFile
  { dfPid :: !Int, dfStartedUtc :: !Text, dfConsoleHwnd :: !Integer, dfClaudeRunning :: !Bool }
  deriving (Eq, Show)

decodeDockFile :: BS.ByteString -> Maybe DockFile
decodeDockFile bs = do
  o <- decodeObject bs
  pid <- fInt o "pid"
  started <- fText o "started_utc"
  pure DockFile
    { dfPid = fromIntegral pid, dfStartedUtc = started, dfConsoleHwnd = fromMaybe 0 (fInt o "console_hwnd")
    , dfClaudeRunning = fromMaybe False (fBool o "claude_running") }
{-# INLINE decodeDockFile #-}

-- | What closing the Suite does with its docked terminal. An idle terminal closes itself when the Suite window goes;
-- one running Claude Code would stay as a window of its own, so the Suite asks first ('DockAsk'): close it (the
-- session ends) or keep it open.
data DockOnExit = DockLeaveAlone | DockAsk
  deriving (Eq, Show)

-- | The argument is the dock file only if its terminal is live (checked by the caller).
dockOnExit :: Maybe DockFile -> DockOnExit
dockOnExit (Just d) | dfClaudeRunning d && dfConsoleHwnd d /= 0 = DockAsk
dockOnExit _ = DockLeaveAlone
{-# INLINE dockOnExit #-}

------------------------------------------------------------------------------------------------------------
-- Row rules

-- | What one row shows this frame.
data RowView = RowView
  { rvRow     :: !Row
  , rvLive    :: !Bool
  , rvLabel   :: !Text
  , rvLine    :: !Text          -- greyed: the greyed text (rule 3 / 3b)
  , rvAction  :: !(Maybe Action) -- Just only when live: never a live button that does nothing
  , rvAlt     :: !Bool          -- live through rule 2d's when_gate_false
  } deriving (Eq, Show)

-- | Rules 3, 3b and 2d. Live = state "live" AND every gate true AND an action to run; when exactly the
-- @when_gate_false@ gate is false (every other gate true) the row is live with that label, line and action.
rowView :: Text -> Gates -> Row -> RowView
rowView defaultGreyed gates r
  | stateLive, null falseGates, Just a <- rowAction r = RowView r True (rowLabel r) (rowLine r) (Just a) False
  | stateLive, Just gf <- rowWhenGateFalse r, falseGates == [gfGate gf] =
      RowView r True (gfLabel gf) (gfLine gf) (Just (gfAction gf)) True
  | otherwise = RowView r False (rowLabel r) (greyedTextFor defaultGreyed gates r) Nothing False
  where
    stateLive = rowState r == "live"
    falseGates = [g | g <- rowGates r, not (gateTrue gates g)]
{-# INLINE rowView #-}

-- | Rule 3b: the first false gate (row order) with a @greyed_text_by_gate@ entry; else @greyed_text@; else the
-- menu's @default_greyed_text@.
greyedTextFor :: Text -> Gates -> Row -> Text
greyedTextFor defaultGreyed gates r =
  case [t | g <- rowGates r, not (gateTrue gates g), Just t <- [lookup g (rowGreyedByGate r)]] of
    (t : _) -> t
    [] -> fromMaybe defaultGreyed (rowGreyedText r)
{-# INLINE greyedTextFor #-}

-- | Rule 21 Q2: a greyed row with @hide_when_greyed@ is not drawn at all.
rowShown :: RowView -> Bool
rowShown v = rvLive v || not (rowHideWhenGreyed (rvRow v))
{-# INLINE rowShown #-}

data Placement
  = PlaceCard !Int         -- index into @hero@
  | PlaceBig               -- under_art section: the left column's big button
  | PlaceOnCard !Text      -- second button on that card
  | PlaceTile              -- a tile in its section's column
  deriving (Eq, Show)

-- | Rule 21 Q2, in its order: hero card; under_art big button; on_card second button (only onto a row that IS a
-- card, else a tile); everything else a tile.
rowPlacement :: SuiteMenu -> Section -> Row -> Placement
rowPlacement m s r
  | Just i <- lookup (rowId r) (zip (smHero m) [0 ..]) = PlaceCard i
  | secUnderArt s = PlaceBig
  | Just c <- rowOnCard r, c `elem` smHero m, isJust (findRow m c) = PlaceOnCard c
  | otherwise = PlaceTile
{-# INLINE rowPlacement #-}

-- | The rows placed as second buttons on card @c@, in data order.
cardSecondRows :: SuiteMenu -> Text -> [Row]
cardSecondRows m c = [ r | s <- smSections m, r <- secRows s, rowPlacement m s r == PlaceOnCard c ]
{-# INLINE cardSecondRows #-}

------------------------------------------------------------------------------------------------------------
-- Running

-- | Rules 6 + 11. 'Nothing' = that value is not known (the substitution then refuses).
data SubstEnv = SubstEnv
  { seSuiteRoot     :: !Text
  , sePicked        :: !(Maybe Text)
  , seWinRect       :: !(Maybe (Int, Int, Int, Int))   -- client rect in screen pixels
  , seReserveBottom :: !(Maybe Int)
  , sePaths         :: !(Map.Map Text Text)            -- gates.json paths (runtimeExe, workspaceExe, workspaceRoot)
  } deriving (Eq, Show)

-- | One pass, left to right: a substituted value is never scanned again. @Left name@ = a variable with no value
-- (unknown name, or a path / pick not known yet). An unterminated @${@ stays literal.
substitute :: SubstEnv -> Text -> Either Text Text
substitute env = go
  where
    go t = case T.breakOn "${" t of
      (pre, rest)
        | T.null rest -> Right pre
        | otherwise -> case T.breakOn "}" (T.drop 2 rest) of
            (_, close) | T.null close -> Right t
            (name, close) -> do
              v <- maybe (Left name) Right (value name)
              tl <- go (T.drop 1 close)
              Right (pre <> v <> tl)
    root = seSuiteRoot env
    value n = case n of
      "suiteRoot" -> Just root
      -- gates.json paths.workspaceRoot (lane-SUITE r18: dev mode inside a OpenGirl clone = its parent folder);
      -- absent or empty = the installed layout, <suiteRoot>\opengirl.
      "workspaceRoot" -> case Map.lookup "workspaceRoot" (sePaths env) of
        Just w | not (T.null w) -> Just w
        _ -> Just (root <> "\\opengirl")
      "runtimeExe" -> Map.lookup "runtimeExe" (sePaths env)
      "workspaceExe" -> Map.lookup "workspaceExe" (sePaths env)
      "picked" -> sePicked env
      "winRect" -> (\(x, y, w, h) -> T.intercalate "," (map (T.pack . show) [x, y, w, h])) <$> seWinRect env
      "reserveBottom" -> T.pack . show <$> seReserveBottom env
      _ -> Nothing
{-# INLINE substitute #-}

substituteAll :: SubstEnv -> [Text] -> Either Text [Text]
substituteAll env = traverse (substitute env)
{-# INLINE substituteAll #-}

-- | Rule 5: the powershell argv for a row's script, or the refusal. The script must be a relative @.ps1@ path
-- that stays inside the root: no drive, no leading separator, no @:@ (drive or stream), no component made only
-- of dots / spaces or ending in one (Windows strips those), no @..@. Arguments go as a LIST, never one string.
scriptArgv :: Text -> Text -> [Text] -> Either Text [Text]
scriptArgv root script args
  | T.null script = Left "no script"
  | T.any (== ':') script = Left ("refused (not under the Suite folder): " <> script)
  | T.take 1 script `elem` ["/", "\\"] = Left ("refused (not under the Suite folder): " <> script)
  | any badPart parts = Left ("refused (not under the Suite folder): " <> script)
  | T.toLower (T.takeEnd 4 script) /= ".ps1" = Left ("refused (not a .ps1 script): " <> script)
  | otherwise = Right (["-NoProfile", "-ExecutionPolicy", "Bypass", "-File", absScript] ++ args)
  where
    parts = T.split (\c -> c == '/' || c == '\\') script
    badPart p = T.null p || T.all (`elem` (". " :: String)) p || T.last p `elem` (". " :: String)
    absScript = T.dropWhileEnd (\c -> c == '\\' || c == '/') root <> "\\" <> T.intercalate "\\" parts
{-# INLINE scriptArgv #-}

-- | Rule 7: each ticked option appends its args after the row's own.
optionArgs :: Action -> [Bool] -> [Text]
optionArgs a ticks = acArgs a ++ concat [ roArgs o | (o, True) <- zip (acOptions a) (ticks ++ repeat False) ]
{-# INLINE optionArgs #-}

-- | Rule 9: the exit code's meaning, else "exit N".
exitMeaning :: Row -> Int -> Text
exitMeaning r code = fromMaybe ("exit " <> T.pack (show code)) (lookup code (rowExitCodes r))
{-# INLINE exitMeaning #-}

-- | Rule 9: a finished run shows nothing when it exited 0, its row names no meaning for 0 and has no output folder.
-- So a row may name only its failures (the Claude Code rows name 3 = not found, restart the Suite) and stay quiet
-- on a clean exit, while a non-zero exit always shows (its meaning, else "exit N").
quietExit :: Maybe Row -> Int -> Bool
quietExit row code = code == 0 && maybe True (\r -> isNothing (lookup 0 (rowExitCodes r)) && isNothing (rowOutputDir r)) row
{-# INLINE quietExit #-}

-- | Rule 17 (a): the row named by @presses@, if live, runs its action (rule 2d's installer included) with
-- @-Command <command>@ appended. A greyed row = nothing to run.
startHereAction :: SuiteMenu -> Gates -> StartHere -> Maybe (Row, Action)
startHereAction m gates sh = do
  r <- findRow m (shPresses sh)
  let v = rowView (smDefaultGreyed m) gates r
  a <- rvAction v
  pure (r, a { acArgs = acArgs a ++ ["-Command", shCommand sh] })
{-# INLINE startHereAction #-}

------------------------------------------------------------------------------------------------------------
-- Theme and layout

-- | Rule 16: option id -> engine theme (engine/ui_pick_theme.h palettes order: 0 CaliGirl, 1 Cottage, 2 Goth).
-- Unknown = pastel.
themeEngineIndex :: Text -> Int
themeEngineIndex i = case T.map toLower i of
  "cottage" -> 1
  "goth" -> 2
  _ -> 0
{-# INLINE themeEngineIndex #-}

-- | Rule 10: @--suite-reserve-bottom@ when given (clamped to the client), else 30% of the client height, at
-- least 240 px (and never more than the client).
reserveBottomPx :: Maybe Int -> Int -> Int
reserveBottomPx given clientH = case given of
  Just n | n >= 0 -> min clientH n
  _ -> min clientH (max 240 ((clientH * 3) `div` 10))
{-# INLINE reserveBottomPx #-}

-- | Rule 10: the reserved rect (x, y, w, h) = the client minus the bottom strip.
reservedRect :: Int -> Int -> Int -> (Int, Int, Int, Int)
reservedRect clientW clientH reserve = (0, 0, max 0 clientW, max 0 (clientH - reserve))
{-# INLINE reservedRect #-}

-- | Rule 21 Q5: the row's icon shape (the r16 table); unknown id = the filled circle.
rowIcon :: Text -> Char
rowIcon i = fromMaybe '\x25CF' (lookup i icons)
  where
    icons =
      [ ("record", '\x25CF'), ("replay", '\x21BB'), ("qc", '\x2713'), ("play_pinned", '\x25B6')
      , ("play_workspace", '\x25B6'), ("claude", '\x276F'), ("inspect", '\x26B2'), ("decode", '\x25A6')
      , ("avatar_audit", '\x263B'), ("synth", '\x2726'), ("selftests", '\x2699'), ("spikes", '\x25B2')
      , ("renderdoc", '\x25A3'), ("checkers", '\x2630'), ("connect", '\x21DD'), ("pull", '\x2193')
      , ("branch", '\x2387'), ("push_pr", '\x2191') ]
{-# INLINE rowIcon #-}
