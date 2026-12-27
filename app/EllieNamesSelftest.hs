{-# LANGUAGE OverloadedStrings #-}
-- | [ELLIE-NAMES] One name for one thing (Envy 2026-12-21). A person reads "ChatGPT", "Claude" and
-- "Google" on the login screen and in Ellie's window, and never "OAuth", "Codex" or "Anthropic".
-- The settings files keep their keys, so a choice saved before the rename still loads.
--
--   LOGIN   the real login screen, in three states of the sign-in tiles
--   CARD    the card without a picture no longer says "PRIVATE VIEWER"
--   FIRST   her first line while nobody is signed in, and while a program is missing, word for word
--   WINDOW  her whole window, in four states of the providers
--   SAVED   ellie-user.json holding "codex" picks ChatGPT, over a list whose own default is another one
--   TALK    the line at her box, and what stays on screen until she has answered
--   DEFAULT nobody has picked one: the list of 0.7.0 - 0.7.3 (default Claude, closed) starts on ChatGPT,
--           and nothing is written; a saved Claude stays, and she says why and what to press;
--           a list with only closed ones is one plain sentence
--   LIST    /ellie providers shows the word to type and the name it stands for: "codex (ChatGPT)"
--   NOTICE  the lines under her provider list after a switch, and after a damaged saved choice
--   ERRORS  every way a company's program can fail names the one that failed, by its new name
--   SETTINGS a list this version cannot use, or none: she uses her built-in one (the shipped one again)
--           and says how to repair it; the line goes away with the repair
--   IDS     the keys, provider kinds and sign-in scripts are the old ones
--   NEG     the search finds each old word when it is there; without the saved file the default is read
--
-- Reads the shipped ellie-providers.json (run it in the checkout). Everything else is in a folder of
-- its own under TEMP. Starts no program, no network. Exit 0 = PASS.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
import System.Environment (getExecutablePath, setEnv, unsetEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode(..), hSetBuffering, stdout)

import qualified OpenGirl.Env
import Viewer.Ellie (initializeEllieProvider)
import Viewer.Ellie.CliOAuth (decodeCliBridgeResponse)
import Viewer.Ellie.Config
import Viewer.Ellie.Notice (EllieHeld(..), EllieNotice(..), ellieNoticeLines)
import Viewer.Ellie.OpenAI (decodeEllieReplyEnvelope)
import Viewer.Ellie.Providers
  ( installCompanyProvider, providerKindProgram, refreshEllieProviderMenu, switchEllieProvider )
import Viewer.Ellie.Types
import Viewer.GUI.Panels (renderElliePanel)
import Viewer.LoginMenu (LoginMenuModel, initialLoginMenuModel, renderLoginMenu)
import Viewer.LoginProfiles (CredentialError(..), emptyProfileStore)
import qualified Viewer.LoginProviderTiles as Tiles
import Viewer.SmallFileWriter (PendingRead(NotPending), swPending)
import Viewer.UITypes (UICmd(..))

-- | Words that must not be on screen. Case counts: "codex" in small letters is the name of a
-- program to install, or the hidden id of a button.
oldWords :: [Text]
oldWords = ["OAuth", "Codex", "Anthropic"]

newNames :: [Text]
newNames = ["ChatGPT", "Claude", "Google"]

-- | Everything a list of draw commands says, as one text.
said :: [UICmd] -> Text
said = T.pack . show

found :: [Text] -> Text -> [Text]
found ws text = [ w | w <- ws, w `T.isInfixOf` text ]

-- | One whole line of the screen, not a part of a longer one.
wholeLine :: Text -> Text -> Bool
wholeLine line text = T.pack (show line) `T.isInfixOf` text

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  okRef <- newIORef True
  let report line ok = do
        putStrLn ("ELLIE_NAMES " ++ line ++ " -> " ++ (if ok then "PASS" else "FAIL"))
        unless ok (writeIORef okRef False)

  -- LOGIN + CARD
  let tiles runtime signIn = [ Tiles.OAuthProviderState p runtime signIn | p <- [minBound .. maxBound] ]
      login :: Bool -> [Tiles.OAuthProviderState] -> LoginMenuModel
      login picture = initialLoginMenuModel 1920 1080 (if picture then 7 else 0)
        (Right emptyProfileStore) (Left (CredentialLegacyNotFound []))
      loginTexts =
        [ said (renderLoginMenu (login True (tiles Tiles.OAuthRuntimeReady Tiles.OAuthNotSignedIn)))
        , said (renderLoginMenu (login True (tiles Tiles.OAuthRuntimeReady Tiles.OAuthSignedIn)))
        , said (renderLoginMenu (login True (tiles Tiles.OAuthRuntimeReady Tiles.OAuthSignInRefused)))
        , said (renderLoginMenu (login True (tiles (Tiles.OAuthRuntimeMissing "not on this PC") Tiles.OAuthNotSignedIn))) ]
      loginOld = concatMap (found oldWords) loginTexts
      loginNew = map (found newNames) loginTexts
      card = said (renderLoginMenu (login False (tiles Tiles.OAuthRuntimeReady Tiles.OAuthNotSignedIn)))
  report ("LOGIN four tile states: old words=" ++ show loginOld ++ " names=" ++ show loginNew)
    (null loginOld && all (== newNames) loginNew)
  report "LOGIN the Google line names it once"
    (all (wholeLine "  Google - sign-in ended for personal accounts on June 18, 2026") loginTexts)
  report "CARD without a picture: OPENGIRL is there, PRIVATE VIEWER is not"
    ("OPENGIRL" `T.isInfixOf` card && not ("PRIVATE VIEWER" `T.isInfixOf` card))

  -- the shipped provider list, in a folder of its own; this program stands where Node.js would be
  tmp <- getTemporaryDirectory
  self <- getExecutablePath
  shipped <- Aeson.eitherDecodeFileStrict "ellie-providers.json"
  let dir = tmp </> "ellie-names-selftest"
      rosterPath = dir </> "ellie-providers.json"
      userPath = ellieUserFileFor rosterPath
      setKey k v value = case value of
        Aeson.Object o -> Aeson.Object (KeyMap.insert k v o)
        other -> other
      patched value = case value of
        Aeson.Object o | Just (Aeson.Object ps) <- KeyMap.lookup "providers" o ->
          setKey "providers"
            (Aeson.Object (fmap (setKey "node_executable" (Aeson.String (T.pack self))) ps)) value
        other -> other
      -- for SAVED: one more open provider, and that one is the list's default, so only the saved
      -- choice can pick "codex"
      sparePath = dir </> "spare" </> "ellie-providers.json"
      withSpare value = case value of
        Aeson.Object o | Just (Aeson.Object ps) <- KeyMap.lookup "providers" o ->
          setKey "active" "openai" (setKey "providers" (Aeson.Object (KeyMap.insert "openai" spare ps)) value)
        other -> other
      spare = Aeson.object
        [ "provider" Aeson..= providerKindName OpenAIResponses
        , "endpoint" Aeson..= ("https://api.openai.com/v1/responses" :: Text)
        , "model" Aeson..= ("selftest-spare" :: Text), "credential_env" Aeson..= ellieCredentialEnv
        , "response_timeout_ms" Aeson..= (30000 :: Int), "max_response_bytes" Aeson..= (262144 :: Int)
        , "max_output_tokens" Aeson..= (512 :: Int) ]
  there <- doesDirectoryExist dir
  if there then removeDirectoryRecursive dir else pure ()
  createDirectoryIfMissing True (takeDirectory sparePath)
  either fail (Aeson.encodeFile rosterPath . patched) shipped
  either fail (Aeson.encodeFile sparePath . withSpare . patched) shipped
  setEnv "LOCALAPPDATA" dir
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" rosterPath
  unsetEnv "OPENGIRL_ELLIE_SCRIPTED_PROVIDER"

  state <- newEllieState
  let probed auth = do     -- a fresh answer for every provider, so no check runs in the background
        now <- getMonotonicTimeNSec
        writeIORef (ellieAuthProbes state) [ (n, auth, now) | n <- ["anthropic", "codex", "google"] ]
      window = said <$> renderElliePanel 1.5 (1920, 40, 1000) state
      reload = probed EllieAuthUnverifiable >> refreshEllieProviderMenu state

  -- SAVED + its NEG: the same list without the file
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" sparePath
  reload
  activeDefault <- readIORef (ellieActiveProvider state)
  BS.writeFile (ellieUserFileFor sparePath) "{\"active\": \"codex\"}\n"
  reload
  activeSaved <- readIORef (ellieActiveProvider state)
  savedNotice <- readIORef (ellieProviderNotice state)
  spareEntries <- readIORef (ellieProviderMenu state)
  chosen <- loadEllieChosenConfig sparePath (ellieUserFileFor sparePath)
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" rosterPath
  reload
  entries <- readIORef (ellieProviderMenu state)
  let label = [ epeLabel e | e <- spareEntries, epeName e == activeSaved ]
  report ("NEG without a saved choice the list's own default is read: " ++ show activeDefault)
    (activeDefault == "openai")
  report ("SAVED \"codex\" from before the rename: active=" ++ show activeSaved ++ " notice=" ++ show savedNotice)
    (activeSaved == "codex" && savedNotice == "" && either (const False) ((== CodexOAuth) . epcProvider) chosen)
  report ("SAVED it is drawn as " ++ show label) (label == ["ChatGPT"])

  -- FIRST + WINDOW: the labels are the real ones; what is installed and signed in is set here
  let draw active auth change = do
        probed auth
        writeIORef (ellieActiveProvider state) active
        writeIORef (ellieProviderMenu state) (map change entries)
        writeIORef (ellieStatus state) EllieProviderReady
        window
      openOnly change e = if ellieEntryClosed e then e else change e
      lacksBoth e = e { epeMissing = ["Node.js", providerKindProgram CodexOAuth] }
  nobody <- draw "codex" EllieAuthUnverifiable
    (openOnly (\e -> e { epeMissing = [], epeSignedIn = False }))
  let firstLine = "I need a sign-in before I can talk. Press Sign in, it opens your browser."
  report "FIRST her line while nobody is signed in" (wholeLine firstLine nobody)
  signedIn <- draw "codex" EllieAuthVerified (openOnly (\e -> e { epeMissing = [], epeSignedIn = True }))
  closedPicked <- draw "anthropic" EllieAuthVerified
    (openOnly (\e -> e { epeMissing = [], epeSignedIn = True }))
  notInstalled <- draw "codex" EllieAuthUnverifiable (openOnly lacksBoth)
  let installLine = "I need Node.js and OpenAI's program on this PC before I can talk. Press Install next to ChatGPT: "
        <> "a window opens, says what it would install, from whom and how big it is, asks you first, and then signs you in."
  report "FIRST her line, the light, the row and its one button while both programs are missing"
    (all (`wholeLine` notInstalled)
        [installLine, "ChatGPT needs Node.js and OpenAI's program", "needs Node.js and OpenAI's program"]
      && found ["Install##ellie_install_codex", "##ellie_signin_"] notInstalled == ["Install##ellie_install_codex"])
  -- the list with an OpenAI key in it: she can talk through that one, so she offers both
  writeIORef (ellieProviderMenu state) [ if epeName e == "codex" then lacksBoth e else e | e <- spareEntries ]
  installOrKey <- window
  report "FIRST the same beside an OpenAI key: Install, or use the key"
    (wholeLine "ChatGPT needs Node.js and OpenAI's program on this PC first. Press Install, or use your OpenAI API key."
        installOrKey && "Install##ellie_offer_signin" `T.isInfixOf` installOrKey)
  let windows = [nobody, signedIn, closedPicked, notInstalled]
      windowOld = concatMap (found oldWords) windows
  -- the list is folded away when she can talk, so that state shows the one name in her header
  report ("WINDOW four states: old words=" ++ show windowOld)
    (null windowOld && map (found newNames) windows == [newNames, ["ChatGPT"], newNames, newNames]
      && "Use ChatGPT##" `T.isInfixOf` closedPicked && wholeLine "ChatGPT not signed in" nobody)

  -- TALK: the line at her box, and the buttons that stay until she has answered
  let chatLine who meaning words1 = EllieLine who meaning words1 False
      asked = chatLine OwnerSpeaker Neutral "hello"
      failedLine = "I couldn't get an answer just now."
      failed = chatLine EllieSpeaker ActionFailed failedLine
      chatIs rows result = do
        writeIORef (ellieLines state) (Seq.fromList rows)
        writeIORef (ellieResult state) result
        draw "codex" EllieAuthVerified (openOnly (\e -> e { epeMissing = [], epeSignedIn = True }))
  whileBusy <- chatIs [asked, failed, asked] ellieBusyLine
  saidBefore <- chatIs [asked, failed, asked] failedLine
  report "TALK a line at her box stands above it, so the box stays where it is; what the chat has is not said twice"
    ("##ellie_input" `T.isInfixOf` snd (T.breakOn ellieBusyLine whileBusy) && T.count failedLine saidBefore == 1)
  let cannot = ellieCannotLine <> " (avatar.backflip)"
  plainly <- chatIs [asked, chatLine EllieSpeaker ActionFailed cannot] cannot
  report "TALK what she can't do: the command's name is not on the screen, and she says it once"
    (T.count ellieCannotLine plainly == 1 && not ("avatar.backflip" `T.isInfixOf` plainly))
  let buttons = T.isInfixOf "TRY ASKING ME"
  noAnswerYet <- mapM (fmap buttons . (`chatIs` ""))
    [[], [asked, failed], [asked, chatLine EllieSpeaker Neutral ellieReadyLine], [asked, chatLine EllieSpeaker Neutral "Hi!"]]
  _ <- chatIs [asked, failed, asked] ""
  writeIORef (ellieStatus state) EllieProviderWorking
  whileWorking <- buttons <$> window
  report ("TALK the buttons with things to ask stay until she has answered: " ++ show (noAnswerYet, whileWorking))
    (noAnswerYet == [True, True, True, False] && not whileWorking)

  -- a notice that waits for its OK: text size 1.5, a small window, a long question, an older chat
  let noticeOf company = EllieNotice
        { enWay = "selftest " <> company, enCompany = company
        , enAnswers = company <> "'s model", enPays = "Nobody pays.", enTool = "" }
      longQuestion = T.unwords (replicate 90 "word")
      smallWindow = renderElliePanel 1.5 (700, 40, 620) state
      paneOf name cmds = takeWhile (\c -> case c of { EndChild -> False; _ -> True })
        (drop 1 (dropWhile (\c -> case c of { BeginChild label _ _ _ -> label /= name; _ -> True }) cmds))
      wordsIn cmds = concat [ case c of { UIText t -> [t]; ColorText t _ _ _ -> [t]; _ -> [] } | c <- cmds ]
      scrolls cmds = [ y | SetScrollY y <- cmds ]
      -- above the notice: "You", at most 80 letters of the question, "Ellie"
      opensWith company cmds = case wordsIn (paneOf "##ellie_notice" cmds) of
        "You" : question : "Ellie" : body : _ -> T.length question <= 80 && "word word" `T.isPrefixOf` question
          && take 1 (ellieNoticeLines (noticeOf company)) == take 1 (T.splitOn "\n\n" body)
        _ -> False
  _ <- chatIs [asked, failed] ""
  before <- (,) <$> readIORef (ellieProviderOverride state) <*> readIORef (ellieNoticeFor state)
  writeIORef (ellieHeld state) (Just (EllieHeld longQuestion (noticeOf "Company A")))
  writeIORef (ellieScrollBottom state) True          -- as 'holdForNotice' does
  opened <- smallWindow
  stays <- smallWindow
  _ <- installCompanyProvider state (noticeOf "Company B") (CompletionProvider (const (pure (Left ProviderTimeout))))
  otherOne <- smallWindow
  writeIORef (ellieHeld state) Nothing
  writeIORef (ellieScrollBottom state) True          -- as both of its ways out do
  chatAgain <- smallWindow
  report ("TALK the notice is read from its first line, the user can scroll it, the chat is back at its end: scrolls="
          ++ show (map scrolls [opened, stays, otherOne, chatAgain]))
    (map scrolls [opened, stays, otherOne, chatAgain] == [[0], [], [0], [999999]]
      && opensWith "Company A" opened && opensWith "Company A" stays && opensWith "Company B" otherOne
      && not (failedLine `T.isInfixOf` said opened)
      && failedLine `elem` wordsIn (paneOf "##ellie_scrollback" chatAgain))
  writeIORef (ellieProviderOverride state) (fst before)
  writeIORef (ellieNoticeFor state) (snd before)
  writeIORef (ellieLines state) Seq.empty
  writeIORef (ellieResult state) ""

  -- DEFAULT: each start is the viewer's own (initializeEllieProvider), with a list, a saved choice and
  -- a folder of its own. "ChatGPT signed in" is set on the row; no company's program is started
  newList <- TE.decodeUtf8 <$> BS.readFile "ellie-providers.json"
  let oldList = T.replace "\"active\": \"codex\"" "\"active\": \"anthropic\"" newList
      closedList active = case Aeson.decodeStrict (TE.encodeUtf8 newList) of
        Just value@(Aeson.Object o) | Just (Aeson.Object ps) <- KeyMap.lookup "providers" o ->
          TE.decodeUtf8 (BS.toStrict (Aeson.encode
            (setKey "active" (Aeson.String active) (setKey "providers" (Aeson.Object (KeyMap.delete "codex" ps)) value))))
        _ -> ""
      start :: String -> Text -> Maybe Text -> Bool -> IO (Text, Text, Text, Text, Bool)
      start name list choice chatGPTSignedIn = do
        let path = dir </> "start" </> name </> "ellie-providers.json"
            userFile = ellieUserFileFor path
            choiceBytes = (\n -> TE.encodeUtf8 ("{\"active\": \"" <> n <> "\"}\n")) <$> choice
        createDirectoryIfMissing True (takeDirectory path)
        BS.writeFile path (TE.encodeUtf8 list)
        mapM_ (BS.writeFile userFile) choiceBytes
        setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" path
        fresh <- newEllieState
        at <- getMonotonicTimeNSec
        writeIORef (ellieAuthProbes fresh) [ (n, EllieAuthUnverifiable, at) | n <- ["anthropic", "codex", "google"] ]
        initializeEllieProvider fresh
        modifyIORef' (ellieProviderMenu fresh)
          (map (openOnly (\e -> e { epeMissing = [], epeSignedIn = chatGPTSignedIn })))
        active <- readIORef (ellieActiveProvider fresh)
        notice <- readIORef (ellieProviderNotice fresh)
        refusal <- readIORef (ellieResult fresh)
        drawn <- said <$> renderElliePanel 1.5 (1920, 40, 1000) fresh
        nothingWaits <- (\p -> case p of { NotPending -> True; _ -> False }) <$> swPending userFile
        listAfter <- BS.readFile path
        savedAfter <- doesFileExist userFile >>= \is -> if is then Just <$> BS.readFile userFile else pure Nothing
        setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" rosterPath
        pure (active, notice, refusal, drawn, nothingWaits && listAfter == TE.encodeUtf8 list && savedAfter == choiceBytes)
      closedButtons text = found
        [ "##ellie_" <> what <> name | what <- ["signin_", "use_"], name <- ["anthropic", "google"] ] text
          ++ found ["##ellie_offer_signin"] text
      whyClaude = "Claude is not available in OpenGirl yet. Nothing is wrong with your Claude account."
      whyGoogle = ellieGoogleEndedLine
      -- what a start shows: active, notice, buttons of closed ones, "nothing on the disk changed"
      shown (active, notice, _, drawn, untouched) = show (active, notice, closedButtons drawn, untouched)
      startsOn name (active, notice, _, drawn, untouched) =
        active == name && T.null notice && null (closedButtons drawn) && untouched
      -- the start's own refusal: the text a question gets while the provider cannot be used
      refuses line (_, _, refusal, _, _) = refusal == line
      windowOf (_, _, _, drawn, _) = drawn
      saysLine line = wholeLine line . windowOf
  oldStart <- start "old" oldList Nothing False
  report ("DEFAULT the list of 0.7.0 - 0.7.3, nobody has picked one: " ++ shown oldStart)
    (oldList /= newList && startsOn "codex" oldStart && saysLine firstLine oldStart
      && found ["##ellie_signin_codex"] (windowOf oldStart) == ["##ellie_signin_codex"])
  newStart <- start "new" newList Nothing False
  report ("DEFAULT the new list, nobody has picked one: " ++ shown newStart)
    (startsOn "codex" newStart && saysLine firstLine newStart)
  keptOld <- start "kept-chatgpt" oldList (Just "codex") True
  report ("DEFAULT the old list, ChatGPT saved: " ++ shown keptOld) (startsOn "codex" keptOld)
  claude <- forM [("claude-old", oldList), ("claude-new", newList)] $ \(name, list) -> do
    signedOut <- start name list (Just "anthropic") False
    ready <- start (name ++ "-ready") list (Just "anthropic") True
    pure (signedOut, ready)
  report ("DEFAULT Claude saved, stays Claude: " ++ show [ (shown a, shown b) | (a, b) <- claude ])
    (all (\(a, b) -> startsOn "anthropic" a && startsOn "anthropic" b) claude)
  report "DEFAULT Claude saved, the answer to a question says why"
    (all (\(a, b) -> refuses whyClaude a && refuses whyClaude b) claude)
  report "DEFAULT Claude saved, ChatGPT not signed in: why, and Sign in next to ChatGPT"
    (all (saysLine (whyClaude <> " Press Sign in next to ChatGPT, it opens your browser.") . fst) claude)
  report "DEFAULT Claude saved, ChatGPT signed in: why, and Use ChatGPT"
    (all ((\one -> saysLine (whyClaude <> " Use ChatGPT, which is signed in.") one
                      && "Use ChatGPT##ellie_offer_use" `T.isInfixOf` windowOf one) . snd) claude)
  allClosed <- forM [("anthropic", whyClaude), ("google", whyGoogle)] $ \(name, why) -> do
    one <- start ("closed-" ++ T.unpack name) (closedList name) Nothing True
    pure (startsOn name one && refuses why one
      && saysLine (why <> " Nothing else in the list works yet, so I can't talk for now.") one, shown one)
  report ("DEFAULT a list with only closed ones: " ++ show allClosed) (all fst allClosed)

  let listed = ellieProvidersListing noProbes "codex" [ e { epeMissing = [] } | e <- entries ]
      noProbes = [] :: [(Text, EllieAuthState, ())]
  report ("LIST " ++ show listed)
    (map (T.takeWhile (/= '\x2014')) listed
        == ["  anthropic (Claude) ", "* codex (ChatGPT) ", "  google (Google) "]
      && not (any ("ChatGPT:" `T.isInfixOf`) listed))

  -- LOGIN: the file of a sign-in the company has refused is still there, and is not "signed in"
  let loginRoot = dir </> "loginstate"
      credential = loginRoot </> "OpenGirl" </> "EllieCodexAuth" </> providerCredentialFile CodexOAuth
      loginNow = do
        states <- Tiles.detectOAuthProviderStates
        pure [ Tiles.opsSignIn one | one <- states, Tiles.opsProvider one == Tiles.ChatGPTOAuth ]
  setEnv "LOCALAPPDATA" loginRoot
  createDirectoryIfMissing True (takeDirectory credential)
  noFile <- loginNow
  BS.writeFile credential "{}"
  fresh <- loginNow
  signInStamp credential >>= noteSignInRefused credential
  refusedOnce <- loginNow
  setModificationTime credential =<< getModificationTime "ellie-providers.json"   -- written again
  renewed <- loginNow
  signInStamp credential >>= noteSignInRefused credential
  refusedAgain <- loginNow
  clearSignInRefused credential
  answered <- loginNow
  setEnv "LOCALAPPDATA" dir
  let signIns = concat [noFile, fresh, refusedOnce, renewed, refusedAgain, answered]
      expiredText = said (renderLoginMenu (login True (tiles Tiles.OAuthRuntimeReady Tiles.OAuthSignInRefused)))
  report ("LOGIN a refused sign-in, a new one, refused, answered: " ++ show signIns)
    (signIns == [ Tiles.OAuthNotSignedIn, Tiles.OAuthSignedIn, Tiles.OAuthSignInRefused, Tiles.OAuthSignedIn
                , Tiles.OAuthSignInRefused, Tiles.OAuthSignedIn ]
      && "sign-in expired" `T.isInfixOf` expiredText && not ("    signed in" `T.isInfixOf` expiredText))

  -- NOTICE: a switch before and after the sign-in, then a damaged saved choice
  let configOf = either (const Nothing) (lookup "codex" . epfProviders) <$> loadEllieProviderFile rosterPath
      noticeNow = readIORef (ellieProviderNotice state)
      touch path = createDirectoryIfMissing True (takeDirectory path) >> BS.writeFile path "{}"
  config <- configOf
  mapM_ (touch . epcBridgeScript) config
  reload
  _ <- switchEllieProvider state "codex"
  notYet <- noticeNow
  mapM_ (\c -> touch (epcAuthHome c </> providerCredentialFile CodexOAuth)) config
  switched <- switchEllieProvider state "codex"
  now <- noticeNow
  landed userPath (50 :: Int)
  switchedFile <- doesFileExist userPath
  kept <- if switchedFile then either (const Nothing) Just . parseUserChoice <$> BS.readFile userPath else pure Nothing
  damaged <- forM ["{not json", "{\"active\": \"gone\"}"] $ \text -> do
    -- its own folder: the switch above may still be on its way to the disk
    let other = dir </> "damaged" </> "ellie-providers.json"
    createDirectoryIfMissing True (takeDirectory other)
    BS.writeFile other (TE.encodeUtf8 oldList)
    BS.writeFile (ellieUserFileFor other) text
    either (const Nothing) snd <$> loadEllieProviderChoice other (ellieUserFileFor other)
  report ("NOTICE not signed in: " ++ show notYet)
    ("Switched to ChatGPT, but it is not usable yet: Ellie is not signed in." `T.isPrefixOf` notYet
      && null (found oldWords notYet))
  report ("NOTICE signed in: " ++ show now) (switched == Right () && now == "Now using ChatGPT.")
  report ("NOTICE damaged saved choice: " ++ show damaged)
    (all (maybe False ("using ChatGPT." `T.isSuffixOf`)) damaged)

  -- ERRORS
  let failLine kind code = either (T.pack . show) (const "an answer") . decodeCliBridgeResponse kind $
        TE.encodeUtf8 ("{\"ok\":false,\"code\":\"" <> code <> "\",\"message\":\"m\"}")
      saysWho = ["unavailable", "quota", "model", "busy", "network", "transport", "no such code"] :: [Text]
      failing = [(CodexOAuth, "ChatGPT"), (AnthropicOAuth, "Claude"), (GoogleOAuth, "Google")] :: [(EllieProviderKind, Text)]
  forM_ failing $ \(kind, name) -> do
    let failed = [ (code, failLine kind code) | code <- ["auth", "malformed", "policy"] ++ saysWho ]
        wrong = [ (code, w) | (code, line) <- failed
                            , w <- found (["OAuth", "Codex", "Gemini"] ++ filter (/= name) newNames) line ]
        nameless = [ code | (code, line) <- failed, code `elem` saysWho, not (name `T.isInfixOf` line) ]
    report ("ERRORS of " ++ T.unpack name ++ ", " ++ show (length failed) ++ " lines: old or other names=" ++ show wrong
            ++ " without its own=" ++ show nameless ++ " last=" ++ show (failLine kind "transport"))
      (null wrong && null nameless && "Try again in a minute." `T.isInfixOf` failLine kind "transport")

  -- NUMBERS in an answer
  let argumentOf value = case decodeEllieReplyEnvelope (TE.encodeUtf8
        ("{\"kind\":\"command\",\"message\":\"m\",\"name\":\"n\",\"arguments\":[{\"kind\":\"int\",\"name\":\"a\",\"value\":" <> value <> "}]}")) of
        Right (ReplyCommand _ _ (Just (ProposedCommand _ [ProposedInt _ number]))) -> Just number
        _ -> Nothing
      whole = map argumentOf ["3", "3.0", "-12", "3e2", "9223372036854775807"]
  beforeHuge <- getMonotonicTimeNSec
  huge <- evaluate $ length [ () | Nothing <- map argumentOf ["3.5", "9223372036854775808", "1e1000000000", "-7e1000000000"] ]
  afterHuge <- getMonotonicTimeNSec
  report ("NUMBERS whole ones as they are: " ++ show whole) (whole == map Just [3, 3, -12, 300, maxBound])
  report ("NUMBERS refused, and at once: " ++ show huge ++ " of 4, " ++ show ((afterHuge - beforeHuge) `div` 1000000) ++ " ms")
    (huge == 4 && afterHuge - beforeHuge < 1000000000)

  -- SETTINGS
  let badPath = dir </> "unknown" </> "ellie-providers.json"
      unknownKind value = case value of
        Aeson.Object o | Just (Aeson.Object ps) <- KeyMap.lookup "providers" o, Just one <- KeyMap.lookup "codex" ps ->
          setKey "providers" (Aeson.Object (KeyMap.insert "later" (setKey "provider" (Aeson.String "later_oauth") one) ps)) value
        other -> other
      repair = "Delete that file, then install OpenGirl again to get a good one."
      missing = "Ellie's settings file (ellie-providers.json) is missing. Install OpenGirl again to put it back."
      builtInNow = " Until then she uses her built-in list."
      menuOf st = map epeName <$> readIORef (ellieProviderMenu st)
      threeNames = ["anthropic", "codex", "google"]
  report "SETTINGS the built-in list is the shipped file" (either (const False) (== builtInProviders) shipped)
  createDirectoryIfMissing True (takeDirectory badPath)
  either fail (Aeson.encodeFile badPath . unknownKind . patched) shipped
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" badPath
  broken <- newEllieState
  probedAt <- getMonotonicTimeNSec
  writeIORef (ellieAuthProbes broken) [ (n, EllieAuthUnverifiable, probedAt) | n <- ["anthropic", "codex", "google"] ]
  initializeEllieProvider broken
  brokenSays <- readIORef (ellieProviderNotice broken)
  brokenResult <- readIORef (ellieResult broken)
  brokenRows <- menuOf broken
  brokenActive <- readIORef (ellieActiveProvider broken)
  writeIORef (ellieProvidersOpen broken) True      -- the Providers button was pressed
  brokenWindow <- said <$> renderElliePanel 1.5 (1920, 40, 1000) broken
  badBefore <- BS.readFile badPath
  picked <- switchEllieProvider broken "later"
  refreshEllieProviderMenu broken
  badAfter <- BS.readFile badPath
  report ("SETTINGS an unknown provider in the file, her built-in list instead: " ++ show brokenRows ++ " active="
          ++ show brokenActive ++ " line=" ++ show brokenSays)
    (brokenRows == threeNames && brokenActive == "codex" && (repair <> builtInNow) `T.isSuffixOf` brokenSays
      && wholeLine brokenSays brokenWindow && not ("settings file" `T.isInfixOf` brokenResult))
  report ("SETTINGS a pick that only the damaged file knows: " ++ show picked)
    (either (repair `T.isSuffixOf`) (const False) picked && badBefore == badAfter)
  removeFile badPath
  refreshEllieProviderMenu broken
  goneRows <- menuOf broken
  goneSays <- readIORef (ellieProviderNotice broken)
  report ("SETTINGS the file is missing: " ++ show goneRows ++ " line=" ++ show goneSays)
    (goneRows == threeNames && goneSays == missing <> builtInNow)
  either fail (Aeson.encodeFile badPath . patched) shipped
  refreshEllieProviderMenu broken
  mendedRows <- menuOf broken
  mendedSays <- readIORef (ellieProviderNotice broken)
  report ("SETTINGS installed again, then Refresh: " ++ show mendedRows ++ " line=" ++ show mendedSays)
    (mendedRows == threeNames && T.null mendedSays)

  -- the user's own server answers (here: a stand-in), then their list is damaged: her window goes on
  -- naming that one, not the ChatGPT of the built-in list
  let ownPath = dir </> "own" </> "ellie-providers.json"
  createDirectoryIfMissing True (takeDirectory ownPath)
  either fail (Aeson.encodeFile ownPath . withSpare . patched) shipped
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" ownPath
  own <- newEllieState
  writeIORef (ellieAuthProbes own) [ (n, EllieAuthUnverifiable, probedAt) | n <- threeNames ]
  refreshEllieProviderMenu own
  ownConfig <- loadEllieChosenConfig ownPath (ellieUserFileFor ownPath)
  forM_ ownConfig $ \c -> installCompanyProvider own (ellieNoticeForConfig c)
    (CompletionProvider (const (pure (Left ProviderTimeout))))
  ownRows <- menuOf own
  BS.writeFile ownPath "{not json"
  refreshEllieProviderMenu own
  keptRows <- menuOf own
  keptActive <- readIORef (ellieActiveProvider own)
  keptSays <- readIORef (ellieProviderNotice own)
  report ("SETTINGS damaged while another one answers: active=" ++ show keptActive ++ " rows=" ++ show keptRows
          ++ " line=" ++ show keptSays)
    (length ownRows == 4 && keptRows == ownRows && keptActive == "openai" && repair `T.isSuffixOf` keptSays)
  removeFile ownPath
  refreshEllieProviderMenu own
  deletedRows <- menuOf own
  deletedSays <- readIORef (ellieProviderNotice own)
  report ("SETTINGS then the file is deleted: rows=" ++ show deletedRows ++ " line=" ++ show deletedSays)
    (deletedRows == ownRows && deletedSays == missing)
  setEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG" rosterPath

  -- IDS
  let kinds = [CodexOAuth, AnthropicOAuth, GoogleOAuth]
  report ("IDS a switch still saves \"codex\": " ++ show kept) (kept == Just "codex")
  report "IDS provider kinds, list keys, sign-in scripts, tile buttons"
    (map providerKindName kinds == ["codex_oauth", "anthropic_oauth", "google_oauth"]
      && map epeName entries == ["anthropic", "codex", "google"]
      && map Tiles.oauthProviderSetupScript [minBound .. maxBound]
           == ["setup_ellie_oauth.bat", "setup_ellie_claude.bat", "setup_ellie_gemini.bat"]
      && Tiles.oauthProviderWidgetIds == [60400, 60401, 60402])

  -- NEG
  let plants = ["ChatGPT OAuth", "Codex not signed in", "Sign in to Anthropic"] :: [Text]
  report "NEG each old word is found when it is there"
    (map (found oldWords) plants == [["OAuth"], ["Codex"], ["Anthropic"]])

  landed userPath (50 :: Int)
  removeDirectoryRecursive dir
  ok <- readIORef okRef
  if ok
    then putStrLn "ELLIE_NAMES_SELFTEST PASS" >> exitSuccess
    else putStrLn "ELLIE_NAMES_SELFTEST FAIL" >> exitFailure

-- | A switch is written by the viewer's own writer thread: wait for it before the folder goes.
landed :: FilePath -> Int -> IO ()
landed path n = do
  pending <- swPending path
  case pending of
    NotPending -> pure ()
    _ | n <= 0 -> pure ()
      | otherwise -> threadDelay 100000 >> landed path (n - 1)
