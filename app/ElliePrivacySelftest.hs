{-# LANGUAGE OverloadedStrings #-}
-- | [TPV-2e] lane-DEVFIX 2026-12-09 (Envy, ALPHA 6 TPV application). Second Life TPV policy 2.e:
-- no feature may transmit an SL username anywhere except to Linden Lab servers. Before this fix
-- Ellie's nearby.avatars rows carried every nearby avatar's UUID and legacy name (= the
-- username), the owner's included, to the AI provider.
--
-- This selftest renders the EXACT provider payloads -- the codex CLI prompt, the claude / gemini
-- CLI prompt (schema inside), and the OpenAI Responses request body -- of every request a real
-- Ellie turn sends, over a nearby set that includes the owner, and searches them (case-folded)
-- for every name, name token, username form and UUID of that set:
--
--   POS     a real turn (Viewer.Ellie + the gate command surface + a capturing provider):
--           zero hits, and the handles ("you", "avatar N") are in the follow-up payload.
--   NEG     the same follow-up request with the scrub BYPASSED (the raw nearby.avatars rows,
--           built as launchQueryFollowup builds them): the search MUST hit.
--   SCREEN  the owner reads names: the handle reply shows the avatar's name on screen.
--   QC      200 random nearby sets (1-12 avatars, any self index, unresolved names = the UUID)
--           through the same boundary ('providerQueryRows'): POS no hit, NEG hit, SCREEN names.
--
-- Headless, no network. Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode(..), hSetBuffering, stdout)
import Test.QuickCheck

import Viewer.CommandSurface
import Viewer.Ellie (installCompletionProvider, providerQueryRows, submitEllieText, waitEllieIdle)
import Viewer.Ellie.Config (EllieProviderConfig(..), EllieProviderKind(..), ellieCredentialEnv)
import Viewer.Ellie.OpenAI (buildCompletionPrompt, buildCompletionPromptWithSchema, buildOpenAIRequestBody)
import Viewer.Ellie.Types
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState(..), NearbyAvatar(..), newGUIStateWith, newInventoryState)

-- | One nearby avatar: (UUID, the name the viewer holds for it).
type Avatar = (Text, Text)

openAIConfig :: EllieProviderConfig
openAIConfig = EllieProviderConfig
  { epcProvider = OpenAIResponses
  , epcEndpoint = "https://api.openai.com/v1/responses"
  , epcModel = "selftest-model"
  , epcCredentialEnv = ellieCredentialEnv
  , epcResponseTimeoutMs = 30000
  , epcMaxResponseBytes = 262144
  , epcMaxOutputTokens = 512
  }

-- | Every payload a provider can receive for one request: (which, text).
renderAll :: CompletionRequest -> Either String [(String, Text)]
renderAll request = do
  codex <- either (Left . show) Right (buildCompletionPrompt request)
  cli <- either (Left . show) Right (buildCompletionPromptWithSchema request)
  body <- either (Left . show) Right (buildOpenAIRequestBody openAIConfig request)
  pure [ ("codex-cli prompt", codex), ("claude/gemini-cli prompt", cli)
       , ("openai body", TE.decodeUtf8 (BL.toStrict body)) ]

-- | What must never leave, per avatar: the UUID (with and without dashes), the name, each name
-- token of 4+ characters, and the username forms (first.last; first for a Resident).
forbiddenOf :: [Avatar] -> [Text]
forbiddenOf avatars = nub $ concat
  [ [uuid, T.filter (/= '-') uuid, name, T.intercalate "." ws]
    ++ [ w | w <- ws, T.length w >= 4 ]
  | (uuid, name) <- avatars
  , let ws = T.words name ]

-- | The forbidden strings found in a payload (case-folded both sides).
hits :: [Text] -> Text -> [Text]
hits forbidden payload =
  let folded = T.toCaseFold payload
  in [ f | f <- forbidden, not (T.null f), T.toCaseFold f `T.isInfixOf` folded ]

queryResultText :: [[CmdArg]] -> Text
queryResultText rows = TE.decodeUtf8 (BL.toStrict (Aeson.encode rows))

-- | The request with its query results replaced (the follow-up shape launchQueryFollowup sends).
withQueryResult :: CompletionRequest -> Text -> CompletionRequest
withQueryResult request result = request
  { completionHistory =
      [ m | m <- completionHistory request, completionMessageRole m /= CompletionQueryResult ]
      ++ [CompletionMessage CompletionQueryResult result] }

data Harness = Harness { hGui :: GUIState, hSurface :: CommandSurface }

newHarness :: IO Harness
newHarness = do
  gui <- newGUIStateWith PanelSpec.defaultPanelState
  inventory <- newInventoryState
  let surface = mkGateCommandSurface gui inventory
        (const (pure ())) (pure ()) (const (pure ())) (\_ _ _ _ -> pure ())
        (const (pure ())) (const (pure False)) (pure ()) (pure False) (const (pure ()))
  pure (Harness gui surface)

setNearby :: Harness -> [Avatar] -> Int -> IO ()
setNearby h avatars selfIdx = do
  writeIORef (gsNearby (hGui h))
    [ NearbyAvatar uuid name (100 + fromIntegral i) 120 24 | (i, (uuid, name)) <- zip [0 :: Int ..] avatars ]
  writeIORef (gsNearbyYouIdx (hGui h)) selfIdx

rawNearbyRows :: Harness -> IO [[CmdArg]]
rawNearbyRows h = do
  result <- runQuery (hSurface h) "nearby.avatars" []
  case result of
    QueryRows rows -> pure rows
    other -> fail ("nearby.avatars did not answer rows: " ++ show other)

report :: IORef Bool -> String -> Bool -> IO ()
report okRef line ok = do
  putStrLn ("ELLIE_PRIVACY " ++ line ++ " -> " ++ (if ok then "PASS" else "FAIL"))
  unless ok (writeIORef okRef False)

-- The fixed nearby set: two residents, one "Resident" (username = first name), the OWNER at
-- index 2, and one whose name never resolved (the viewer holds the UUID as its name).
fixedSet :: [Avatar]
fixedSet =
  [ ("a1b2c3d4-0000-4000-8000-00000000000a", "Zephyrine Quillfeather")
  , ("b2c3d4e5-1111-4111-8111-00000000000b", "Xorblat")
  , ("c3d4e5f6-2222-4222-8222-00000000000c", "Mordecai Vantablack")
  , ("d4e5f6a7-3333-4333-8333-00000000000d", "d4e5f6a7-3333-4333-8333-00000000000d") ]

fixedSelf :: Int
fixedSelf = 2

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  okRef <- newIORef True
  let forbidden = forbiddenOf fixedSet

  -- POS: a real turn. The provider asks for nearby.avatars, then answers with a handle.
  h <- newHarness
  setNearby h fixedSet fixedSelf
  captured <- newIORef []
  let state = gsEllie (hGui h)
      provider = CompletionProvider $ \request -> do
        modifyIORef' captured (<> [request])
        let answered = [ () | CompletionMessage CompletionQueryResult _ <- completionHistory request ]
        pure . Right $ if null answered
          then ReplyQuery Proposal "Let me look around." (Just (ProposedQuery "nearby.avatars" []))
          else ReplyText Neutral "avatar 1 is closest to you."
  installCompletionProvider state provider
  submitEllieText state "who is nearby"
  settled <- waitEllieIdle (hSurface h) state
  requests <- readIORef captured
  rendered <- forM requests $ \request -> case renderAll request of
    Left err -> do putStrLn ("ELLIE_PRIVACY render error: " ++ err); pure []
    Right rs -> pure rs
  let allRenders = concat rendered
      posHits = [ (which, f) | (which, payload) <- allRenders, f <- hits forbidden payload ]
      followup = case reverse rendered of
        (rs : _) -> map snd rs
        [] -> []
      handlesOut = [ hd | hd <- ["avatar 1", "avatar 2", "avatar 3"]
                        , not (null followup), all (hd `T.isInfixOf`) followup ]
  -- the owner's row leaves as "you" (the rows themselves: inside the payloads the quotes are escaped)
  raw <- rawNearbyRows h
  let selfRows = [ row | row <- snd (providerQueryRows emptyAvatarHandles "nearby.avatars" raw)
                       , CmdText "handle" "you" `elem` row, CmdBool "is_self" True `elem` row ]
  forM_ posHits $ \(which, f) -> putStrLn ("ELLIE_PRIVACY   POS hit in " ++ which ++ ": " ++ T.unpack f)
  report okRef ("POS real turn: settled=" ++ show settled ++ " requests=" ++ show (length requests)
                ++ " renders=" ++ show (length allRenders) ++ " hits=" ++ show (length posHits)
                ++ " handles_out=" ++ show (length handlesOut) ++ "/3 self_as_you=" ++ show (length selfRows))
    (settled && length requests == 2 && length allRenders == 6 && null posHits
      && length handlesOut == 3 && length selfRows == 1)

  -- NEG: the same follow-up request, scrub bypassed (the raw rows, as before the fix).
  let negRenders = case reverse requests of
        (lastRequest : _) -> either (const []) id (renderAll (withQueryResult lastRequest (queryResultText raw)))
        [] -> []
      negHits = [ (which, f) | (which, payload) <- negRenders, f <- hits forbidden payload ]
      everyRenderHit = not (null negRenders) && all (\(_, payload) -> not (null (hits forbidden payload))) negRenders
  report okRef ("NEG scrub bypassed: renders=" ++ show (length negRenders) ++ " hits=" ++ show (length negHits)
                ++ " (must be > 0 in every render)")
    everyRenderHit

  -- SCREEN: the owner reads the name; the kept text is the handle text.
  shownHandles <- readIORef (ellieAvatarHandles state)
  answer <- readIORef (ellieResult state)
  let shown = displayWithAvatarNames shownHandles answer
  putStrLn ("ELLIE_PRIVACY   kept: " ++ show answer ++ "   shown: " ++ show shown)
  report okRef "SCREEN handle reply shows the name"
    (answer == "avatar 1 is closest to you." && shown == "Zephyrine Quillfeather is closest to you.")

  -- QC: random nearby sets through the same boundary.
  qh <- newHarness
  baseRequest <- case requests of
    (r : _) -> pure r
    [] -> pure CompletionRequest
      { completionRequestId = RequestId 1, completionConversation = ConversationId 1
      , completionOwnerText = "who is nearby", completionHistory = []
      , completionRegistryJSON = describeProviderRegistryJSON }
  result <- quickCheckWithResult stdArgs { maxSuccess = 200, chatty = False } $
    forAll genSet $ \(avatars, selfIdx) -> ioProperty $ do
      setNearby qh avatars selfIdx
      rows <- rawNearbyRows qh
      let (handles, outRows) = providerQueryRows emptyAvatarHandles "nearby.avatars" rows
          forb = forbiddenOf avatars
          posR = renderAll (withQueryResult baseRequest (queryResultText outRows))
          negR = renderAll (withQueryResult baseRequest (queryResultText rows))
          posOk = either (const False) (all (\(_, p) -> null (hits forb p))) posR
          negOk = either (const False) (all (\(_, p) -> not (null (hits forb p)))) negR
          others = [ a | (i, a) <- zip [0 :: Int ..] avatars, i /= selfIdx ]
          -- first sight numbers the non-self rows 1, 2, ... in row order (a repeated UUID keeps its number)
          screenOk = and [ displayWithAvatarNames handles (avatarHandleText n) == name
                         | (n, (_, name)) <- zip [1 ..] (nubByFst others) ]
      pure (counterexample (show (avatars, selfIdx, posR, negR)) (posOk && negOk && screenOk))
  report okRef ("QC 200 random nearby sets (POS no hit, NEG hit, SCREEN names back): "
                ++ (if isSuccess result then "200/200" else "counterexample above"))
    (isSuccess result)

  ok <- readIORef okRef
  if ok
    then do putStrLn "ELLIE_PRIVACY_SELFTEST PASS"; exitSuccess
    else do putStrLn "ELLIE_PRIVACY_SELFTEST FAIL"; exitFailure

nubByFst :: [Avatar] -> [Avatar]
nubByFst = go []
  where
    go _ [] = []
    go seen ((u, n) : rest)
      | T.toLower u `elem` seen = go seen rest
      | otherwise = (u, n) : go (T.toLower u : seen) rest

-- | 1-12 avatars, any self index; names: "First Last", a Resident's "First", or (1 in 7) the UUID
-- (a name that never resolved). Tokens start with "Qz" so no static prompt text can contain one.
genSet :: Gen ([Avatar], Int)
genSet = do
  n <- choose (1, 12)
  avatars <- vectorOf n genAvatar
  selfIdx <- choose (0, n - 1)
  pure (avatars, selfIdx)
  where
    genAvatar = do
      uuid <- genUUID
      firstName <- genToken
      lastName <- genToken
      kind <- choose (0 :: Int, 6)
      let name = case kind of
            0 -> uuid
            1 -> firstName
            _ -> firstName <> " " <> lastName
      pure (uuid, name)
    genToken = do
      k <- choose (5, 9)
      rest <- vectorOf k (elements ['a' .. 'z'])
      pure (T.pack ("Qz" ++ rest))
    genUUID = do
      groups <- mapM (\k -> vectorOf k (elements "0123456789abcdef")) [8, 4, 4, 4, 12]
      pure (T.intercalate "-" (map T.pack groups))
