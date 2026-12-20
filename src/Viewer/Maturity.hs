{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
-- | [MATURITY] Duet 139 (2026-12-17): "Content I want to see: General / Moderate / Adult" in Preferences > Privacy.
--
-- Until now a person who wanted Moderate or Adult content had to open another viewer to change the setting (it is on
-- the site's known-problems list). It is an account setting held by the grid, so OpenGirl only shows it and asks the
-- grid to change it, the way the Second Life Viewer does (secondlife/viewer 6ecec63):
--
--   * After login: @agent_access_max@ is what the account MAY see, @agent_region_access@ is the account's setting
--     ("always <= agent_access_max"), first letter 'A' / 'M' / 'P' (llstartup.cpp:3958-3972; letters
--     llagentaccess.cpp:136-151).
--   * A change: POST {access_prefs: {max: "PG" | "M" | "A"}} to the region's @UpdateAgentInformation@ capability
--     (llagent.cpp:2940-2970, short codes llviewerregion.cpp:1022-1039; the cap is requested in the seed list,
--     llviewerregion.cpp:3382).
--   * The answer: access_prefs.max of the reply, trimmed, is the value the grid now holds (llagent.cpp:2976-3004,
--     llviewerregion.cpp:1042-1064). When it is not the value asked for, the viewer tells the person
--     (notification MaturityChangeError, llagent.cpp:2885-2925) and shows the grid's value.
--   * Who may pick what: an Adult account any value, a Moderate account General or Moderate, otherwise General
--     (canSetMaturity, llagentaccess.cpp:172-182); the viewer refuses the rest before sending (validateMaturity,
--     llagent.cpp:3093-3096).
--
-- Never changes the setting unless the person picks a value different from the one the grid holds. The Second
-- Life Viewer re-sends up to 3 times when the answer differs from the request (llagent.cpp:2837-2848); OpenGirl does
-- not: a different answer is the grid saying no, and one plain line says so.
--
-- A relog while a change is on its way: each login gets a new generation ('maturityNextLogin'), the POST worker
-- carries the one it was sent under, and an answer from an earlier login is dropped ('maturityApplyReply'), so it can
-- never show as the new account's setting (Envy 12-18).
--
-- PIN_RENDER: 'maturityRows' (the Preferences render) and 'maturityOnEvents' (the event tail) run on the render
-- thread; the POST runs on its own thread and writes only 'maturityStateRef'.
module Viewer.Maturity
  ( -- * Values
    Maturity (..)
  , maturityShort
  , maturityLabel
  , maturityIndex
  , maturityFromLoginText
  , maturityChoosable
    -- * The request and the answer
  , maturityCapName
  , maturityRequestXml
  , MaturityReply (..)
  , parseMaturityReply
  , maturityReplyLine
  , maturityReplyIsError
    -- * State and a pick
  , MaturityState (..)
  , maturityUnknown
  , maturityFromLogin
  , maturityNextLogin
  , maturityApplyReply
  , MaturityPick (..)
  , maturityPick
    -- * The live wiring
  , maturityWidgetId
  , noteLoginMaturity
  , maturityRows
  , maturityOnEvents
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, void)
import Data.Char (isSpace)
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.LLSD (LLSD (..))
import LLCommon.LLSDSerialize (deserialize, serializeXML)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- | The grid's three content ratings, in rising order (SIM_ACCESS_PG 13 / MATURE 21 / ADULT 42,
-- indra_constants.h:161-166).
data Maturity = MatGeneral | MatModerate | MatAdult
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The short code on the wire (llviewerregion.cpp:1022-1039).
maturityShort :: Maturity -> String
maturityShort m = case m of
  MatGeneral  -> "PG"
  MatModerate -> "M"
  MatAdult    -> "A"
{-# INLINE maturityShort #-}

-- | The word the person reads.
maturityLabel :: Maturity -> Text
maturityLabel m = case m of
  MatGeneral  -> "General"
  MatModerate -> "Moderate"
  MatAdult    -> "Adult"
{-# INLINE maturityLabel #-}

-- | Combo index (General 0, Moderate 1, Adult 2).
maturityIndex :: Maturity -> Int
maturityIndex = fromEnum
{-# INLINE maturityIndex #-}

-- | A login reply field: its first letter decides (llagentaccess.cpp:136-151). Empty or unknown = Nothing.
maturityFromLoginText :: String -> Maybe Maturity
maturityFromLoginText s = case dropWhile isSpace s of
  ('A' : _) -> Just MatAdult
  ('M' : _) -> Just MatModerate
  ('P' : _) -> Just MatGeneral
  _         -> Nothing
{-# INLINE maturityFromLoginText #-}

-- | May an account whose limit is @lim@ (agent_access_max) pick @m@? canSetMaturity (llagentaccess.cpp:172-182).
-- An unknown limit leaves the decision to the grid.
maturityChoosable :: Maybe Maturity -> Maturity -> Bool
maturityChoosable lim m = case lim of
  Nothing -> True
  Just l  -> m <= l
{-# INLINE maturityChoosable #-}

-- | The region capability the change goes to (llagent.cpp:2965).
maturityCapName :: String
maturityCapName = "UpdateAgentInformation"
{-# INLINE maturityCapName #-}

-- | The POST body: {access_prefs: {max: <short code>}} as LLSD XML (llagent.cpp:2958-2962).
maturityRequestXml :: Maturity -> BS.ByteString
maturityRequestXml m = serializeXML $ LLSDMap $ Map.singleton "access_prefs" $
  LLSDMap (Map.singleton "max" (LLSDString (maturityShort m)))
{-# INLINE maturityRequestXml #-}

-- | What the grid said to a change.
data MaturityReply
  = MaturityApplied !Maturity                    -- ^ the grid now holds the value asked for
  | MaturityRefused !Maturity !(Maybe Maturity)  -- ^ asked for, the value the grid holds instead (Nothing = unknown)
  | MaturityFailed !String                       -- ^ no usable answer (HTTP status, a body that is not the reply)
  deriving (Eq, Show)

-- | Parse the answer to a change to @asked@: HTTP status and body. Pure.
parseMaturityReply :: Maturity -> Int -> BS.ByteString -> MaturityReply
parseMaturityReply asked status body
  | status < 200 || status >= 300 = MaturityFailed ("HTTP " ++ show status)
  | otherwise = case deserialize (stripXmlDecl body) of
      Left _ -> MaturityFailed "the answer was not readable"
      Right (LLSDMap top) -> case Map.lookup "access_prefs" top of
        Just (LLSDMap ap) -> case Map.lookup "max" ap of
          Just (LLSDString s) ->
            let got = shortToMaturity (trim s)
            in if got == Just asked then MaturityApplied asked else MaturityRefused asked got
          _ -> MaturityFailed "the answer had no access_prefs.max"
        _ -> MaturityFailed "the answer had no access_prefs"
      Right _ -> MaturityFailed "the answer was not a map"
  where
    -- The caps server starts its answer with <?xml ...?>, which our LLSD reader does not take (the same strip as
    -- Viewer.Inventory.stripXmlDecl).
    stripXmlDecl b
      | BS8.isPrefixOf "<?xml" b = BS8.dropWhile isSpace (BS8.drop 1 (BS8.dropWhile (/= '>') b))
      | otherwise = BS8.dropWhile isSpace b
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    -- shortStringToAccess (llviewerregion.cpp:1042-1064): anything else is SIM_ACCESS_MIN (unknown).
    shortToMaturity s = case s of
      "PG" -> Just MatGeneral
      "M"  -> Just MatModerate
      "A"  -> Just MatAdult
      _    -> Nothing

-- | The one line the person reads under the control.
maturityReplyLine :: MaturityReply -> Text
maturityReplyLine r = case r of
  MaturityApplied m -> "Saved: you now see " <> maturityLabel m <> " content."
  MaturityRefused asked (Just kept) ->
    "The grid did not allow " <> maturityLabel asked <> " for this account; your setting stays "
      <> maturityLabel kept <> "."
  MaturityRefused asked Nothing ->
    "The grid did not allow " <> maturityLabel asked <> " for this account."
  MaturityFailed why ->
    "Could not change the setting (" <> T.pack why <> "); it is unchanged."

maturityReplyIsError :: MaturityReply -> Bool
maturityReplyIsError r = case r of
  MaturityApplied _ -> False
  _                 -> True
{-# INLINE maturityReplyIsError #-}

-- | What OpenGirl knows of the account's setting.
data MaturityState = MaturityState
  { msMax     :: !(Maybe Maturity)       -- ^ agent_access_max: the most the account may see
  , msCurrent :: !(Maybe Maturity)       -- ^ the setting as the grid last said (login, then each answer)
  , msPending :: !(Maybe Maturity)       -- ^ a change on its way
  , msNote    :: !(Maybe (Text, Bool))   -- ^ the last outcome line, and whether it is an error
  , msGen     :: !Int                    -- ^ which login this state belongs to ('maturityNextLogin')
  } deriving (Eq, Show)

maturityUnknown :: MaturityState
maturityUnknown = MaturityState Nothing Nothing Nothing Nothing 0

-- | From the login reply's agent_access_max and agent_region_access (llstartup.cpp:3958-3972). The setting is
-- held at or under the limit, as setMaturity does (llagentaccess.cpp:153-170).
maturityFromLogin :: Maybe String -> Maybe String -> MaturityState
maturityFromLogin accessMax regionAccess =
  let lim = accessMax >>= maturityFromLoginText
      cur = regionAccess >>= maturityFromLoginText
      held = case (lim, cur) of
        (Just l, Just c) -> Just (min l c)
        _                -> cur
  in maturityUnknown { msMax = lim, msCurrent = held }

-- | The state after a login, from the state before it and the login reply's two fields. Each login gets a new
-- generation, so an answer still on its way from an earlier login can be told apart ('maturityApplyReply').
maturityNextLogin :: MaturityState -> Maybe String -> Maybe String -> MaturityState
maturityNextLogin old accessMax regionAccess =
  (maturityFromLogin accessMax regionAccess) { msGen = msGen old + 1 }

-- | The grid's answer to a change asked for during login @gen@, applied to the state @s@. An answer from an earlier
-- login (a relog while the POST was on its way, possibly as another account) changes nothing: it is about that
-- login's account, and the new login's value came from the grid at login (Envy 12-18).
maturityApplyReply :: Int -> MaturityReply -> MaturityState -> MaturityState
maturityApplyReply gen reply s
  | gen /= msGen s = s
  | otherwise =
      s { msPending = Nothing
        , msCurrent = case reply of
            MaturityApplied v          -> Just v
            MaturityRefused _ (Just v) -> Just v
            _                          -> msCurrent s
        , msNote = Just (maturityReplyLine reply, maturityReplyIsError reply) }

-- | What a pick of combo index @i@ does.
data MaturityPick
  = PickNothing         -- ^ the same value, nothing known yet, a change already on its way, or no such index
  | PickSend !Maturity  -- ^ ask the grid for this value
  | PickRefuse !Text    -- ^ this account may not choose it; nothing is sent
  deriving (Eq, Show)

maturityPick :: MaturityState -> Int -> MaturityPick
maturityPick st i
  | i < 0 || i > fromEnum (maxBound :: Maturity) = PickNothing
  | otherwise = case (msCurrent st, msPending st) of
      (Nothing, _)      -> PickNothing
      (_, Just _)       -> PickNothing
      (Just cur, Nothing)
        | new == cur -> PickNothing
        | not (maturityChoosable (msMax st) new) ->
            PickRefuse ("This account may not choose " <> maturityLabel new <> " (the grid allows up to "
                        <> maybe "?" maturityLabel (msMax st) <> "); your setting stays " <> maturityLabel cur <> ".")
        | otherwise -> PickSend new
  where new = toEnum i

-- ---------------------------------------------------------------------------------------------------------------
-- Live wiring

-- | The combo's id: next to the update checkbox (19770) and the first-run card (19771-19774); 19780 had no other
-- user at 957f2e6da.
maturityWidgetId :: Word32
maturityWidgetId = 19780
{-# INLINE maturityWidgetId #-}

maturityStateRef :: IORef MaturityState
maturityStateRef = unsafePerformIO (newIORef maturityUnknown)
{-# NOINLINE maturityStateRef #-}

-- | Called from the login reply parse (Viewer.Login.parseSuccessResponse) with the two fields.
noteLoginMaturity :: Maybe String -> Maybe String -> IO ()
noteLoginMaturity accessMax regionAccess = do
  st <- atomicModifyIORef' maturityStateRef $ \old ->
    let new = maturityNextLogin old accessMax regionAccess in (new, new)
  putStrLn ("[MATURITY] login: may see " ++ maybe "?" show (msMax st) ++ ", setting " ++ maybe "?" show (msCurrent st))
  hFlush stdout

-- | The Privacy tab's rows. PIN_RENDER; one IORef read.
maturityRows :: IO [UICmd]
maturityRows = do
  st <- readIORef maturityStateRef
  let wid = maturityWidgetId
      shown = maybe 0 maturityIndex (msCurrent st)
      preview = maybe "Shown after you log in" maturityLabel (msCurrent st)
      item m = ComboItem wid (maturityLabel m <> lockNote m) (maturityIndex m) (Just m == msCurrent st)
      lockNote m = if maturityChoosable (msMax st) m then "" else " (not allowed for this account)"
      note = case (msPending st, msNote st) of
        (Just m, _) -> [ColorText ("  Asking the grid for " <> maturityLabel m <> "...") 0.5 0.5 0.5]
        (_, Just (t, True)) -> [ColorText ("  " <> t) 1.0 0.7 0.25]
        (_, Just (t, False)) -> [ColorText ("  " <> t) 0.5 0.5 0.5]
        _ -> []
  pure $ [ UIText "Content I want to see"
         , ComboBeginPreview wid preview shown
         ] ++ (case msCurrent st of
                 Nothing -> []
                 Just _  -> map item [minBound .. maxBound]) ++
         [ ComboEnd
         , ColorText "  An account setting held by the grid; it applies in every viewer." 0.5 0.5 0.5
         ] ++ note
{-# INLINE maturityRows #-}

-- | PIN_RENDER, beside the other Preferences handlers: a pick of a new value POSTs it on its own thread.
maturityOnEvents :: HC.Manager -> IORef (Map.Map String String) -> [UIEvent] -> IO ()
maturityOnEvents mgr capsRef evs = forM_ [ i | ComboSelected w i <- evs, w == maturityWidgetId ] $ \i -> do
  st <- readIORef maturityStateRef
  case maturityPick st i of
    PickNothing -> pure ()
    PickRefuse line -> do
      atomicModifyIORef' maturityStateRef (\s -> (s { msNote = Just (line, True) }, ()))
      putStrLn ("[MATURITY] refused here, nothing sent: " ++ T.unpack line)
      hFlush stdout
    PickSend m -> do
      caps <- readIORef capsRef
      case Map.lookup maturityCapName caps of
        Nothing -> do
          let line = "This region did not give OpenGirl the capability to change it; nothing was sent." :: Text
          atomicModifyIORef' maturityStateRef (\s -> (s { msNote = Just (line, True) }, ()))
          putStrLn "[MATURITY] no UpdateAgentInformation capability; nothing sent"
          hFlush stdout
        Just url -> do
          gen <- atomicModifyIORef' maturityStateRef (\s -> (s { msPending = Just m, msNote = Nothing }, msGen s))
          putStrLn ("[MATURITY] asking the grid for " ++ show m ++ " (user, Preferences > Privacy)")
          hFlush stdout
          void $ forkIO $ do
            reply <- postChange mgr url m
            current <- atomicModifyIORef' maturityStateRef (\s -> (maturityApplyReply gen reply s, msGen s == gen))
            putStrLn ("[MATURITY] grid answered: " ++ show reply
                      ++ (if current then "" else " (dropped: sent before the last login)"))
            hFlush stdout

-- | One POST; the cap URL never reaches the log.
postChange :: HC.Manager -> String -> Maturity -> IO MaturityReply
postChange mgr url m = do
  r <- try $ do
    req0 <- HC.parseRequest url
    let req = req0
          { HC.method = "POST"
          , HC.requestBody = HC.RequestBodyBS (maturityRequestXml m)
          , HC.requestHeaders = [ ("Content-Type", "application/llsd+xml"), ("Accept", "application/llsd+xml") ]
          , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
          }
    HC.httpLbs req mgr
  pure $ case r of
    Left (_ :: SomeException) -> MaturityFailed "the request did not reach the grid"
    Right resp -> parseMaturityReply m (HT.statusCode (HC.responseStatus resp)) (LBS.toStrict (HC.responseBody resp))
