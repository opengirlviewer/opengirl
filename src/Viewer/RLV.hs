{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | RLV @-command parser and protocol handler.
-- Parses Restrained Love Viewer commands arriving as IMs on channel 42,
-- dispatches to RLVState for restriction tracking, and handles responses.
--
-- RLV Protocol:
--   Commands arrive as IMs from in-world objects on channel 42 (not regular chat).
--   Format: @command1:option1=action,@command2=action (comma-separated)
--   Actions: y (enable), n (disable/restrict), add (add exception),
--            rem (remove exception), force (force action)
--   Version query: @version=0 -> reply on channel with version string
module Viewer.RLV
  ( -- * Command types
    RLVCommand(..)
  , RLVAction(..)
  , RLVParseResult(..)
    -- * Parsing
  , parseRLVMessage
  , parseRLVCommand
    -- * Front door (which chat lines are RLV commands)
  , rlvIsCommandChat
  , rlvHideFromChat
    -- * Processing
  , processRLVMessage
  , processRLVCommand
    -- * Channel
  , rlvChannel
    -- * Known commands
  , rlvKnownCommands
  , rlvCommandDescription
    -- * Reply formatting
  , rlvBlacklistAnswer
  , formatRLVReply
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.IORef
import Data.Char (isAlphaNum, isSpace)
import Control.Monad (when)
import Data.List (sortOn)
import System.IO (hFlush, stdout)

import Viewer.RLVState
import Viewer.RLVLocks (rlvAttachPointByName, rlvGetAttachReply, rlvUuidText, rlvOutfitLayerByName
                       , rlvGetOutfitReply, rlvForceSitBlockedBy, rlvLiveRestrictions)
import Data.Time.Clock (getCurrentTime)

-- | The RLV relay channel (chat channel 42 for script-to-viewer communication).
{-# INLINE rlvChannel #-}
rlvChannel :: Int
rlvChannel = 42

-- | A parsed RLV command.
data RLVCommand = RLVCommand
  { rcCommand :: !Text      -- ^ Command name (lowercase, e.g. "tploc")
  , rcOption  :: !Text      -- ^ Optional parameter (e.g., UUID for exceptions, empty if none)
  , rcAction  :: !RLVAction -- ^ The action to perform
  } deriving (Show, Eq)

-- | RLV action types.
data RLVAction
  = RLVEnable       -- ^ =y — enable/allow (remove restriction)
  | RLVDisable      -- ^ =n — disable/restrict
  | RLVAdd          -- ^ =add — add exception
  | RLVRemove       -- ^ =rem — remove exception
  | RLVForce        -- ^ =force — force an action (e.g., force sit, force TP)
  | RLVQuery !Int   -- ^ =<n> — query/version check; Int is the reply chat channel
  | RLVClear !Text  -- ^ @clear / @clear=<string> — only for the command "clear";
                    --   the Text is the string after '=' as sent (empty for bare @clear)
  deriving (Show, Eq)

-- | Result of parsing a complete RLV message (which may contain multiple commands).
data RLVParseResult
  = RLVParsed [RLVCommand]  -- ^ Successfully parsed one or more commands
  | RLVNotRLV               -- ^ Message does not start with @ — not an RLV command
  | RLVParseError Text      -- ^ Parse error with description
  deriving (Show, Eq)

-- | Parse a full RLV message (may contain comma-separated commands).
-- Example: "@tploc=n,chatshout=n,shownames=n"
{-# INLINE parseRLVMessage #-}
parseRLVMessage :: Text -> RLVParseResult
parseRLVMessage msg
  | T.null stripped = RLVNotRLV
  | T.head stripped /= '@' = RLVNotRLV
  | otherwise =
      let parts = map withAt (T.splitOn "," stripped)
          parsed = map parseRLVCommand parts
          errors = [e | Left e <- parsed]
          cmds   = [c | Right c <- parsed]
      in if null cmds && not (null errors)
         then RLVParseError (T.intercalate "; " errors)
         else if null cmds
         then RLVNotRLV
         else RLVParsed cmds
  where
    stripped = T.strip msg
    -- The spec's general format has ONE '@', at the start: "@tploc=n,fly=n".
    -- Later commands carry no '@', and parseRLVCommand wants one, so every
    -- command after the first comma used to be dropped. Give each part its '@'
    -- (the per-command "@a=n,@b=n" form still parses the same).
    withAt p = let p' = T.strip p
               in if T.null p' || T.head p' == '@' then p' else T.cons '@' p'

-- | Parse a single RLV command string.
-- Format: @command[:option]=action
-- Examples: "@tploc=n", "@sendim:uuid=add", "@version=0"
{-# INLINE parseRLVCommand #-}
parseRLVCommand :: Text -> Either Text RLVCommand
parseRLVCommand t
  | T.null stripped = Left "empty command"
  | T.head stripped /= '@' = Left ("not an RLV command: " <> stripped)
  | otherwise =
      let withoutAt = T.tail stripped
      in case T.breakOn "=" withoutAt of
           -- "clear" is the one command that may come without '=' (@clear), and
           -- whatever follows '=' is its filter string, not y/n/add/rem/force/number.
           (cmdPart, eqRest)
             | T.toLower cmdPart == "clear" ->
                 Right RLVCommand { rcCommand = "clear", rcOption = T.empty
                                  , rcAction = RLVClear (T.drop 1 eqRest) }
           (_, rest) | T.null rest -> Left ("missing action in: " <> stripped)
           (cmdPart, eqRest) ->
             let actionStr = T.toLower (T.tail eqRest)  -- after the '='
                 action = parseAction actionStr
                 (cmd, option) = case T.breakOn ":" cmdPart of
                   (c, rest) | T.null rest -> (T.toLower c, T.empty)
                   (c, colonRest) -> (T.toLower c, T.tail colonRest)
             in case action of
                  Nothing -> Left ("unknown action '" <> actionStr <> "' in: " <> stripped)
                  Just a  -> Right RLVCommand
                    { rcCommand = cmd
                    , rcOption  = option
                    , rcAction  = a
                    }
  where
    stripped = T.strip t

-- | Parse an RLV action string.
parseAction :: Text -> Maybe RLVAction
parseAction "y"     = Just RLVEnable
parseAction "n"     = Just RLVDisable
parseAction "add"   = Just RLVAdd
parseAction "rem"   = Just RLVRemove
parseAction "force" = Just RLVForce
-- [RLV-CHANNEL] A number = a question, and the chat channel of its answer: only a number of 32 bits, the packet's size, is one.
parseAction s       = case reads (T.unpack s) :: [(Integer, String)] of
                        [(n, "")] | n >= -2147483648 && n <= 2147483647 -> Just (RLVQuery (fromInteger n))
                        _         -> Nothing

-- | The RLV front door: a chat line is an RLV command iff it is owner-say
-- (wire ChatType 8, CHAT_TYPE_OWNER) from an object (sourceType 2,
-- CHAT_SOURCE_OBJECT) and its text starts with '@'. No trimming. This is the
-- one predicate both the RLV dispatch and the local-chat filter use, so they
-- cannot drift apart. Args are in the chat callback's order (chatType, sourceType).
{-# INLINE rlvIsCommandChat #-}
rlvIsCommandChat :: Int -> Int -> String -> Bool
rlvIsCommandChat chatType sourceType message =
  chatType == 8 && sourceType == 2 && take 1 message == "@"

-- | Keep an RLV command line out of local chat: only while RLV is on (the line
-- is then processed instead). With RLV off the user sees what objects try to do.
{-# INLINE rlvHideFromChat #-}
rlvHideFromChat :: Bool -> Int -> Int -> String -> Bool
rlvHideFromChat rlvOn chatType sourceType message =
  rlvOn && rlvIsCommandChat chatType sourceType message

-- | Process a complete RLV message string.
-- Returns a list of reply strings to send back (e.g., version response).
{-# INLINE processRLVMessage #-}
processRLVMessage :: RLVStateData -> Text -> Text -> Text -> IO [Text]
processRLVMessage st msg sourceUUID sourceName = do
  enabled <- readIORef (rlvEnabled st)
  if not enabled then return []
  else case parseRLVMessage msg of
    RLVNotRLV     -> return []
    RLVParseError _ -> return []
    RLVParsed cmds -> do
      replies <- mapM (\c -> processRLVCommand st c sourceUUID sourceName) cmds
      return (concat replies)

-- | Is this =add / =rem stored? It needs an option, except @emote=add / =rem
-- (an exception with no option; meaning from memory of the public RLV API).
{-# INLINE rlvKeepsException #-}
rlvKeepsException :: RLVCommand -> Bool
rlvKeepsException cmd = not (T.null (rcOption cmd)) || rcCommand cmd == "emote"

-- | Process a single parsed RLV command.
-- Returns reply strings if any (e.g., version response).
{-# INLINE processRLVCommand #-}
processRLVCommand :: RLVStateData -> RLVCommand -> Text -> Text -> IO [Text]
processRLVCommand st cmd sourceUUID sourceName = do
  case rcAction cmd of
    RLVDisable -> do
      -- =n means restrict; the key is (command, option, source object)
      rlvAddRestriction st (rcCommand cmd) (rcOption cmd) sourceUUID sourceName 0 Nothing
      return []

    RLVEnable -> do
      -- =y removes that restriction: same command, same option, same source
      rlvRemoveRestriction st (rcCommand cmd) (rcOption cmd) sourceUUID
      return []

    RLVAdd -> do
      -- =add means add an exception. Bare =add is kept only for "emote" (job 9):
      -- the other bare =add commands still have no meaning here.
      when (rlvKeepsException cmd) $
        rlvAddException st (rcCommand cmd) (rcOption cmd) sourceUUID
      return []

    RLVRemove -> do
      -- =rem means remove an exception
      when (rlvKeepsException cmd) $
        rlvRemoveException st (rcCommand cmd) (rcOption cmd) sourceUUID
      return []

    RLVClear filt -> do
      -- @clear: everything this object set; @clear=<s>: its restrictions and
      -- exceptions whose "name" / "name:option" contains <s> (rlvClearFrom).
      rlvClearFrom st sourceUUID filt
      return []

    RLVForce -> do
      -- =force means perform action immediately
      handleForceCommand st cmd sourceUUID sourceName
      return []

    RLVQuery chan -> do
      -- Query command — e.g., @version=2222, @getoutfit=2223. `chan` is the chat
      -- channel the object listens on for our reply.
      handleQueryCommand st cmd chan sourceUUID

-- | Handle forced commands (=force). Reads the late-published 'RLVActions'
-- bundle (Nothing before OpenGirl wires it, e.g. very early boot) and routes
-- each force verb to the matching viewer action. sit/unsit/tpto are LIVE;
-- attach/detach/remoutfit/setenv/setdebug are staged (logged, not yet enforced —
-- they need inventory path/layer resolution or an env/debug registry).
handleForceCommand :: RLVStateData -> RLVCommand -> Text -> Text -> IO ()
handleForceCommand st cmd sourceUUID _sourceName = do
  mActs <- readIORef (rlvActions st)
  case mActs of
    Nothing   -> logForce "actions not wired yet"
    Just acts -> case rcCommand cmd of
      "sit"
        | T.null (rcOption cmd) -> logForce "sit with no target UUID"
        | otherwise             -> do
            -- B2: discarded under @sit=n, @unsit=n, or @sittp with the seat out of
            -- reach (spec; 'rlvForceSitBlockedBy'). The distance is read only
            -- when a @sittp is live.
            now <- getCurrentTime
            store <- readIORef (rlvRestrictions st)
            let rs = rlvLiveRestrictions now store
                seat = rlvUuidText (rcOption cmd)
            dist <- if any ((== "sittp") . rrCommand) rs then rlvaSeatDistance acts seat
                                                         else pure Nothing
            case rlvForceSitBlockedBy rs dist of
              Just why -> logForce ("discarded: " <> T.unpack why)
              Nothing  -> rlvaForceSit acts (rcOption cmd)
      "unsit" -> do
        -- @unsit=force is refused while @unsit=n is active (RLV rule).
        locked <- rlvIsRestricted st "unsit"
        if locked then logForce "unsit blocked by @unsit=n"
                  else rlvaUnsit acts
      "tpto"          -> handleForceTpto acts (rcOption cmd)
      -- NB: the *over variants request ADD (keep existing point occupant); we
      -- attach in the sim's default (replace-on-point) mode for now, so over ==
      -- non-over here. Threading the ADD bit through silentWear is a follow-up.
      "attach"        -> attachPath acts False (rcOption cmd)
      "attachover"    -> attachPath acts False (rcOption cmd)
      "attachall"     -> attachPath acts True  (rcOption cmd)
      "attachallover" -> attachPath acts True  (rcOption cmd)
      -- @detach:<point>=force / @remattach:<point or uuid>=force (spec: the
      -- option names an attach point; remattach also takes a UUID). Anything
      -- else is still read as an #RLV folder path. Each target goes through
      -- the lock check at the inventory choke point (a locked one is discarded).
      "detach"        -> detachSel acts False (rcOption cmd)
      "detachall"     -> detachSel acts True  (rcOption cmd)
      "remattach"     -> detachSel acts False (rcOption cmd)
      "detachme"      -> do
        -- @detachme=force: the object that says it detaches itself.
        worn <- rlvaWornAtts acts
        mroot <- rlvaRootOf acts (rlvUuidText sourceUUID)
        let root = maybe (rlvUuidText sourceUUID) rlvUuidText mroot
        case [ rwaItem w | w <- worn, rwaRoot w == root, not (T.null (rwaItem w)) ] of
          []    -> logForce "issuing object is not a worn attachment we can place"
          items -> rlvaDetachItems acts items
      "remoutfit"
        -- bare @remoutfit=force strips all worn clothing (bodypart-safe);
        -- @remoutfit:<layer> needs wearable-subtype tracking we don't have.
        | T.null (rcOption cmd) -> rlvaRemOutfit acts
        | otherwise             -> logForce "per-layer @remoutfit staged (needs wearable-type); bare @remoutfit=force works"
      "setenv"        -> logForce "setenv not yet enforced (staged)"
      "setdebug"      -> logForce "setdebug not yet enforced (staged)"
      other           -> logForce ("unhandled force verb: " <> T.unpack other)
  where
    logForce msg = do
      putStrLn $ "[RLV] force @" ++ T.unpack (rcCommand cmd) ++ ": " ++ msg
      hFlush stdout
    -- @attach with an empty path means "the issuing object's own folder", which
    -- we can't resolve here — skip rather than guess. A real path is confined
    -- under the shared #RLV folder by the bundle closure.
    attachPath acts' recurse path
      | T.null (T.strip path) = logForce "empty path not supported (needs a #RLV folder path)"
      | otherwise             = rlvaAttachPath acts' recurse path
    -- @detach with an empty option means "detach the issuing object" — we can't
    -- map object->inventory-item, and must NOT resolve empty to the #RLV root
    -- (that would detach everything). Skip. A real path detaches only worn
    -- objects under that #RLV folder.
    -- B2: a bare @detach=force / @remattach=force ("If part is not specified,
    -- removes everything", spec) and the form with an attachment point take off
    -- nothing for now. The spec promises that a thing with "nostrip" in its name,
    -- or in the name of its folder, stays on, and nobody looks for that word yet:
    -- a mesh body would come off by surprise. When it is looked for: every worn
    -- attachment (on that point) from rlvaWornAtts, never the #RLV root, through
    -- rlvaDetachItems, whose E2 forced lock gate leaves a locked one on.
    -- @detachall with no path is a folder command and stays a no-op.
    detachSel acts' recurse path
      | T.null (T.strip path), not recurse =
          logForce "bare form: not carried out, \"nostrip\" is not supported yet"
      | T.null (T.strip path) = logForce "bare form of a folder command (needs a #RLV folder path)"
      | Just _ <- rlvAttachPointByName path =
          logForce ("point " <> T.unpack path <> ": not carried out, \"nostrip\" is not supported yet")
      | rcCommand cmd == "remattach", isUuidText path = do
          worn <- rlvaWornAtts acts'
          mroot <- rlvaRootOf acts' (rlvUuidText path)
          let root = maybe (rlvUuidText path) rlvUuidText mroot
          case [ rwaItem w | w <- worn, rwaRoot w == root, not (T.null (rwaItem w)) ] of
            []    -> logForce "no worn attachment with that UUID"
            items -> rlvaDetachItems acts' items
      | otherwise             = rlvaDetachPath acts' recurse path

-- | 36-character dashed UUID text (8-4-4-4-12 hex).
isUuidText :: Text -> Bool
isUuidText t =
  let s = T.strip t
  in T.length s == 36
     && map T.length (T.splitOn "-" s) == [8, 4, 4, 4, 12]
     && T.all (\c -> c == '-' || c `elem` ("0123456789abcdefABCDEF" :: String)) s

-- | Parse and dispatch @tpto=force. Global form X/Y/Z (grid-global metres) is
-- LIVE; the region-name form (region/x/y/z) is staged. Optional ';<lookat>'
-- suffix is stripped and ignored for now.
handleForceTpto :: RLVActions -> Text -> IO ()
handleForceTpto acts opt =
  case parts of
    [xs, ys, zs]
      | Just gx <- parseD xs, Just gy <- parseD ys, Just gz <- parseD zs
      , gx >= 0, gy >= 0 ->   -- RLV global coords are non-negative; reject junk
          rlvaTeleportGlobal acts gx gy gz
    _ | length parts >= 4 -> logTp "region-name target not yet supported (use global X/Y/Z)"
    _                     -> logTp ("bad target '" <> T.unpack opt <> "'")
  where
    parts = T.splitOn "/" (T.takeWhile (/= ';') opt)
    logTp msg = do
      putStrLn $ "[RLV] force @tpto: " ++ msg
      hFlush stdout
    -- Reject NaN/Infinity (reads parses them) so a hostile @tpto can't push a
    -- garbage coord through floor/Word32 into a bogus region handle.
    parseD :: Text -> Maybe Double
    parseD t = case reads (T.unpack (T.strip t)) of
                 [(v, "")] | not (isNaN v || isInfinite v) -> Just v
                 _                                         -> Nothing

-- | Handle query commands (=<channel>). Computes the reply string(s) and SAYS
-- them on the querying object's chat channel via the RLVActions bundle. The RLV
-- relay channel 42 is inbound-only; objects listen for answers on the channel
-- they embed in the query (e.g. @version=2222). Replies were previously computed
-- and DROPPED at the call site, so no RLV object ever saw our @version — and many
-- gate their whole behaviour on that reply. Still returns the list (harmless).
handleQueryCommand :: RLVStateData -> RLVCommand -> Int -> Text -> IO [Text]
handleQueryCommand st cmd chan sourceUUID = do
  mActs <- readIORef (rlvActions st)
  replies <- case rcCommand cmd of
    "version" -> return [rlvVersionString]
    "versionnew" -> return [rlvVersionString]
    "versionnum" -> return ["3040100"]  -- 3.4.1.0 encoded
    -- [RLV-IGNORED] The API's "blacklist" = the rules a viewer ignores: here every rule we do not apply
    -- ('rlvIgnoredRules'). Until 12-22 both questions got no answer, while @versionnum says 3.4.1: a script had to
    -- believe that all of 3.4.1 works. A filter that fits no name gets no answer (an empty line cannot be said).
    "versionnumbl" -> return [rlvBlacklistAnswer (Just "3040100") rlvIgnoredRules]
    "getblacklist" -> return
      [rlvBlacklistAnswer Nothing (filter (T.toLower (rcOption cmd) `T.isInfixOf`) rlvIgnoredRules)]
    -- B2: @getoutfit[:part] from the worn wearables' layers (COF + item flags).
    -- Still NO reply while that is not known (COF unread, or a worn item whose
    -- flags name no layer): never made-up data.
    "getoutfit" -> case mActs of
      Just acts -> do
        ml <- rlvaWornLayers acts
        return (case ml of
                  Nothing -> []
                  Just ls -> maybe [] (:[]) (rlvGetOutfitReply (rcOption cmd) (map snd ls)))
      Nothing -> return []
    "getattach" -> case mActs of
      Just acts -> do
        worn <- rlvaWornAtts acts
        return (maybe [] (:[]) (rlvGetAttachReply (rcOption cmd) [ p | w <- worn, Just p <- [rwaPoint w] ]))
      Nothing -> return []
    -- [RLV-STATUS] @getstatus[:<part>[;<separator>]]: the rules the ASKING object holds; @getstatusall: those of
    -- all objects, in the same form. (Until 12-22 the first named every object's rules, the second put the
    -- object's id in front of each rule, and both ignored the part and the separator.)
    "getstatus"    -> statusReply ((== sourceUUID) . rrSourceUUID)
    "getstatusall" -> statusReply (const True)
    "getinv" -> case mActs of       -- sub-folder names of that #RLV folder
                  Just acts -> (:[]) <$> rlvaGetInv acts (rcOption cmd)
                  Nothing   -> return [""]
    "getinvworn" -> case mActs of   -- worn-status tri-state over the #RLV tree
                      Just acts -> (:[]) <$> rlvaGetInvWorn acts (rcOption cmd)
                      Nothing   -> return [""]
    -- @getpath / @getpathnew[:<point>, <uuid> or <layer>]: the #RLV folder path of the
    -- worn item(s) (no option = the asking object). getpathnew lists every
    -- path, comma-separated; getpath only the first. "" (nothing sent) when
    -- none is under #RLV. A layer name (B2) = the worn wearables on it.
    "getpath"    -> pathReply False
    "getpathnew" -> pathReply True
    -- B2: @findfolder:a&&b — the #RLV path of the first folder (depth-first)
    -- whose name holds every part ("" = none: nothing is sent).
    "findfolder" -> case mActs of
      Just acts -> (:[]) <$> rlvaFindFolder acts (rcOption cmd)
      Nothing   -> return [""]
    -- B2: @getgroup = the active group's name ("none" for no group) from
    -- AgentDataUpdate. Not seen yet: ask for it and send NO reply this time.
    "getgroup"  -> do
      g <- readIORef rlvActiveGroupRef
      case g of
        Just name -> return [name]
        Nothing   -> do
          maybe (pure ()) rlvaRequestAgentData mActs
          putStrLn "[RLV] @getgroup: active group not known yet (AgentDataUpdate requested); no reply"
          hFlush stdout
          return []
    "getsitid"  -> case mActs of
      Just acts -> do
        seat <- rlvaSitTarget acts
        return [maybe nullKey id seat]
      Nothing -> return [nullKey]
    _ -> return []
  -- Say each non-empty reply on the object's channel. Skip channel 0 — RLV
  -- objects always listen on a private non-zero channel, and a channel-0 say
  -- would broadcast the reply into public local chat; people nearby see the
  -- script-error channel 2147483647 too. (Empty strings are not
  -- deliverable as SL chat, so they are skipped too.)
  case mActs of
    Just acts | chan /= 0 && chan /= 2147483647 ->
      mapM_ (\r -> when (not (T.null r)) $ rlvaSendChat acts chan r) replies
    _ -> return ()
  return replies
  where
    nullKey = "00000000-0000-0000-0000-000000000000"
    -- Each rule is "name" or "name:option" (rlvRestrictionKey), in the order they were issued, with the separator
    -- in front of every one ("/tploc/tplure"). It is "/" unless the object names a sign: an empty one is not taken, nor
    -- one with a letter, a digit or a blank in it. No rule at all still answers with the
    -- separator alone, which an object can parse; an empty line could not be said.
    statusReply wanted = do
      held <- concatMap snd <$> rlvGetRestrictions st
      let (part, sepPart) = T.breakOn ";" (rcOption cmd)
          asked = T.drop 1 sepPart
          sep  = if T.null asked || T.any (\c -> isAlphaNum c || isSpace c) asked then "/" else asked
          hits = [ k | r <- sortOn rrTimestamp held, wanted r, let k = rlvRestrictionKey r
                     , T.toLower part `T.isInfixOf` T.toLower k ]
      return [if null hits then sep else T.concat (map (sep <>) hits)]
    pathReply allPaths = do
      mActs' <- readIORef (rlvActions st)
      case mActs' of
        Nothing -> return [""]
        Just acts -> do
          worn <- rlvaWornAtts acts
          let opt = T.strip (rcOption cmd)
          items <- if T.null opt
            then do
              mroot <- rlvaRootOf acts (rlvUuidText sourceUUID)
              let root = maybe (rlvUuidText sourceUUID) rlvUuidText mroot
              return [ rwaItem w | w <- worn, rwaRoot w == root ]
            else case (rlvAttachPointByName opt, rlvOutfitLayerByName opt) of
              (Just p, _) -> return [ rwaItem w | w <- worn, rwaPoint w == Just p ]
              -- B2: a clothing layer / part name = the worn wearables on it
              (Nothing, Just t) -> do
                ml <- rlvaWornLayers acts
                return [ i | Just ls <- [ml], (i, ty) <- ls, ty == t ]
              (Nothing, Nothing) -> do
                mroot <- rlvaRootOf acts (rlvUuidText opt)
                let root = maybe (rlvUuidText opt) rlvUuidText mroot
                return [ rwaItem w | w <- worn, rwaRoot w == root ]
          paths <- rlvaItemPaths acts (filter (not . T.null) items)
          return [ if allPaths then T.intercalate "," paths else maybe "" id (safeHead paths) ]
    safeHead (x:_) = Just x
    safeHead []    = Nothing

-- | All known RLV commands with descriptions.
{-# INLINE rlvKnownCommands #-}
rlvKnownCommands :: [(Text, Text)]
rlvKnownCommands =
  -- Teleport restrictions
  [ ("tploc",        "Prevent teleport by location")
  , ("tplure",       "Prevent teleport lures")
  , ("tplm",         "Prevent teleport to landmark")
  , ("tprequest",    "Prevent teleport requests")
  -- Chat restrictions
  , ("chatshout",    "Prevent shouting")
  , ("chatnormal",   "Prevent normal chat")
  , ("chatwhisper",  "Prevent whispering")
  , ("emote",        "Prevent emotes")
  , ("sendchat",     "Prevent all chat")
  , ("recvchat",     "Prevent receiving chat")
  , ("recvemote",    "Prevent receiving emotes")
  -- IM restrictions
  , ("sendim",       "Prevent sending IMs")
  , ("recvim",       "Prevent receiving IMs")
  , ("startim",      "Prevent starting new IM sessions")
  -- Display restrictions
  , ("shownames",    "Anonymize avatar names")
  , ("shownametags", "Hide name tags")
  , ("showhovertextall",  "Hide all hover text")
  , ("showhovertextworld","Hide world hover text")
  , ("showhovertexthud",  "Hide HUD hover text")
  , ("showloc",      "Hide location in title bar")
  , ("showworldmap",  "Prevent opening world map")
  , ("showminimap",   "Prevent opening minimap")
  -- Inventory restrictions
  , ("showinv",      "Hide inventory")
  , ("viewnote",     "Prevent viewing notecards")
  , ("viewscript",   "Prevent viewing scripts")
  , ("viewtexture",  "Prevent viewing textures")
  -- Sit restrictions
  , ("sittp",        "Prevent sit-click teleport")
  , ("unsit",        "Prevent standing up")
  , ("sit",          "Force sit (with =force)")
  -- Touch restrictions
  , ("fartouch",     "Limit touch range")
  , ("touchfar",     "Limit touch range (alias)")
  , ("touchall",     "Prevent all touching")
  , ("touchthis",    "Prevent touching specific object")
  , ("touchme",      "Prevent touching the restrictor")
  -- Movement restrictions
  , ("fly",          "Prevent flying")
  , ("temprun",      "Prevent running")
  , ("alwaysrun",    "Prevent toggling always-run")
  -- Appearance restrictions
  , ("addattach",    "Prevent adding attachments")
  , ("remattach",    "Prevent removing attachments")
  , ("addoutfit",    "Prevent adding clothes")
  , ("remoutfit",    "Prevent removing clothes")
  , ("defaultwear",  "Set default wear behavior")
  -- Camera restrictions
  , ("camunlock",    "Unlock camera focus")
  , ("setcam_avdistmax", "Max avatar camera distance")
  , ("setcam_avdistmin", "Min avatar camera distance")
  -- Environment restrictions
  , ("setenv",       "Prevent environment changes")
  , ("setdebug",     "Prevent debug setting changes")
  -- Edit restrictions
  , ("edit",         "Prevent editing objects")
  , ("editobj",      "Prevent editing specific object")
  , ("rez",          "Prevent rezzing objects")
  -- Misc restrictions
  , ("acceptpermission", "Auto-accept permissions")
  , ("detach",       "Prevent detaching")
  , ("notify",       "Send notifications")
  , ("redirchat",    "Redirect chat to channel")
  , ("rediremote",   "Redirect emotes to channel")
  , ("permissive",   "Enable permissive mode")
  , ("clear",        "Clear all restrictions from sender")
  ]

-- | Get a human-readable description for an RLV command.
{-# INLINE rlvCommandDescription #-}
rlvCommandDescription :: Text -> Text
rlvCommandDescription cmd =
  case lookup cmd rlvKnownCommands of
    Just desc -> desc
    Nothing   -> "Unknown RLV command"

-- | [RLV-IGNORED] The names with commas between them, behind the version number if there is one
-- ("2080000,sendim,recvim"). Only whole names, and only as many as one chat line carries (1023 bytes; the
-- names are plain ASCII): 'rlvRules' puts the ones that may be lost last.
rlvBlacklistAnswer :: Maybe Text -> [Text] -> Text
rlvBlacklistAnswer number names = T.intercalate "," (fit 0 (maybe id (:) number names))
  where
    fit :: Int -> [Text] -> [Text]
    fit used (n : ns) | used + T.length n <= 1023 = n : fit (used + T.length n + 1) ns
    fit _ _ = []

-- | Format a reply for sending back on the RLV channel.
{-# INLINE formatRLVReply #-}
formatRLVReply :: Int -> Text -> Text
formatRLVReply channel reply = T.pack (show channel) <> ":" <> reply
