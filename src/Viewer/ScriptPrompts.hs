{-# LANGUAGE OverloadedStrings #-}
-- | Script prompts the sim asks the viewer to show (lane-DEVTOOLS 2026-12-05, LSL gaps items 1 + 2).
--
--   * LoadURL (Low 194, Trusted, Unencoded) is a script's llLoadURL. The template's one Data block, in order:
--       ObjectName Variable 1, ObjectID LLUUID, OwnerID LLUUID, OwnerIsGroup BOOL, Message Variable 1, URL Variable 1
--     'parseLoadURL' reads it. The viewer only OFFERS the link: the prompt names the object, its owner, the
--     script's message and the URL, and the system browser opens it only on the person's click.
--     'loadUrlOpenable': http:// and https:// only, printable ASCII without a double quote, at most 2048 chars
--     (the chat-link launcher's rule, Panels.isSafeLaunchUrl, without its secondlife:// arm).
--   * llTextBox: a ScriptDialog (Low 190) whose only button is "!!llTextBox!!" ('isTextBoxDialog') is a text box:
--     a line to type and Submit. The reply is ScriptDialogReply (Low 191) with ButtonIndex 0 and the typed text as
--     its ButtonLabel.
--   * 'dialogReplyLabel': ButtonLabel is Variable 1 (one length byte, the closing NUL counted), so a label goes
--     out as at most 254 UTF-8 bytes, cut on a whole character. Every dialog reply goes through it.
--   * ScriptTeleportRequest (Low 195, Trusted, Unencoded) is a script's llMapDestination (lane-VIDEO 2026-12-13,
--     after the PEAK board census). The public message template's Data block, in order:
--       ObjectName Variable 1, SimName Variable 1, SimPosition LLVector3, LookAt LLVector3
--     then an Options block (Variable: a count byte, then that many U32 Flags). 'parseScriptTeleport' reads it;
--     a body that ends right after LookAt (an older sim), or whose Options block is short, parses with no flags:
--     the flags are only logged, so they never cost the person the offer. Like LoadURL it
--     is only OFFERED: the prompt names the object and the place, and the teleport starts on the person's click.
--     LookAt and Flags are kept for the log; nothing here gives them a meaning. An offer that is not usable
--     ('scriptTpGoable': blank region, or a position outside x, y in [0, 256] / z in [0, 4096], NaN included) is
--     logged and ignored when it arrives: no prompt.
--
-- Pure; QuickCheck-tested in Viewer.Properties (the scriptPrompt_* properties, each with a NEGCTL).
module Viewer.ScriptPrompts
  ( LoadURLMsg(..)
  , parseLoadURL
  , loadUrlOpenable
  , loadUrlMaxLen
  , textBoxMagic
  , isTextBoxDialog
  , dialogReplyLabel
  , dialogReplyMaxBytes
  , textBoxBody
  , loadUrlBody
  , ScriptTeleportMsg(..)
  , parseScriptTeleport
  , scriptTpGoable
  , scriptTpPlace
  , scriptTpBody
  , ReplaceWindow
  , replaceWindow0
  , stepReplaceWindow
  ) where

import Data.Bits ((.|.), shiftL)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import LLCommon.UUID (LLUUID(..))
import Viewer.UITypes (UICmd(..))
import qualified Viewer.GUI.WidgetIds as W

-- | One LoadURL: what the prompt shows. Strict fields: the UDP thread forces it before it is published.
data LoadURLMsg = LoadURLMsg
  { luObjectName   :: !Text
  , luObjectID     :: !LLUUID
  , luOwnerID      :: !LLUUID
  , luOwnerIsGroup :: !Bool
  , luMessage      :: !Text
  , luURL          :: !Text
  } deriving (Eq, Show)

-- | Decode a LoadURL message body (the bytes after the message number). Nothing when the body is shorter than a
-- field or a Variable 1 length says. A string ends at its first NUL; bad UTF-8 decodes leniently.
parseLoadURL :: ByteString -> Maybe LoadURLMsg
parseLoadURL body = do
  (objName, r1) <- var1 body
  (objId, r2)   <- fixed 16 r1
  (ownerId, r3) <- fixed 16 r2
  (grp, r4)     <- fixed 1 r3
  (msg, r5)     <- var1 r4
  (url, _)      <- var1 r5
  pure LoadURLMsg
    { luObjectName   = textOf objName
    , luObjectID     = LLUUID (BS.copy objId)
    , luOwnerID      = LLUUID (BS.copy ownerId)
    , luOwnerIsGroup = BS.head grp /= 0
    , luMessage      = textOf msg
    , luURL          = textOf url
    }
  where
    var1 bs = do
      (l, rest) <- BS.uncons bs
      fixed (fromIntegral l) rest
    fixed n bs
      | BS.length bs < n = Nothing
      | otherwise = Just (BS.splitAt n bs)
    textOf = TE.decodeUtf8With TEE.lenientDecode . BS.takeWhile (/= 0)
{-# INLINE parseLoadURL #-}

-- | The longest URL the prompt will open.
loadUrlMaxLen :: Int
loadUrlMaxLen = 2048
{-# INLINE loadUrlMaxLen #-}

-- | May [Open] hand this URL to the system browser? http:// or https:// only; every char printable ASCII
-- ('!' .. '~') and not a double quote; at most 'loadUrlMaxLen' chars.
loadUrlOpenable :: Text -> Bool
loadUrlOpenable url =
     not (T.null url) && T.length url <= loadUrlMaxLen
  && any (`T.isPrefixOf` url) ["http://", "https://"]
  && T.all (\c -> c >= '!' && c <= '~' && c /= '"') url
{-# INLINE loadUrlOpenable #-}

-- | The one button label that marks an llTextBox dialog.
textBoxMagic :: Text
textBoxMagic = "!!llTextBox!!"
{-# INLINE textBoxMagic #-}

-- | A ScriptDialog is a text box when its buttons are exactly the magic label.
isTextBoxDialog :: [Text] -> Bool
isTextBoxDialog buttons = buttons == [textBoxMagic]
{-# INLINE isTextBoxDialog #-}

-- | The most label bytes a Variable 1 ButtonLabel carries beside its NUL.
dialogReplyMaxBytes :: Int
dialogReplyMaxBytes = 254
{-# INLINE dialogReplyMaxBytes #-}

-- | A dialog reply's ButtonLabel bytes (no NUL): the label's UTF-8, cut to 'dialogReplyMaxBytes' on a whole
-- character. The input back when it fits.
dialogReplyLabel :: Text -> ByteString
dialogReplyLabel t
  | BS.length bs <= dialogReplyMaxBytes = bs
  | otherwise = BS.take (cutAt dialogReplyMaxBytes) bs
  where
    bs = TE.encodeUtf8 t
    -- The cut sits before byte i; step back while byte i continues the character before it (10xxxxxx).
    cutAt i
      | i <= 0 = 0
      | isCont (BS.index bs i) = cutAt (i - 1)
      | otherwise = i
    isCont b = b >= 0x80 && b < 0xC0
{-# INLINE dialogReplyLabel #-}

-- | The text box's window body (between the window command and EndWindow): object, message, the input line,
-- [Submit] and [Ignore]. No button for the magic label.
textBoxBody :: Text -> Text -> [UICmd]
textBoxBody objName message =
  [ ColorText objName 0.4 0.8 1.0
  , Separator
  , UIText message
  , Separator
  , InputText (fromIntegral W.scriptTextBoxInput) ""
  , Button (fromIntegral W.scriptTextBoxSubmit) "Submit"
  , SameLine
  , Button (fromIntegral W.scriptDialogIgnore) "Ignore"
  ]
{-# INLINE textBoxBody #-}

-- | The LoadURL prompt's window body: object, owner (the label the caller resolved), message, URL; [Open] only
-- when 'loadUrlOpenable', else a note; [Ignore] always.
loadUrlBody :: Text -> LoadURLMsg -> [UICmd]
loadUrlBody ownerLabel m =
  [ ColorText (luObjectName m) 0.4 0.8 1.0
  , UIText ((if luOwnerIsGroup m then "Owned by the group " else "Owned by ") <> ownerLabel)
  , Separator
  , UIText (luMessage m)
  , Separator
  , UIText (luURL m)
  , Separator
  ]
  ++ (if loadUrlOpenable (luURL m)
        then [Button (fromIntegral W.loadUrlOpen) "Open", SameLine]
        else [UIText "Only http:// and https:// links open."])
  ++ [Button (fromIntegral W.loadUrlIgnore) "Ignore"]
{-# INLINE loadUrlBody #-}

-- | One ScriptTeleportRequest (llMapDestination): what the prompt shows and where Teleport goes. Every field is
-- strict and the parser forces the flag list, so a parsed message is fully evaluated: the UDP thread is its sole
-- forcer, and the render thread only reads it.
data ScriptTeleportMsg = ScriptTeleportMsg
  { stObjectName :: !Text
  , stSimName    :: !Text
  , stPosX       :: !Float   -- ^ SimPosition, region metres
  , stPosY       :: !Float
  , stPosZ       :: !Float
  , stLookX      :: !Float   -- ^ LookAt (logged only)
  , stLookY      :: !Float
  , stLookZ      :: !Float
  , stFlags      :: ![Word32] -- ^ the Options block's Flags; [] when the block is absent (logged only)
  } deriving (Eq, Show)

-- | Decode a ScriptTeleportRequest body (the bytes after the message number). Nothing when the Data block is
-- shorter than a field or a Variable 1 length says. The flags are the Options block's when it is all there, else []
-- (absent, or cut short). A string ends at its first NUL; bad UTF-8 decodes leniently. Floats are little-endian
-- IEEE single precision.
parseScriptTeleport :: ByteString -> Maybe ScriptTeleportMsg
parseScriptTeleport body = do
  (objName, r1) <- var1 body
  (simName, r2) <- var1 r1
  (pos, r3)     <- fixed 12 r2
  (look, r4)    <- fixed 12 r3
  let flags = case BS.uncons r4 of
        Nothing      -> []
        Just (c, r5) -> fromMaybe [] (words32 (fromIntegral c) r5)
  let m = ScriptTeleportMsg
        { stObjectName = textOf objName
        , stSimName    = textOf simName
        , stPosX = f32At pos 0, stPosY = f32At pos 4, stPosZ = f32At pos 8
        , stLookX = f32At look 0, stLookY = f32At look 4, stLookZ = f32At look 8
        , stFlags = flags
        }
  foldr seq () flags `seq` m `seq` pure m
  where
    var1 bs = do
      (l, rest) <- BS.uncons bs
      fixed (fromIntegral l) rest
    fixed n bs
      | BS.length bs < n = Nothing
      | otherwise = Just (BS.splitAt n bs)
    words32 :: Int -> ByteString -> Maybe [Word32]
    words32 0 _ = Just []
    words32 k bs = do
      (w, rest) <- fixed 4 bs
      ws <- words32 (k - 1) rest
      let x = w32At w 0
      x `seq` pure (x : ws)
    textOf = TE.decodeUtf8With TEE.lenientDecode . BS.takeWhile (/= 0)
    w32At bs i = foldr (\k acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (i + k))) (0 :: Word32) [0 .. 3]
    f32At bs i = castWord32ToFloat (w32At bs i)
{-# INLINE parseScriptTeleport #-}

-- | Is the offer usable? A region name that is not blank and a position inside a region: x and y in [0, 256], z in
-- [0, 4096] (region metres; NaN and the infinities fail every comparison). An unusable offer is logged and ignored
-- at receive (UdpCircuit.handleScriptTeleport, Envy 12-13): no prompt. The prompt and its Teleport click check it too.
scriptTpGoable :: ScriptTeleportMsg -> Bool
scriptTpGoable m =
  not (T.null (T.strip (stSimName m)))
  && inside 256 (stPosX m) && inside 256 (stPosY m) && inside 4096 (stPosZ m)
  where inside hi v = v >= 0 && v <= hi
{-# INLINE scriptTpGoable #-}

-- | "Region (x, y, z)" with the position rounded to whole metres (just the region when the position is not finite).
scriptTpPlace :: ScriptTeleportMsg -> Text
scriptTpPlace m
  | all (\v -> not (isNaN v || isInfinite v)) ps =
      T.concat [T.strip (stSimName m), " (", T.intercalate ", " [T.pack (show (round v :: Int)) | v <- ps], ")"]
  | otherwise = T.strip (stSimName m)
  where ps = [stPosX m, stPosY m, stPosZ m]
{-# INLINE scriptTpPlace #-}

-- | The llMapDestination prompt's window body: object, the place; [Teleport] only when 'scriptTpGoable', else a
-- note; [Ignore] always.
scriptTpBody :: ScriptTeleportMsg -> [UICmd]
scriptTpBody m =
  [ ColorText (stObjectName m) 0.4 0.8 1.0
  , UIText "suggests a teleport to:"
  , UIText (scriptTpPlace m)
  , Separator
  ]
  ++ (if scriptTpGoable m
        then [Button (fromIntegral W.scriptTpTeleport) "Teleport", SameLine]
        else [UIText "No region to teleport to."])
  ++ [Button (fromIntegral W.scriptTpIgnore) "Ignore"]
{-# INLINE scriptTpBody #-}

-- | The replaced-offer counter (Envy's spam condition, 12-13): a one-minute window, (its start in seconds, how many
-- unanswered offers a new one replaced inside it).
type ReplaceWindow = (Double, Int)

replaceWindow0 :: ReplaceWindow
replaceWindow0 = (0, 0)
{-# INLINE replaceWindow0 #-}

-- | One offer arrives at 'now'; 'replaced' = it replaced an unanswered one. When 'now' is 60 s or more past the
-- window's start, that window closes: its count comes back if it is above zero (one log line per minute at most),
-- and a new window starts at 'now'. Every replacement is counted in exactly one window.
stepReplaceWindow :: Double -> Bool -> ReplaceWindow -> (ReplaceWindow, Maybe Int)
stepReplaceWindow now replaced (t0, n)
  | now - t0 >= 60 = ((now, bump 0), if n > 0 then Just n else Nothing)
  | otherwise      = ((t0, bump n), Nothing)
  where bump k = if replaced then k + 1 else k
{-# INLINE stepReplaceWindow #-}
