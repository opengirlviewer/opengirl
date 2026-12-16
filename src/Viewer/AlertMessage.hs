-- | [ALERT-TOAST] (lane-DEVFIX 2026-12-08): the simulator's alert messages, decoded, and the toast they show.
--
-- AlertMessage (Low 134) and AgentAlertMessage (Low 135) each carry one user-facing line ("Failed to place
-- object at specified location.  Please try again."). Until this module they reached only the console log and
-- the local-chat history (wireChat, sourceType 6), so with Chat closed -- the usual view -- nothing on screen
-- said why a rez failed (hlself2, 2026-12-07: two alerts on stdout, nothing in the shots).
--
-- Field layout (SL message template):
--   AlertMessage      : AlertData { Message Variable 1 }  (+ AlertInfo / AgentInfo blocks, not needed for the text)
--   AgentAlertMessage : AgentData { AgentID LLUUID }  AlertData { Modal BOOL, Message Variable 1 }
--
-- Pure. The decoders run on the UDP receive thread ('Viewer.UdpCircuit'), 'alertToast' inside wireChat on the
-- same thread. Event-driven, not frame-path code, so no PIN class.
module Viewer.AlertMessage
  ( decodeAlertMessage
  , decodeAgentAlertMessage
  , alertToast
  , alertToastTitle
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

-- | The title every alert toast carries.
alertToastTitle :: T.Text
alertToastTitle = T.pack "Notice"
{-# INLINE alertToastTitle #-}

-- | A Variable-1 string at an offset: its text up to the first NUL (lenient UTF-8). Nothing when the length
-- byte, or the bytes it names, run past the payload.
var1At :: BS.ByteString -> Int -> Maybe String
var1At payload off
  | off < 0 || off >= BS.length payload = Nothing
  | off + 1 + n > BS.length payload = Nothing
  | otherwise = Just (takeWhile (/= '\0') (T.unpack (TE.decodeUtf8With TEE.lenientDecode bytes)))
  where
    n = fromIntegral (BS.index payload off) :: Int
    bytes = BS.take n (BS.drop (off + 1) payload)

-- | AlertMessage (Low 134): AlertData.Message, the first field. Nothing for a payload too short to hold it.
decodeAlertMessage :: BS.ByteString -> Maybe String
decodeAlertMessage payload = var1At payload 0
{-# INLINE decodeAlertMessage #-}

-- | AgentAlertMessage (Low 135): AgentID (16 bytes), Modal (1-byte BOOL), Message (Var1) -> (modal, text).
-- Nothing for a payload too short to hold them.
decodeAgentAlertMessage :: BS.ByteString -> Maybe (Bool, String)
decodeAgentAlertMessage payload
  | BS.length payload < 18 = Nothing
  | otherwise = (\msg -> (BS.index payload 16 /= 0, msg)) <$> var1At payload 17
{-# INLINE decodeAgentAlertMessage #-}

-- | The toast an alert shows: Nothing for an empty or blank body (nothing to say), else the title and the FULL
-- text (Var1 already caps it at 255 bytes, so it is never cut). AgentAlertMessage's Modal flag does not reach
-- here: a modal alert is the same toast as any other, nothing modal opens (Envy 2026-12-08).
alertToast :: String -> Maybe (T.Text, T.Text)
alertToast msg
  | all (`elem` " \t\r\n") msg = Nothing
  | otherwise = Just (alertToastTitle, T.pack msg)
{-# INLINE alertToast #-}
