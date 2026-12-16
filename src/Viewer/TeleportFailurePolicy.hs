-- | Pure policy for a failed teleport request.
--
-- Kept independent of the viewer's FFI modules so the three-attempt budget
-- and human-facing reason selection can be exercised without an engine DLL.
module Viewer.TeleportFailurePolicy
  ( TeleportFailureDecision(..)
  , teleportFailureDecision
  , TeleportFailureKind(..)
  , classifyTeleportFailure
  , teleportFailureDecisionFor
  , teleportFailureKindLabel
  , selectTeleportFailureReason
  , decodeTeleportFailedBody
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

-- | Result of applying one failure to an attempt count.
data TeleportFailureDecision
  = RetryTeleport !Int
    -- ^ Issue this attempt number (2 or 3).
  | TerminalTeleportFailure !Int
    -- ^ Stop after this many attempts.
  deriving (Eq, Show)

-- | Exactly three attempts per registered request. The input is the attempt
-- that just failed; zero means a replayed failure with no live request action.
teleportFailureDecision :: Int -> TeleportFailureDecision
teleportFailureDecision n
  | n <= 0    = TerminalTeleportFailure 0
  | n < 3     = RetryTeleport (n + 1)
  | otherwise = TerminalTeleportFailure n
{-# INLINE teleportFailureDecision #-}

-- | Why a teleport failed, as far as the retry budget cares. Only a failure
-- the simulator marks as transient is worth re-sending; a refusal (ban,
-- access, maturity, anything not on the transient list) is final at once.
data TeleportFailureKind
  = TransientFailure
  | RefusedFailure
  deriving (Eq, Show)

-- | Alert tokens known to be transient. FullRegionTryAgain is the witnessed
-- full-region case the three-attempt budget was built for (OA1 WP1 prereg).
-- Any other token, an empty one or an unknown one is a refusal: re-sending
-- into a place that said no is never the safe default.
transientTeleportFailureTokens :: [String]
transientTeleportFailureTokens = ["FullRegionTryAgain"]

-- | Classify by the alert token, or by a reason that is itself a token
-- (the empty-reason display fallback carries the token as the reason).
classifyTeleportFailure :: String -> String -> TeleportFailureKind
classifyTeleportFailure alertToken reason
  | alertToken `elem` transientTeleportFailureTokens = TransientFailure
  | reason `elem` transientTeleportFailureTokens     = TransientFailure
  | otherwise                                        = RefusedFailure
{-# INLINE classifyTeleportFailure #-}

-- | The budget with the kind applied: a refusal is terminal at the attempt
-- that failed; a transient failure keeps the three-attempt rule.
teleportFailureDecisionFor :: TeleportFailureKind -> Int -> TeleportFailureDecision
teleportFailureDecisionFor RefusedFailure   n = TerminalTeleportFailure (max 0 n)
teleportFailureDecisionFor TransientFailure n = teleportFailureDecision n
{-# INLINE teleportFailureDecisionFor #-}

-- | Label for the terminal log line.
teleportFailureKindLabel :: TeleportFailureKind -> String
teleportFailureKindLabel TransientFailure = "transient"
teleportFailureKindLabel RefusedFailure   = "refused"
{-# INLINE teleportFailureKindLabel #-}

-- | Prefer the simulator's human sentence over an alert/localization token.
selectTeleportFailureReason :: String -> String -> String
selectTeleportFailureReason reason alertMsg
  | not (null reason) = reason
  | otherwise         = alertMsg
{-# INLINE selectTeleportFailureReason #-}

-- | Low 74 TeleportFailed body, laid out per the public message template:
-- Info { AgentID LLUUID; Reason Variable 1 } then AlertInfo Variable
-- { Message Variable 1; ExtraParams Variable 1 }. A Variable 1 field is a
-- one-byte length, then the bytes. Returns (Reason, first AlertInfo Message);
-- the Message is empty when the block is absent or cut short. Nothing when
-- the Info block itself does not fit.
decodeTeleportFailedBody :: ByteString -> Maybe (ByteString, ByteString)
decodeTeleportFailedBody body
  | BS.length body < 17        = Nothing
  | BS.length body < reasonEnd = Nothing
  | otherwise                  = Just (reason, alertMessage)
  where
    reasonLen = fromIntegral (BS.index body 16) :: Int
    reasonEnd = 17 + reasonLen
    reason = BS.take reasonLen (BS.drop 17 body)
    alertMessage = case BS.uncons (BS.drop reasonEnd body) of
      Just (blocks, rest)
        | blocks > 0
        , Just (msgLen, msgRest) <- BS.uncons rest
        , BS.length msgRest >= fromIntegral msgLen -> BS.take (fromIntegral msgLen) msgRest
      _ -> BS.empty
{-# INLINE decodeTeleportFailedBody #-}
