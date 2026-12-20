-- | Duet 139 (2026-12-17): the "Content I want to see" preference.  The request
-- OpenGirl builds for the region's UpdateAgentInformation capability, the parse
-- of the grid's answer, the login reply's two fields, and the rule that a pick
-- of the value already set sends nothing.  Pure; no network.  Exit 0 = PASS.
--
-- Second Life Viewer (secondlife/viewer 6ecec63), the behaviour this matches:
--   request  {access_prefs: {max: "PG"|"M"|"A"}}  llagent.cpp:2958-2965
--   answer   access_prefs.max, trimmed            llagent.cpp:2985-2991
--   login    agent_access_max, agent_region_access llstartup.cpp:3959-3972
--   letters  'A' / 'M' / 'P'                      llagentaccess.cpp:136-151
--   who may pick what                             llagentaccess.cpp:172-182
module Main (main) where

import Control.Monad (unless)
import Data.IORef
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.Exit (exitFailure)
import Test.QuickCheck

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (deserialize)
import Viewer.Maturity

replyXml :: String -> BS8.ByteString
replyXml v = BS8.pack ("<?xml version=\"1.0\" ?><llsd><map><key>access_prefs</key><map><key>max</key><string>"
                       ++ v ++ "</string></map></map></llsd>")

allM :: [Maturity]
allM = [MatGeneral, MatModerate, MatAdult]

instance Arbitrary Maturity where
  arbitrary = elements allM

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "  ok   " else "  FAIL ") ++ name)
        unless ok (modifyIORef' failures (+ 1))
      prop name p = do
        r <- quickCheckWithResult stdArgs { chatty = False, maxSuccess = 300 } p
        check name (isSuccess r)

  -- The request: an LLSD map access_prefs -> max -> short code, as XML the server reads.
  let body m = deserialize (maturityRequestXml m)
      maxOf (Right (LLSDMap top)) = case Map.lookup "access_prefs" top of
        Just (LLSDMap ap) | Map.size top == 1 -> case Map.lookup "max" ap of
          Just (LLSDString s) | Map.size ap == 1 -> Just s
          _ -> Nothing
        _ -> Nothing
      maxOf _ = Nothing
  check "request General -> {access_prefs:{max:\"PG\"}}" (maxOf (body MatGeneral) == Just "PG")
  check "request Moderate -> {access_prefs:{max:\"M\"}}" (maxOf (body MatModerate) == Just "M")
  check "request Adult -> {access_prefs:{max:\"A\"}}" (maxOf (body MatAdult) == Just "A")
  check "capability name is UpdateAgentInformation" (maturityCapName == "UpdateAgentInformation")

  -- The answer.
  check "200 + max A after asking Adult -> Applied Adult"
    (parseMaturityReply MatAdult 200 (replyXml "A") == MaturityApplied MatAdult)
  check "200 + max \" M \" (spaces) after asking Moderate -> Applied Moderate"
    (parseMaturityReply MatModerate 200 (replyXml " M ") == MaturityApplied MatModerate)
  check "200 + max M after asking Adult -> Refused (kept Moderate)"
    (parseMaturityReply MatAdult 200 (replyXml "M") == MaturityRefused MatAdult (Just MatModerate))
  check "200 + max U after asking Adult -> Refused (no known value)"
    (parseMaturityReply MatAdult 200 (replyXml "U") == MaturityRefused MatAdult Nothing)
  check "403 -> Failed"
    (case parseMaturityReply MatAdult 403 (BS8.pack "Forbidden") of MaturityFailed _ -> True; _ -> False)
  check "200 without access_prefs -> Failed"
    (case parseMaturityReply MatAdult 200 (BS8.pack "<llsd><map></map></llsd>") of MaturityFailed _ -> True; _ -> False)
  check "200 with a body that is not LLSD -> Failed"
    (case parseMaturityReply MatGeneral 200 (BS8.pack "oops") of MaturityFailed _ -> True; _ -> False)
  prop "an echo of the asked value is always Applied" $ \m ->
    parseMaturityReply m 200 (replyXml (maturityShort m)) == MaturityApplied m

  -- The line the person reads.
  let refusedLine = maturityReplyLine (MaturityRefused MatAdult (Just MatModerate))
  check ("refusal line names both values: " ++ T.unpack refusedLine)
    (T.pack "Adult" `T.isInfixOf` refusedLine && T.pack "Moderate" `T.isInfixOf` refusedLine)
  check "the applied line is not an error" (not (maturityReplyIsError (MaturityApplied MatAdult)))
  check "the refused and failed lines are errors"
    (maturityReplyIsError (MaturityRefused MatAdult Nothing) && maturityReplyIsError (MaturityFailed "HTTP 403"))

  -- The login reply.
  check "login letter A / M / PG / empty"
    (map maturityFromLoginText ["A", "M", "PG", "", "x"] == [Just MatAdult, Just MatModerate, Just MatGeneral, Nothing, Nothing])
  let st = maturityFromLogin (Just "M") (Just "PG")
  check "login (max M, setting PG) -> may see Moderate, set to General"
    (msMax st == Just MatModerate && msCurrent st == Just MatGeneral)
  check "login with neither field -> nothing known"
    (msMax (maturityFromLogin Nothing Nothing) == Nothing && msCurrent (maturityFromLogin Nothing Nothing) == Nothing)

  -- Who may pick what (llagentaccess.cpp canSetMaturity).
  check "an Adult account may pick all three" (all (maturityChoosable (Just MatAdult)) allM)
  check "a Moderate account may not pick Adult"
    (map (maturityChoosable (Just MatModerate)) allM == [True, True, False])
  check "a General-only account may pick General only"
    (map (maturityChoosable (Just MatGeneral)) allM == [True, False, False])
  check "an unknown limit leaves it to the grid" (all (maturityChoosable Nothing) allM)

  -- A pick: never send unless the person picks a new value.
  let known = maturityFromLogin (Just "A") (Just "M")
  check "picking the value already set sends nothing"
    (maturityPick known (maturityIndex MatModerate) == PickNothing)
  check "picking a new allowed value sends it"
    (maturityPick known (maturityIndex MatAdult) == PickSend MatAdult)
  check "picking a value the account may not choose is refused here, nothing sent"
    (case maturityPick (maturityFromLogin (Just "M") (Just "M")) (maturityIndex MatAdult) of PickRefuse _ -> True; _ -> False)
  check "a pick while a change is on its way sends nothing"
    (maturityPick known { msPending = Just MatAdult } (maturityIndex MatGeneral) == PickNothing)
  check "before login (nothing known) a pick sends nothing"
    (maturityPick maturityUnknown (maturityIndex MatAdult) == PickNothing)
  check "an index out of range sends nothing" (maturityPick known 7 == PickNothing)
  prop "every sent pick differs from the current value" $ \m i ->
    case maturityPick (maturityFromLogin (Just "A") (Just (maturityShort m))) (i `mod` 3) of
      PickSend n -> n /= m
      _ -> True

  -- A relog while a change is on its way (Envy 12-18): an answer that belongs to an earlier login must never set the
  -- new login's value, note, or clear its own change on its way.  The worker carries the login generation it was
  -- sent under; the answer is applied only if that is still the current login.
  let loginA = maturityNextLogin maturityUnknown (Just "A") (Just "M")
      sentA  = loginA { msPending = Just MatAdult }
      genA   = msGen sentA
      loginB = maturityNextLogin sentA (Just "M") (Just "PG")
      applyA r = maturityApplyReply genA r sentA
  check "each login gets a new generation"
    (msGen loginB /= msGen loginA && msGen loginA /= msGen maturityUnknown)
  check "an answer to a pick made before a relog leaves the new login alone"
    (maturityApplyReply genA (MaturityApplied MatAdult) loginB == loginB)
  check "an earlier login's answer does not clear the new login's change on its way"
    (msPending (maturityApplyReply genA (MaturityApplied MatAdult) (loginB { msPending = Just MatModerate }))
       == Just MatModerate)
  prop "any answer carried from another login changes nothing" $ \m k ->
    k /= (0 :: Int) ==> maturityApplyReply (msGen loginB + k) (MaturityApplied m) loginB == loginB
  check "the current login's answer is applied"
    (let s = applyA (MaturityApplied MatAdult)
     in msCurrent s == Just MatAdult && msPending s == Nothing && fmap snd (msNote s) == Just False)
  check "the current login's refusal shows the grid's value"
    (let s = applyA (MaturityRefused MatAdult (Just MatModerate))
     in msCurrent s == Just MatModerate && msPending s == Nothing && fmap snd (msNote s) == Just True)
  check "the current login's failure keeps the setting"
    (let s = applyA (MaturityFailed "HTTP 503")
     in msCurrent s == Just MatModerate && msPending s == Nothing && fmap snd (msNote s) == Just True)

  n <- readIORef failures
  if n == 0 then putStrLn "PASS maturity-pref" else putStrLn ("FAIL maturity-pref: " ++ show n) >> exitFailure
