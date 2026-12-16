{-# LANGUAGE OverloadedStrings #-}
-- | lane-PAY (2026-11-12; r2 per Envy's READ 11-13): properties of 'Viewer.PayPrice', the Pay window's pure rules.
--   (a) the amount path: a typed amount with NO Enter is what Pay sends; an EMPTY box sends nothing, whatever an earlier
--       Enter saved (r2 P2, flipped from r1's "empty box uses the Enter text"); nothing outside 1 .. 2^31-1 is ever sent;
--       commas only as thousands groups (P5); /pay N uses the same parser and refuses -5, 0, 2^31, 2^32+1 (P4).
--       NEGATIVE CONTROLS: master's rule (readMaybe of the Enter-saved text) must FAIL "typed-no-Enter is sent"; r1's
--       rule (fall back to the Enter text) must FAIL "empty box sends nothing"; r1's comma rule (any commas between
--       digits) must FAIL "comma groups of three only"; master's /pay parser (readMaybe) must FAIL the /pay refusals.
--       If any control passes, its property does not discriminate.
--   (b) PayPriceReply decode: a message body hand-built byte by byte per the public template
--       (ObjectData { ObjectID LLUUID, DefaultPayPrice S32 }, ButtonData Variable { PayButton S32 }) decodes to the
--       stated values; encode/decode round-trips; every short body is refused.
--   (c) what an object's window shows: PAY_DEFAULT -> the slot's default (1, 5, 10, 20), > 0 -> itself, else hidden;
--       PAY_HIDE hides the box, PAY_DEFAULT leaves it empty, a price >= 0 fills it. A reply's default goes into the
--       box only while it is blank (P1). The wait for a reply asks once more, then gives up (P3). These (c) rows test
--       new helpers, so they cannot fail on old code; the m31 gate's PAY_WINDOW_GATE NEGCTLs cover P1 / P3 / P6 through
--       the real handlers. HELPER CHECK: the Pay button's label text parses back to its amount (format only).
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.ByteString as BS
import Data.Char (isDigit, isSpace)
import Data.Int (Int32)
import Data.List (intercalate)
import qualified Data.Text as T
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Text.Read (readMaybe)
import LLCommon.UUID (LLUUID(..))
import Viewer.PayPrice

-- master's rule at d151ef05a (EventHandlers.hs:1875): readMaybe of pdAmount, which is "" until Enter
masterAmount :: String -> T.Text -> Maybe Int
masterAmount _live committed = case readMaybe (T.unpack committed) :: Maybe Int of
  Just n | n > 0 -> Just n
  _              -> Nothing

-- r1's rule (lanepay 45adbf13, PayPrice.hs:126-130): the live text, else the text saved at the last Enter
r1Amount :: String -> T.Text -> Maybe Int
r1Amount live committed =
  let liveT = T.strip (T.pack live)
  in parsePayAmount (if T.null liveT then T.strip committed else liveT)

-- r1's comma rule (lanepay 17417dbe2, PayPrice.hs:133-146): commas dropped from the digits; refused only when the text
-- starts or ends with a comma, has ",," or has a blank. So "1,50" and "1,0000" were accepted (P5).
r1CommaParse :: String -> Maybe Int
r1CommaParse s0 =
  let t0 = T.strip (T.pack s0)
      t1 = T.strip (case T.stripPrefix "L$" (T.toUpper (T.take 2 t0)) of
                      Just _  -> T.drop 2 t0
                      Nothing -> t0)
      digits = T.filter (/= ',') t1
      badCommas = T.isPrefixOf "," t1 || T.isSuffixOf "," t1 || T.isInfixOf ",," t1 || T.any isSpace t1
  in if T.null digits || not (T.all isDigit digits) || T.length digits > 10 || badCommas
       then Nothing
       else let n = read (T.unpack digits) :: Integer
            in if n >= 1 && n <= maxPayAmount then Just (fromIntegral n) else Nothing

-- master's /pay N parser at d151ef05a (EventHandlers.hs parsePayCommand): readMaybe of the rest of the line
masterPayCommand :: String -> Maybe Int
masterPayCommand text | take 5 text == "/pay " = readMaybe (drop 5 text)
                      | otherwise              = Nothing

newtype Amount = Amount Int deriving Show
instance Arbitrary Amount where
  arbitrary = Amount <$> oneof [choose (1, 1000), choose (1, fromIntegral (maxBound :: Int32))]

newtype Junk = Junk String deriving Show
instance Arbitrary Junk where
  arbitrary = Junk <$> listOf (elements "0123456789 ,L$abc-+.")

blanks :: Gen String
blanks = elements ["", " ", "   ", "\t"]

-- (a)
prop_typedNoEnterIsSent :: Amount -> Bool
prop_typedNoEnterIsSent (Amount n) = payAmountToSend (show n) == Just n

prop_typedWithBlanksAndPrefix :: Amount -> Bool
prop_typedWithBlanksAndPrefix (Amount n) =
  payAmountToSend ("  L$" ++ show n ++ " ") == Just n && payAmountToSend ("l$" ++ show n) == Just n

-- P2: whatever an earlier Enter saved, an empty box sends nothing (the window draws no Pay button either)
emptyBoxSendsNothing :: (String -> T.Text -> Maybe Int) -> Amount -> Property
emptyBoxSendsNothing rule (Amount saved) = forAll blanks $ \blank -> rule blank (T.pack (show saved)) == Nothing

prop_emptyBoxSendsNothing :: Amount -> Property
prop_emptyBoxSendsNothing = emptyBoxSendsNothing (\live _saved -> payAmountToSend live)

prop_neverOutOfRange :: Junk -> Bool
prop_neverOutOfRange (Junk a) = case payAmountToSend a of
  Nothing -> True
  Just n  -> n >= 1 && toInteger n <= maxPayAmount

prop_rejects :: Bool
prop_rejects = all (\s -> payAmountToSend s == Nothing)
  [ "", "0", "-5", "abc", "2147483648", "4294967297", "99999999999", "1 0", ",5", "5,", "1,,0", "L$", "+5", "5.5"
  , "1,50", "10,5", "1,0000", "0,500", "1234,567", "12,34,567" ]

prop_commas :: Bool
prop_commas = payAmountToSend "1,000" == Just 1000 && payAmountToSend "12,345" == Just 12345
  && payAmountToSend "L$2,500" == Just 2500 && payAmountToSend "1,234,567" == Just 1234567

-- P5: any split of an amount's digits joined by commas parses iff it is d{1,3}(,ddd)*, and then to the amount itself
commaGroupsOnly :: (String -> Maybe Int) -> Amount -> Property
commaGroupsOnly parse (Amount n) =
  let ds = show n
  in forAll (splits ds) $ \groups ->
       let txt = intercalate "," groups
           valid = case groups of
             [_]      -> True
             (g : gs) -> length g >= 1 && length g <= 3 && all ((== 3) . length) gs
             []       -> False
       in counterexample txt (parse txt == (if valid then Just n else Nothing))
  where
    splits [] = pure []
    splits s = do
      k <- choose (1, length s)
      let (h, t) = splitAt k s
      (h :) <$> splits t

prop_commaGroupsOnly :: Amount -> Property
prop_commaGroupsOnly = commaGroupsOnly payAmountToSend

-- P4: /pay N uses the window's parser
slashRefused :: [String]
slashRefused = ["/pay -5", "/pay 0", "/pay 2147483648", "/pay 4294967297", "/pay 1,50", "/pay abc"]

prop_slashPay :: Bool
prop_slashPay =
  all (\s -> payCommandAmount s == Just Nothing) slashRefused
  && payCommandAmount "/pay 25" == Just (Just 25) && payCommandAmount "/pay L$1,000" == Just (Just 1000)
  && payCommandAmount "/pay ann 5" == Nothing && payCommandAmount "/payx 5" == Nothing && payCommandAmount "/pay" == Nothing

-- the negative control for P4: master's /pay accepted amounts the new parser refuses
prop_masterSlashSendsBad :: Bool
prop_masterSlashSendsBad = any (\s -> masterPayCommand s /= Nothing) slashRefused

-- the negative control for (a): master never sends a typed-without-Enter amount
prop_masterFailsTyped :: Amount -> Bool
prop_masterFailsTyped (Amount n) = masterAmount (show n) "" == Nothing

-- (b) hand-built: ObjectID 01..10, DefaultPayPrice 25, 4 buttons PAY_DEFAULT, PAY_HIDE, 50, 0
handBuilt :: BS.ByteString
handBuilt = BS.pack $
     [0x01 .. 0x10]                          -- ObjectID
  ++ [0x19, 0x00, 0x00, 0x00]                -- DefaultPayPrice = 25 (S32 little-endian)
  ++ [0x04]                                  -- ButtonData count
  ++ [0xFE, 0xFF, 0xFF, 0xFF]                -- PAY_DEFAULT (-2)
  ++ [0xFF, 0xFF, 0xFF, 0xFF]                -- PAY_HIDE (-1)
  ++ [0x32, 0x00, 0x00, 0x00]                -- 50
  ++ [0x00, 0x00, 0x00, 0x00]                -- 0

prop_handBuiltDecodes :: Bool
prop_handBuiltDecodes =
  decodePayPriceReply handBuilt == Just (PayPrice (LLUUID (BS.pack [0x01 .. 0x10])) 25 [-2, -1, 50, 0])
  && fmap (objectPayButtons . ppButtons) (decodePayPriceReply handBuilt) == Just [1, 50]
  && fmap (objectAmountField . ppDefault) (decodePayPriceReply handBuilt) == Just (AmountPrefill 25)
  && BS.length handBuilt == 16 + 4 + 1 + 4 * 4

-- a PAY_HIDE price with a large negative and a large positive button (sign + width of S32)
prop_handBuiltExtremes :: Bool
prop_handBuiltExtremes =
  let body = BS.pack ([0xAA | _ <- [1 .. 16 :: Int]] ++ [0xFF, 0xFF, 0xFF, 0xFF] ++ [0x02]
                      ++ [0x00, 0x00, 0x00, 0x80] ++ [0xFF, 0xFF, 0xFF, 0x7F])
  in decodePayPriceReply body == Just (PayPrice (LLUUID (BS.replicate 16 0xAA)) (-1) [minBound32, maxBound32])
     && fmap (objectAmountField . ppDefault) (decodePayPriceReply body) == Just AmountHidden
  where minBound32 = fromIntegral (minBound :: Int32)
        maxBound32 = fromIntegral (maxBound :: Int32)

newtype Reply = Reply PayPrice deriving Show
instance Arbitrary Reply where
  arbitrary = do
    oid <- BS.pack <$> vectorOf 16 arbitrary
    d <- s32
    k <- choose (0, 8)
    bs <- vectorOf k s32
    pure (Reply (PayPrice (LLUUID oid) d bs))
    where s32 = fromIntegral <$> (arbitrary :: Gen Int32)

prop_roundTrip :: Reply -> Bool
prop_roundTrip (Reply pp) = decodePayPriceReply (encodePayPriceReply pp) == Just pp

prop_shortRefused :: Reply -> Property
prop_shortRefused (Reply pp) =
  let full = encodePayPriceReply pp
  in forAll (choose (0, BS.length full - 1)) $ \cut -> decodePayPriceReply (BS.take cut full) == Nothing

-- (c)
newtype Btn = Btn Int deriving Show
instance Arbitrary Btn where
  arbitrary = Btn <$> oneof [pure payDefault, pure payHide, pure 0, choose (-100, -3), choose (1, 100000)]

prop_buttonRules :: [Btn] -> Bool
prop_buttonRules btns =
  let vs = [ v | Btn v <- btns ]
      shown = objectPayButtons vs
      expect = [ if v == payDefault then slot else v
               | (slot, v) <- zip defaultObjectButtons vs, v == payDefault || v > 0 ]
  in shown == expect && length shown <= 4 && all (> 0) shown

prop_allDefault :: Bool
prop_allDefault = objectPayButtons (replicate 4 payDefault) == [1, 5, 10, 20]

prop_amountField :: Int -> Bool
prop_amountField d = objectAmountField d == expected
  where expected | d == payHide    = AmountHidden
                 | d == payDefault = AmountEmpty
                 | d >= 0          = AmountPrefill d
                 | otherwise       = AmountEmpty

-- P1: the reply's default may fill only a blank box; anything typed (valid or not) is kept
prop_replyFillsOnlyBlank :: Junk -> Property
prop_replyFillsOnlyBlank (Junk typed) =
  forAll blanks $ \blank -> replyMayFill blank && (replyMayFill typed == all (`elem` (" \t" :: String)) typed)

-- P3: the wait asks at most twice in all (open + one re-request) and then gives up, whatever the frame timings
prop_waitAsksOnceMore :: [Positive Double] -> Bool
prop_waitAsksOnceMore steps = go 1 0 [ min 30 x | Positive x <- steps ++ replicate 20 (Positive 1) ]
  where
    go asks waited (dt : rest) = case priceWaitStep asks (waited + dt) of
      PriceKeepWaiting -> go asks (waited + dt) rest
      PriceAskAgain    -> asks == 1 && waited + dt >= payPriceTimeoutSec && go (asks + 1) 0 rest
      PriceGiveUp      -> asks == payPriceMaxAsks && waited + dt >= payPriceTimeoutSec
    go _ _ [] = False

prop_waitTimes :: Bool
prop_waitTimes = priceWaitStep 1 4.9 == PriceKeepWaiting && priceWaitStep 1 5 == PriceAskAgain
  && priceWaitStep 2 4.9 == PriceKeepWaiting && priceWaitStep 2 5 == PriceGiveUp && priceWaitStep 3 99 == PriceGiveUp

-- HELPER CHECK, not a P6 test (S24 T2): the label's text format only. It cannot fail on old code by construction
-- (payButtonLabel is new). P6's real guard is pdShownPay in the Pay click handler: the m31 gate's pay.stale-label row
-- and its NEGCTL against r1's handler test that.
prop_labelIsTheAmount :: Amount -> Bool
prop_labelIsTheAmount (Amount n) =
  T.isPrefixOf "Pay " (payButtonLabel n) && parsePayAmount (T.drop 4 (payButtonLabel n)) == Just n

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let args = stdArgs { maxSuccess = 2000 }
      run name p = do
        r <- quickCheckWithResult args p
        putStrLn ((if isSuccess r then "PASS " else "FAIL ") ++ name)
        pure (isSuccess r)
      mustFail name p = do
        failed <- not . isSuccess <$> quickCheckWithResult args { chatty = False } p
        putStrLn ((if failed then "PASS " else "FAIL ") ++ name)
        pure failed
  rs <- sequence
    [ run "a.typed-no-enter-is-sent" prop_typedNoEnterIsSent
    , run "a.blanks-and-L$-prefix" prop_typedWithBlanksAndPrefix
    , run "a.empty-box-sends-nothing" prop_emptyBoxSendsNothing
    , run "a.never-out-of-range" prop_neverOutOfRange
    , run "a.rejects" prop_rejects
    , run "a.commas" prop_commas
    , run "a.comma-groups-of-three-only" prop_commaGroupsOnly
    , run "a.slash-pay-same-parser" prop_slashPay
    , run "a.NEGCTRL-master-sends-nothing-typed" prop_masterFailsTyped
    , run "a.NEGCTRL-master-slash-pay-sent-bad-amounts" prop_masterSlashSendsBad
    , run "b.hand-built-decodes" prop_handBuiltDecodes
    , run "b.hand-built-extremes" prop_handBuiltExtremes
    , run "b.round-trip" prop_roundTrip
    , run "b.short-refused" prop_shortRefused
    , run "c.button-rules" prop_buttonRules
    , run "c.all-default-1-5-10-20" prop_allDefault
    , run "c.amount-field" prop_amountField
    , run "c.reply-fills-only-a-blank-box" prop_replyFillsOnlyBlank
    , run "c.wait-asks-once-more-then-gives-up" prop_waitAsksOnceMore
    , run "c.wait-times" prop_waitTimes
    , run "c.HELPER-label-format-only (not a P6 test)" prop_labelIsTheAmount
    ]
  -- NEGATIVE CONTROLS: each property run against the old rule must FAIL, or it does not discriminate
  negs <- sequence
    [ mustFail "a.NEGCTRL-property-a-fails-on-master's-rule" (\(Amount n) -> masterAmount (show n) "" == Just n)
    , mustFail "a.NEGCTRL-empty-box-property-fails-on-r1's-fallback" (emptyBoxSendsNothing r1Amount)
    , mustFail "a.NEGCTRL-comma-groups-property-fails-on-r1's-comma-rule" (commaGroupsOnly r1CommaParse)
    ]
  if and rs && and negs
    then putStrLn "PAYPRICE_SELFTEST PASS (a) typed-no-Enter sent, empty box sends nothing, comma groups, /pay parser; old rules fail (master typed, r1 fallback, r1 commas) (b) decode (c) rules, reply fills only blank, one re-ask; label format = helper" >> exitSuccess
    else putStrLn "PAYPRICE_SELFTEST FAIL" >> exitFailure
