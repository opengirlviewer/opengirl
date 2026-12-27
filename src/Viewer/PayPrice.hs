{-# LANGUAGE OverloadedStrings #-}
-- | The Pay window's pure rules (lane-PAY, 2026-11-12; owner DM 11-12: "Payment amounts other than the default that
-- open up under pay still don't register").
--
--   * 'payAmountToSend': the amount Pay sends. The engine keeps typed text in the box's buffer and reports it to us
--     only on Enter, so the Pay click reads the box's LIVE text. Before this, a typed amount without Enter never
--     reached the pay action. r2 (Envy READ 11-13, P2): the live text ONLY; an empty box sends nothing (the old
--     fallback to the last Enter's text paid an amount the box no longer showed).
--   * 'parsePayAmount': the one amount parser for every pay path (the box, /pay N, /pay name N): blanks, an optional
--     "L$", thousands commas only as d{1,3}(,ddd)* (P5: "1,50" is not 150), 1 .. 2^31-1.
--   * 'payCommandAmount': "/pay <one word>" (P4: /pay opens the Pay window prefilled, it never sends by itself).
--   * 'priceWaitStep': an object's window waits 'payPriceTimeoutSec' for its reply, asks ONCE more, then gives up to an
--     explicit "no pay amounts" state (P3). 'replyMayFill': the reply's default goes into the box only while the box is
--     blank (P1).
--   * 'decodePayPriceReply': an object's own pay prices (PayPriceReply, Low 162, Trusted, Unencoded):
--       ObjectData Single { ObjectID LLUUID, DefaultPayPrice S32 } ; ButtonData Variable { PayButton S32 }
--     The request is RequestPayPrice (Low 161: ObjectData Single { ObjectID LLUUID }), sent when Pay opens on an object.
--   * 'objectPayButtons' / 'objectAmountField': what the window shows for an object, per the public LSL docs of
--     llSetPayPrice: PAY_HIDE (-1) hides the custom amount box; PAY_DEFAULT (-2) leaves it empty; a price >= 0 fills it.
--     A button that is PAY_DEFAULT shows that slot's default (L$1, L$5, L$10, L$20); any other value <= 0 hides it.
--     People keep the standard buttons ('avatarPayButtons').
--
-- Pure, QuickCheck-tested by app/PayPriceSelftest.hs.
module Viewer.PayPrice
  ( PayPrice(..)
  , AmountField(..)
  , payHide
  , payDefault
  , decodePayPriceReply
  , encodePayPriceReply
  , objectPayButtons
  , objectAmountField
  , defaultObjectButtons
  , payAskAbove
  , avatarPayButtons
  , payAmountToSend
  , parsePayAmount
  , payCommandAmount
  , payButtonLabel
  , replyMayFill
  , PriceWait(..)
  , priceWaitStep
  , payPriceTimeoutSec
  , payPriceMaxAsks
  , maxPayAmount
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (isDigit, isSpace)
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)
import LLCommon.UUID (LLUUID(..))

-- | One PayPriceReply: the object, its default (custom box) price and its quick-pay buttons, in slot order.
data PayPrice = PayPrice
  { ppObjectID :: !LLUUID
  , ppDefault  :: !Int
  , ppButtons  :: ![Int]
  } deriving (Eq, Show)

-- | What the custom amount box does for an object.
data AmountField
  = AmountHidden          -- ^ PAY_HIDE: no box, no Pay button
  | AmountEmpty           -- ^ PAY_DEFAULT: the box, empty
  | AmountPrefill !Int    -- ^ a price >= 0: the box, filled with it
  deriving (Eq, Show)

payHide, payDefault :: Int
payHide    = -1
payDefault = -2
{-# INLINE payHide #-}
{-# INLINE payDefault #-}

-- | The quick-pay slots' defaults for an object (llSetPayPrice docs: button 1..4 = L$1, L$5, L$10, L$20).
defaultObjectButtons :: [Int]
defaultObjectButtons = [1, 5, 10, 20]
{-# INLINE defaultObjectButtons #-}

-- | A quick amount above this asks once more before it is paid.
{-# INLINE payAskAbove #-}
payAskAbove :: Int
payAskAbove = 50

-- | The standard buttons the Pay window shows for a person (unchanged from before lane-PAY).
avatarPayButtons :: [Int]
avatarPayButtons = [1, 10, 50, 100, 500]
{-# INLINE avatarPayButtons #-}

-- | The largest amount the S32 Amount field of MoneyTransferRequest carries.
maxPayAmount :: Integer
maxPayAmount = fromIntegral (maxBound :: Int32)
{-# INLINE maxPayAmount #-}

-- | Decode a PayPriceReply message body (the bytes after the message number). Nothing when it is short, or when the
-- ButtonData count promises more buttons than the body holds.
decodePayPriceReply :: ByteString -> Maybe PayPrice
decodePayPriceReply body
  | BS.length body < 21 = Nothing
  | BS.length body < 21 + 4 * count = Nothing
  | otherwise = Just PayPrice
      { ppObjectID = LLUUID (BS.take 16 body)
      , ppDefault  = s32At 16
      , ppButtons  = [ s32At (21 + 4 * i) | i <- [0 .. count - 1] ]
      }
  where
    count = fromIntegral (BS.index body 20) :: Int
    s32At off =
      let b k = fromIntegral (BS.index body (off + k)) :: Int
          u = b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
      in fromIntegral (fromIntegral u :: Int32)
{-# INLINE decodePayPriceReply #-}

-- | Build a PayPriceReply body (the inverse of 'decodePayPriceReply'); used by the selftest's hand-built messages.
encodePayPriceReply :: PayPrice -> ByteString
encodePayPriceReply (PayPrice (LLUUID oid) d bs) =
  BS.concat [BS.take 16 (oid <> BS.replicate 16 0), s32 d, BS.singleton (fromIntegral (length bs)), BS.concat (map s32 bs)]
  where
    s32 :: Int -> ByteString
    s32 v = let w = fromIntegral (fromIntegral v :: Int32) :: Integer
                u = if w < 0 then w + 4294967296 else w
            in BS.pack [ fromIntegral ((u `shiftR` (8 * k)) .&. 0xFF) :: Word8 | k <- [0 .. 3] ]
{-# INLINE encodePayPriceReply #-}

-- | The quick-pay amounts an object's window shows, in slot order: PAY_DEFAULT -> that slot's default, > 0 -> the
-- value, anything else (PAY_HIDE, 0, other negatives) -> no button. At most four slots; a missing slot shows nothing.
objectPayButtons :: [Int] -> [Int]
objectPayButtons buttons =
  [ amt | (slot, v) <- zip defaultObjectButtons buttons
        , Just amt <- [ if v == payDefault then Just slot else if v > 0 then Just v else Nothing ] ]
{-# INLINE objectPayButtons #-}

-- | The custom amount box for an object's DefaultPayPrice.
objectAmountField :: Int -> AmountField
objectAmountField d
  | d == payHide    = AmountHidden
  | d == payDefault = AmountEmpty
  | d >= 0          = AmountPrefill d
  | otherwise       = AmountEmpty
{-# INLINE objectAmountField #-}

-- | The amount Pay sends: the box's LIVE text only (P2: an empty or blank box sends nothing; nothing saved at an
-- earlier Enter is ever used). 'parsePayAmount' rules; the result is 1 .. 2^31-1, else Nothing.
payAmountToSend :: String -> Maybe Int
payAmountToSend live = parsePayAmount (T.pack live)
{-# INLINE payAmountToSend #-}

-- | The one amount parser for every pay path. Surrounding blanks and an optional "L$" (any case) are allowed.
-- Commas are allowed ONLY as thousands groups, d{1,3}(,ddd)*, and the first group may not start with 0 (P5: "1,50",
-- "10,5", "1,0000" and "0,500" are refused, not read as 150 / 105 / 10000 / 500). At most 10 digits, then 1 .. 2^31-1.
parsePayAmount :: Text -> Maybe Int
parsePayAmount t0 =
  let t1 = T.strip (dropPrefix (T.strip t0))
      groups = T.splitOn "," t1
      digits = T.concat groups
  in if T.null digits || not (T.all isDigit digits) || T.length digits > 10 || not (goodGroups groups)
       then Nothing
       else let n = read (T.unpack digits) :: Integer
            in if n >= 1 && n <= maxPayAmount then Just (fromIntegral n) else Nothing
  where
    dropPrefix t = case T.stripPrefix "L$" (T.toUpper (T.take 2 t)) of
      Just _  -> T.drop 2 t
      Nothing -> t
    goodGroups gs = case gs of
      [_]        -> True
      (g : rest) -> T.length g >= 1 && T.length g <= 3 && not ("0" `T.isPrefixOf` g) && all ((== 3) . T.length) rest
      []         -> False
{-# INLINE parsePayAmount #-}

-- | "/pay <one word>": Nothing = not that command; Just Nothing = the command with an amount we refuse; Just (Just n) =
-- pay n (P4: the caller opens the Pay window with n filled in; it never sends by itself).
payCommandAmount :: String -> Maybe (Maybe Int)
payCommandAmount text = case words text of
  ["/pay", arg] | take 5 text == "/pay " -> Just (parsePayAmount (T.pack arg))
  _                                      -> Nothing
{-# INLINE payCommandAmount #-}

-- | The Pay button's label for the amount it will send (P6), from the same value the click sends.
payButtonLabel :: Int -> Text
payButtonLabel n = "Pay L$" <> T.pack (show n)
{-# INLINE payButtonLabel #-}

-- | P1: an object's reply may put its default amount into the box only while the box is blank, so a late or repeated
-- reply never replaces an amount the user (or /pay) put there.
replyMayFill :: String -> Bool
replyMayFill = all isSpace
{-# INLINE replyMayFill #-}

-- | P3: what an object's Pay window does while it waits for the object's PayPriceReply.
data PriceWait
  = PriceKeepWaiting   -- ^ less than 'payPriceTimeoutSec' since the last request
  | PriceAskAgain      -- ^ timed out with requests left: send RequestPayPrice once more
  | PriceGiveUp        -- ^ timed out after the last request: show "didn't send its pay amounts", no free box
  deriving (Eq, Show)

payPriceTimeoutSec :: Double
payPriceTimeoutSec = 5
{-# INLINE payPriceTimeoutSec #-}

-- | RequestPayPrice sends per window: the one at open + ONE re-request.
payPriceMaxAsks :: Int
payPriceMaxAsks = 2
{-# INLINE payPriceMaxAsks #-}

-- | @priceWaitStep asksSent secondsSinceLastAsk@.
priceWaitStep :: Int -> Double -> PriceWait
priceWaitStep asks waited
  | waited < payPriceTimeoutSec = PriceKeepWaiting
  | asks < payPriceMaxAsks      = PriceAskAgain
  | otherwise                   = PriceGiveUp
{-# INLINE priceWaitStep #-}
