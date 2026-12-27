{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-omit-yields #-}  -- a long loop must not hold up a garbage collection, for which all threads wait
-- | JSON written by strangers. The bytes are looked over once before the parser gets them, so that no small file makes the
-- parser use a lot of memory or time. Numbers become machine numbers only through the functions here, which look at the
-- size first: 1e1000000000 is ten characters long and would fill the memory as an exact number.
module Viewer.Upload.SafeJson
  ( JsonObject, Refusal(..), parseObject
  , Field(..), field, found, orElse, andThen, list
  , asObject, asText, asBool, asIndex, asNumber, asNumbers
  ) where

import Control.Monad (guard)
import Data.Aeson (Object, Value(..), eitherDecodeStrict)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import Data.Scientific (toBoundedInteger, toBoundedRealFloat)
import Data.Text (Text)
import qualified Data.Vector as V

type JsonObject = Object

data Refusal
  = Damaged   -- ^ not JSON, or not a JSON object
  | Strange   -- ^ brackets in brackets, or digits in one number, beyond anything a real model needs
  | Crowded   -- ^ more values than we read
  deriving (Show, Eq)

-- | @parseObject deepest most text@.
parseObject :: Int -> Int -> BS.ByteString -> Either Refusal Object
parseObject deepest most text = case lookOver deepest most text of
  Just why -> Left why
  Nothing  -> case eitherDecodeStrict text of
    Right (Object o) -> Right o
    _                -> Left Damaged
{-# INLINABLE parseObject #-}

-- | One walk over the bytes: brackets open at the same time, brackets and commas in all, digits in one number. What
-- stands inside a string does not count. Each value follows a bracket or a comma, so there are never more values than
-- those. Nothing = go ahead.
lookOver :: Int -> Int -> BS.ByteString -> Maybe Refusal
lookOver deepest most text = plain 0 0 0 0
  where
    end = BS.length text
    plain :: Int -> Int -> Int -> Int -> Maybe Refusal
    plain !at !depth !items !digits
      | at >= end                                       = Nothing
      | depth > deepest || digits > 2000                = Just Strange
      | items > most                                    = Just Crowded
      | c == 0x22                                       = quoted (at + 1) depth items
      | c == 0x5B || c == 0x7B                          = plain (at + 1) (depth + 1) (items + 1) 0
      | c == 0x5D || c == 0x7D                          = plain (at + 1) (depth - 1) items 0
      | c == 0x2C                                       = plain (at + 1) depth (items + 1) 0
      | c >= 0x30 && c <= 0x39 || c == 0x2E             = plain (at + 1) depth items (digits + 1)
      | otherwise                                       = plain (at + 1) depth items 0
      where c = BU.unsafeIndex text at
    quoted :: Int -> Int -> Int -> Maybe Refusal
    quoted !at !depth !items
      | at >= end = Nothing
      | c == 0x5C = quoted (at + 2) depth items
      | c == 0x22 = plain (at + 1) depth items 0
      | otherwise = quoted (at + 1) depth items
      where c = BU.unsafeIndex text at

-- | One entry of a JSON object. An entry that is there but makes no sense is not the same as no entry.
data Field a = Absent | Broken | Found a
  deriving (Show, Eq)

field :: (Value -> Maybe a) -> Key -> Object -> Field a
field as key o = case KM.lookup key o of
  Nothing   -> Absent
  Just Null -> Absent
  Just v    -> maybe Broken Found (as v)
{-# INLINE field #-}

found :: Field a -> Maybe a
found f = case f of
  Found x -> Just x
  _       -> Nothing
{-# INLINE found #-}

-- | One more thing that has to work out before an entry is any good.
andThen :: Field a -> (a -> Maybe b) -> Field b
andThen f next = case f of
  Absent  -> Absent
  Broken  -> Broken
  Found x -> maybe Broken Found (next x)
{-# INLINE andThen #-}

-- | The entry, or a default when there is none. Nothing = the entry is broken.
orElse :: a -> Field a -> Maybe a
orElse d f = case f of
  Absent  -> Just d
  Broken  -> Nothing
  Found x -> Just x
{-# INLINE orElse #-}

-- | The array under a name; empty when there is none.
list :: Key -> Object -> V.Vector Value
list key o = case KM.lookup key o of
  Just (Array v) -> v
  _              -> V.empty
{-# INLINE list #-}

asObject :: Value -> Maybe Object
asObject v = case v of
  Object o -> Just o
  _        -> Nothing
{-# INLINE asObject #-}

asText :: Value -> Maybe Text
asText v = case v of
  String t -> Just t
  _        -> Nothing
{-# INLINE asText #-}

asBool :: Value -> Maybe Bool
asBool v = case v of
  Bool b -> Just b
  _      -> Nothing
{-# INLINE asBool #-}

-- | A whole number from 0 to 2^32 - 1: every index, count, offset and length in a model. The upper end is far beyond any
-- file we open and keeps every sum and product of two of them inside an 'Int'.
asIndex :: Value -> Maybe Int
asIndex v = case v of
  Number n -> do
    i <- toBoundedInteger n
    guard (i >= 0 && i <= 0xFFFFFFFF)
    Just i
  _ -> Nothing
{-# INLINE asIndex #-}

-- | A number that a 'Double' can hold. Left = too large or too small even to try; 1e320 is tried and becomes infinite.
asNumber :: Value -> Maybe Double
asNumber v = case v of
  Number n -> case either id id (toBoundedRealFloat n) of
    x | isInfinite x -> Nothing
      | otherwise    -> Just x
  _ -> Nothing
{-# INLINE asNumber #-}

-- | Exactly so many numbers.
asNumbers :: Int -> Value -> Maybe [Double]
asNumbers n v = case v of
  Array xs | V.length xs == n -> mapM asNumber (V.toList xs)
  _                           -> Nothing
{-# INLINE asNumbers #-}
