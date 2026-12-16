-- | LLStringUtil replacement — string operations used by newview (72 includers).
module LLCommon.StringUtil
  ( -- * Case conversion
    toUpper, toLower

    -- * Trimming
  , trim, trimHead, trimTail

    -- * Comparison
  , compareInsensitive, isHead

    -- * Modification
  , replaceString, truncate'

    -- * Null string
  , nullString
  ) where

import Data.Char (toUpper, toLower, isSpace)
import qualified Data.Char as C

-- | Empty string constant (matching LLStringUtil::null).
nullString :: String
nullString = ""

-- | Trim whitespace from both ends.
trim :: String -> String
trim = trimTail . trimHead

-- | Trim leading whitespace.
trimHead :: String -> String
trimHead = dropWhile isSpace

-- | Trim trailing whitespace.
trimTail :: String -> String
trimTail = reverse . dropWhile isSpace . reverse

-- | Case-insensitive comparison. Returns LT/EQ/GT as -1/0/1.
compareInsensitive :: String -> String -> Int
compareInsensitive a b = go (map C.toLower a) (map C.toLower b)
  where
    go [] [] = 0
    go [] _  = -1
    go _  [] = 1
    go (x:xs) (y:ys)
      | x < y    = -1
      | x > y    = 1
      | otherwise = go xs ys

-- | Check if string a starts with string head.
isHead :: String -> String -> Bool
isHead a h
  | length h > length a = False
  | otherwise = take (length h) a == h

-- | Replace all occurrences of target with replacement.
replaceString :: String -> String -> String -> String
replaceString _ _ [] = []
replaceString target replacement s@(c:cs)
  | null target = s
  | take tLen s == target = replacement ++ replaceString target replacement (drop tLen s)
  | otherwise = c : replaceString target replacement cs
  where tLen = length target

-- | Truncate string to at most n characters.
truncate' :: Int -> String -> String
truncate' n = take n
