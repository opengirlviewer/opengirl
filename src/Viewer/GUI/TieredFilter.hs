{-# LANGUAGE OverloadedStrings #-}
-- | Type-to-filter ranking for list panels (Favorites / Saved Locations).
-- Tier 1: name starts with the query. Tier 2: some word in the name starts with it.
-- Tier 3: name contains it. Case-insensitive; input order is kept within a tier.
module Viewer.GUI.TieredFilter
  ( matchTier
  , tieredFilter
  ) where

import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 'Nothing' = no match; 'Just n' with n in 1..3 is the tier. Blank query matches at tier 1.
matchTier :: Text -> Text -> Maybe Int
matchTier query name
  | T.null q            = Just 1
  | q `T.isPrefixOf` n  = Just 1
  | any (q `T.isPrefixOf`) (wordStarts n) = Just 2
  | q `T.isInfixOf` n   = Just 3
  | otherwise           = Nothing
  where
    q = T.toLower (T.strip query)
    n = T.toLower name
{-# INLINE matchTier #-}

-- Suffixes beginning at each word boundary (after any non-alphanumeric run).
wordStarts :: Text -> [Text]
wordStarts t = filter startsWord (T.tails t)
  where
    startsWord rest = case T.uncons rest of
      Nothing -> False
      Just (c, _) -> isAlphaNum c && prevIsBreak rest
    prevIsBreak rest =
      let consumed = T.length t - T.length rest
      in consumed == 0 || not (isAlphaNum (T.index t (consumed - 1)))

-- | Keep matches, ordered tier 1 then 2 then 3 (stable within a tier).
tieredFilter :: Text -> (a -> Text) -> [a] -> [a]
tieredFilter query nameOf xs
  | T.null (T.strip query) = xs
  | otherwise = map snd (sortOn fst (mapMaybe tag xs))
  where
    tag x = fmap (\t -> (t, x)) (matchTier query (nameOf x))
{-# INLINE tieredFilter #-}
