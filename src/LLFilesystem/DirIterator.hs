-- | Directory iterator with glob pattern matching.
-- Replaces lldiriterator.h.
module LLFilesystem.DirIterator
  ( GlobPattern
  , globToRegex
  , globMatch
  ) where

import Data.Char (toLower)

-- | A glob pattern string.
type GlobPattern = String

-- | Convert a glob pattern to a simple regex-like matcher.
-- Supports: * ? [abc] [a-e] [!abc] [!a-e] {abc,xyz}
globToRegex :: GlobPattern -> String -> Bool
globToRegex [] [] = True
globToRegex [] _  = False
globToRegex ('*':rest) s = any (globToRegex rest) (tails' s)
globToRegex ('?':rest) (_:s) = globToRegex rest s
globToRegex ('?':_) [] = False
globToRegex ('[':'!':rest) (c:s) =
  case break (== ']') rest of
    (chars, ']':after) -> not (matchCharClass chars c) && globToRegex after s
    _ -> False
globToRegex ('[':rest) (c:s) =
  case break (== ']') rest of
    (chars, ']':after) -> matchCharClass chars c && globToRegex after s
    _ -> False
globToRegex ('{':rest) s =
  case parseAlternatives rest of
    Just (alts, after) -> any (\alt -> globToRegex (alt ++ after) s) alts
    Nothing -> False
globToRegex (p:rest) (c:s) = toLower p == toLower c && globToRegex rest s
globToRegex (_:_) [] = False

-- | Match a character against a character class specification.
matchCharClass :: String -> Char -> Bool
matchCharClass [] _ = False
matchCharClass (a:'-':b:rest) c =
  (toLower c >= toLower a && toLower c <= toLower b) || matchCharClass rest c
matchCharClass (x:rest) c = toLower x == toLower c || matchCharClass rest c

-- | Parse {alt1,alt2,...} alternatives, returning the alternatives and remaining pattern.
parseAlternatives :: String -> Maybe ([String], String)
parseAlternatives s = go s "" []
  where
    go [] _ _ = Nothing
    go ('}':rest) current acc = Just (reverse (reverse current : acc), rest)
    go (',':rest) current acc = go rest "" (reverse current : acc)
    go (c:rest) current acc = go rest (c:current) acc

-- | Check if a filename matches a glob pattern (case-insensitive).
globMatch :: GlobPattern -> String -> Bool
globMatch = globToRegex

-- | All tails of a list including the empty tail.
tails' :: [a] -> [[a]]
tails' [] = [[]]
tails' xs@(_:rest) = xs : tails' rest
