-- | LLDirIterator replacement — glob-based directory iteration.
--
-- Wraps System.Directory with glob pattern matching.
-- Used by 13 newview files for scanning directories.

module FSDirIterator
  ( -- * Iterator type
    DirIterator

    -- * Construction and iteration
  , newDirIterator
  , dirIterNext
  , dirIterAll

    -- * Glob matching (pure, exported for testing)
  , matchGlob
  ) where

import System.Directory (doesDirectoryExist, listDirectory)
import Data.IORef
import Data.Char (toLower)
import Data.List (sort)

------------------------------------------------------------------------
-- Iterator type
------------------------------------------------------------------------

-- | Mutable directory iterator. Holds remaining matches.
newtype DirIterator = DirIterator (IORef [FilePath])

------------------------------------------------------------------------
-- Construction and iteration
------------------------------------------------------------------------

-- | Create a new directory iterator with a glob pattern.
-- Files are sorted alphabetically for deterministic iteration.
newDirIterator :: FilePath -> String -> IO DirIterator
newDirIterator dir globPattern = do
  exists <- doesDirectoryExist dir
  files <- if exists
           then do
             entries <- listDirectory dir
             return $ sort $ filter (matchGlob globPattern) entries
           else return []
  ref <- newIORef files
  return (DirIterator ref)

-- | Get the next matching filename, or Nothing if exhausted.
dirIterNext :: DirIterator -> IO (Maybe FilePath)
dirIterNext (DirIterator ref) = do
  files <- readIORef ref
  case files of
    []     -> return Nothing
    (f:fs) -> do
      writeIORef ref fs
      return (Just f)

-- | Get all remaining matches at once.
dirIterAll :: DirIterator -> IO [FilePath]
dirIterAll (DirIterator ref) = do
  files <- readIORef ref
  writeIORef ref []
  return files

------------------------------------------------------------------------
-- Glob matching (pure)
------------------------------------------------------------------------

-- | Match a filename against a glob pattern.
-- Supports '*' (match any sequence) and '?' (match single char).
-- Case-insensitive on all platforms (matching LL behavior).
--
-- Properties:
--   matchGlob "*" s == True for all s
--   matchGlob "" "" == True
--   matchGlob "*.txt" "foo.txt" == True
--   matchGlob "foo.?" "foo.c" == True
matchGlob :: String -> String -> Bool
matchGlob pat str = go (map toLower pat) (map toLower str)
  where
    go []       []     = True
    go ('*':ps) s      = any (go ps) (tails' s)
    go ('?':ps) (_:cs) = go ps cs
    go (p:ps)   (c:cs) = p == c && go ps cs
    go _        _      = False

-- | All suffixes of a string including the empty string.
tails' :: String -> [String]
tails' []         = [""]
tails' s@(_:rest) = s : tails' rest
