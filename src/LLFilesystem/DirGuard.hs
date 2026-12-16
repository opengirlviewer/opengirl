-- | RAII-style working directory guard.
-- Replaces lldirguard.h. On Windows, captures and restores working directory.
module LLFilesystem.DirGuard
  ( DirGuard(..)
  , newDirGuard
  , dgCheck
  ) where

-- | Directory guard captures original working directory.
data DirGuard = DirGuard
  { dgOrigDir :: !String
  } deriving (Show, Eq)

-- | Create a new directory guard capturing the current working directory.
newDirGuard :: String -> DirGuard
newDirGuard origDir = DirGuard
  { dgOrigDir = origDir
  }

-- | Check if the working directory has changed.
-- Returns Nothing if unchanged, Just (finalDir) if changed.
dgCheck :: DirGuard -> String -> Maybe String
dgCheck guard currentDir
  | dgOrigDir guard == currentDir = Nothing
  | otherwise = Just currentDir
