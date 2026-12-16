-- | Primitive texture entry list.
-- Replaces llprimtexturelist.h.
module LLPrimitive.PrimTextureList
  ( LLPrimTextureList(..)
  , newPrimTextureList
  , ptlSize
  , ptlGetTexture
  , ptlSetSize
  ) where

import LLPrimitive.TextureEntry (LLTextureEntry, defaultTextureEntry)

-- | A list of texture entries for a primitive's faces.
newtype LLPrimTextureList = LLPrimTextureList
  { ptlEntries :: [LLTextureEntry]
  } deriving (Show, Eq)

-- | Create a new texture list with n default entries.
newPrimTextureList :: Int -> LLPrimTextureList
newPrimTextureList n = LLPrimTextureList
  { ptlEntries = replicate n defaultTextureEntry
  }

-- | Get the number of texture entries.
ptlSize :: LLPrimTextureList -> Int
ptlSize = length . ptlEntries

-- | Get a texture entry by index.
ptlGetTexture :: LLPrimTextureList -> Int -> Maybe LLTextureEntry
ptlGetTexture ptl idx
  | idx >= 0 && idx < ptlSize ptl = Just (ptlEntries ptl !! idx)
  | otherwise = Nothing

-- | Resize the texture list.
ptlSetSize :: LLPrimTextureList -> Int -> LLPrimTextureList
ptlSetSize ptl n
  | n <= current = ptl { ptlEntries = take n (ptlEntries ptl) }
  | otherwise    = ptl { ptlEntries = ptlEntries ptl ++ replicate (n - current) defaultTextureEntry }
  where current = ptlSize ptl
