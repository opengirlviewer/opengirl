{-# LANGUAGE OverloadedStrings #-}
-- | Profile pick description rows (BoxName-A 2026-10-24) — the PURE half.
--
-- The Profile window's Picks list shows each description as a one-line preview
-- ('uiPreview' 80). A longer description could not be read anywhere in the viewer.
-- Now a cut preview gets a "More" button; expanded, the row shows the WHOLE description
-- through 'uiTextFullWith' (grey, the preview's look) and the button reads "Less".
--
-- This module decides only what is drawn for (expanded?, description); the expanded set
-- and the button ids live in GUI state / Panels. All exports carry @{-# INLINE #-}@.
module Viewer.PickDesc
  ( pickPreviewBytes
  , pickPreviewCut
  , pickDescView
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Viewer.UITypes (UICmd(..), uiPreview, uiTextFullWith)

-- | The preview's byte budget at the pick site.
{-# INLINE pickPreviewBytes #-}
pickPreviewBytes :: Int
pickPreviewBytes = 80

-- | Did 'uiPreview' drop anything? The same test it makes: the first line is over the
-- budget, or a non-blank line follows it.
{-# INLINE pickPreviewCut #-}
pickPreviewCut :: Text -> Bool
pickPreviewCut d = utf8Len firstLine > pickPreviewBytes || not (T.null (T.strip rest))
  where
    (firstLine0, rest) = T.break (== '\n') d
    firstLine = T.dropWhileEnd (== '\r') firstLine0
    utf8Len = BS.length . TE.encodeUtf8

-- | (cut?, items) for one pick's description. Collapsed (or not cut) = the one-line grey
-- preview row exactly as before; expanded and cut = every line of the description, grey.
-- An empty description draws nothing. The caller adds the More/Less button iff cut.
{-# INLINE pickDescView #-}
pickDescView :: Bool -> Text -> (Bool, [UICmd])
pickDescView expanded d
  | T.null d            = (False, [])
  | expanded && cut     = (True, uiTextFullWith grey ("  " <> d))
  | otherwise           = (cut, [grey ("  " <> uiPreview pickPreviewBytes d)])
  where
    cut = pickPreviewCut d
    grey c = ColorText c 0.6 0.6 0.6
