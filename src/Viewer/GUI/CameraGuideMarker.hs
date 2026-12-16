-- | [FZ-R1 F1] The camera guide's "Show at launch" marker file (lane-HPFEED 2026-12-12).
--
-- Split out of "Viewer.GUI.CameraGuide" so sfw-oracle-selftest runs the exact production call without
-- GUIState (whose import closure the selftest cannot carry). Viewer.GUI.CameraGuide re-exports
-- 'cameraGuideHiddenFile' and its tickbox handler calls 'cameraGuideMarkerSet' with it.
module Viewer.GUI.CameraGuideMarker
  ( cameraGuideHiddenFile
  , cameraGuideMarkerText
  , cameraGuideMarkerSet
  ) where

import qualified Data.Text as T

import qualified Viewer.SmallFileWriter as SFW

-- | Present = the person cleared "Show at launch". In the working folder, like import_seen.txt.
{-# INLINE cameraGuideHiddenFile #-}
cameraGuideHiddenFile :: FilePath
cameraGuideHiddenFile = "camera_guide_hidden.txt"

-- | The marker's text, as the old @writeFile@ wrote it (text mode: each @'\\n'@ goes out as CRLF).
{-# INLINE cameraGuideMarkerText #-}
cameraGuideMarkerText :: String
cameraGuideMarkerText = "Show at launch cleared in the camera guide\r\n"

-- | Show at launch on = delete the marker; off = write it. Queued on the SmallFileWriter thread (no file I/O on
-- the caller): same path, same bytes ('SFW.EncLocale' = the old @writeFile@'s text-mode Handle), no mkdir (the
-- old @writeFile@ made none). A failed write or delete is printed by the writer ("[SFW] WRITE FAILED").
{-# INLINE cameraGuideMarkerSet #-}
cameraGuideMarkerSet :: FilePath -> Bool -> IO ()
cameraGuideMarkerSet path showIt
  | showIt    = SFW.swDelete path
  | otherwise = SFW.swReplace path SFW.EncLocale SFW.NoMkDir (T.pack cameraGuideMarkerText)
