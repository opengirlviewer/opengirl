{-# LANGUAGE OverloadedStrings #-}
-- | Read-only script viewer/editor module.
-- Currently displays scripts in a scrollable read-only panel with
-- syntax highlighting hints and line numbers.
module Viewer.GUI.ScriptEditor
  ( renderScriptViewer
  , renderScriptLine
  ) where

import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowWithTitle)

-- | Render a standalone read-only script viewer window.
-- Takes the script name, script body text, and returns UICmd list.
{-# INLINE renderScriptViewer #-}
renderScriptViewer :: Text -> Text -> [UICmd]
renderScriptViewer scriptName scriptBody =
  let ls = T.lines scriptBody
      lineCount = length ls
      numbered = zip [1..] ls
  in [ SetWindowPos 200 150
     , SetWindowSize 520 420
     , panelWindowWithTitle "ScriptViewer" ("Script: " <> scriptName <> "##script_viewer")
     , ColorText ("Script: " <> scriptName) 0.4 0.8 1.0
     , Separator
     , ColorText "(Read-Only)" 0.7 0.5 0.5
     , SameLine
     , ColorText (T.pack $ "  " ++ show lineCount ++ " lines") 0.5 0.5 0.5
     , Separator
     , BeginChild "##script_view_content" 0 350 True
     ] ++ concatMap (uncurry renderScriptLine) numbered ++
     [ EndChild
     , Separator
     , Button 5510 "Close##script_viewer"
     , SameLine
     , Button 5511 "Copy All##script_viewer"
     , EndWindow
     ]

-- | Render a single line of script with line number and basic
-- keyword coloring for LSL-like scripts.
{-# INLINE renderScriptLine #-}
renderScriptLine :: Int -> Text -> [UICmd]
renderScriptLine lineNum lineText =
  let numStr = T.pack (padNum lineNum)
      trimmed = T.stripStart lineText
      isComment = T.isPrefixOf "//" trimmed
      isKeyword = any (\kw -> T.isPrefixOf kw trimmed)
                    ["default", "state", "integer", "float", "string"
                    , "vector", "rotation", "key", "list", "if", "else"
                    , "while", "for", "return", "event", "touch_start"
                    , "listen", "timer", "sensor"]
  in if isComment
     then [ ColorText (numStr <> " " <> lineText) 0.4 0.6 0.4 ]
     else if isKeyword
     then [ ColorText numStr 0.4 0.4 0.4
          , SameLine
          , ColorText (" " <> lineText) 0.5 0.7 1.0
          ]
     else [ ColorText numStr 0.4 0.4 0.4
          , SameLine
          , UIText (" " <> lineText)
          ]

-- | Pad a line number to 4 digits.
{-# INLINE padNum #-}
padNum :: Int -> String
padNum n
  | n < 10    = "   " ++ show n
  | n < 100   = "  " ++ show n
  | n < 1000  = " " ++ show n
  | otherwise = show n
