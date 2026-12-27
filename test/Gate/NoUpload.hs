{-# LANGUAGE OverloadedStrings #-}
-- | This version of the viewer looks at a model and checks it. It cannot upload one, so nothing in it can spend L$ on one (Envy,
-- 2026-12-23: no button, no key and no command may lead to a sending part, and a test has to prove it). What is read here is the
-- source of the viewer, not a window: nobody can start what is not in the program, and without the address that uploads go to
-- nothing can be sent at all.
--
-- What the window itself asks for is the rule "early" of upload-window-selftest.
--
-- The version that can upload (branch lane-upload-price) takes this module out. There the tests of the buying part take its place.
module NoUpload
  ( uploadFaults, faultsIn, plantedUploads
  ) where

import qualified Data.ByteString as BS
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BSC
import Data.Char (isAlphaNum, isSpace)

-- | The files of the viewer: opengirlH.cabal, the programs in app/ and everything below src/, each with its path from the root of the
-- repository (with '/') and its text (without carriage returns). Every answer begins with the name of the rule that is broken.
uploadFaults :: [(FilePath, ByteString)] -> [String]
uploadFaults files = [ "read: " ++ path ++ " has no line with " ++ BSC.unpack word | (path, word) <- landmarks, not (stands path word) ] ++ concatMap faultsIn files
  where stands path word = or [ any ((word `BS.isInfixOf`) . snd) (code text) | (p, text) <- files, p == path ]

-- | Without these the rules below would look at the wrong files, and find nothing for the wrong reason.
landmarks :: [(FilePath, ByteString)]
landmarks =
  [ ("app/OpenGirl.hs", "\"GetMesh2\"")                        -- the list of the addresses that the viewer asks a region for
  , ("opengirlH.cabal", "Viewer.Upload.Look")
  , ("src/Viewer/GUI/UploadPanel.hs", "newIORef NoUploadYet")   -- the price that the window knows, from the beginning to the end
  , ("src/Viewer/GUI/Panels.hs", "Upload.WantPrice")
  , ("src/Viewer/GUI/Panels.hs", "Upload.WantUpload") ]

-- | What is wrong in one of the files.
faultsIn :: (FilePath, ByteString) -> [String]
faultsIn (path, text) = [ rule ++ ": " ++ path ++ ":" ++ show n ++ " " ++ why | (n, line) <- code text, (rule, why) <- wrong line ]
                     ++ [ "sending: " ++ path ++ " belongs to the part that sends a model" | path `elem` map file sendingPart ]
  where
    file name = "src/" ++ map (\c -> if c == '.' then '/' else c) (BSC.unpack name) ++ ".hs"
    wrong line = concat
      [ [ ("address", "names the address that uploads go to") | "NewFileAgentInventory" `BS.isInfixOf` line, not (path == namesForTheLog && namesInTheLog `BS.isInfixOf` line) ]
      , [ ("old", "calls the old upload") | "Viewer.Mesh.Upload" `elem` names line, "import" `elem` names line ]
      , [ ("sending", "names " ++ BSC.unpack name ++ ", which sends a model") | name <- sendingPart, name `BS.isInfixOf` line, name `elem` names line ]
      , [ ("price", "gives the window a price") | "upPrice" `BS.isInfixOf` line, not (any (`BS.isInfixOf` line) ["upPrice  ::", "<- readIORef (upPrice panel)"]) ]
      , [ ("ask", "does something when the window wants to pay") | any (`BS.isInfixOf` line) ["WantPrice", "WantUpload"], path /= window, not ("-> pure ()" `BS.isSuffixOf` line) ] ]
    namesForTheLog = "src/Viewer/NetCapPrivacy.hs"              -- a list of names that may stand in a log, and its one line with this name
    namesInTheLog  = "\"MoveInventoryItem\", \"NewFileAgentInventory\", \"UpdateInventoryItem\""
    window         = "src/Viewer/GUI/UploadWindow.hs"           -- it has no hands: what it wants is a value that somebody else has to act on

-- | The modules of the branch lane-upload-price that ask for a price, buy, and send.
sendingPart :: [ByteString]
sendingPart = ["Viewer.Upload.Request", "Viewer.Upload.Send", "Viewer.Upload.Session", "Viewer.Upload.Buy", "Viewer.Upload.Kept", "Viewer.Frame.UploadBuyer"]

-- | Mistakes that somebody could make: the rule that has to notice it, and the file with the mistake in it.
plantedUploads :: [(FilePath, ByteString)] -> [(String, (FilePath, ByteString))]
plantedUploads files =
  [ ("address", behind "app/OpenGirl.hs" "\"MoveInventoryItem\"" "                     , \"NewFileAgentInventory\"")
  , ("address", behind "src/Viewer/NetCapPrivacy.hs" "\"MoveInventoryItem\"" "newFileCapName = \"NewFileAgentInventory\"")
  , ("old",     behind "app/OpenGirl.hs" "import Viewer.Frame.AutoTP" "import Viewer.Mesh.Upload (uploadMesh, UploadRequest(..))")
  , ("old",     behind "app/OpenGirl.hs" "import Viewer.Frame.AutoTP" "import qualified Viewer.Mesh.Upload as Old")
  , ("sending", behind "opengirlH.cabal" "Viewer.Upload.Look" "                  , Viewer.Upload.Send")
  , ("sending", behind "src/Viewer/GUI/Panels.hs" "import Viewer.GUI.UploadPanel" "import Viewer.Frame.UploadBuyer (buyUpload)")
  , ("sending", ("src/Viewer/Upload/Kept.hs", "module Main where"))
  , ("price",   behind "src/Viewer/GUI/UploadPanel.hs" "<- readIORef (upPrice panel)" "  writeIORef (upPrice panel) NotAsked")
  , ("ask",     behind "src/Viewer/GUI/Panels.hs" "Upload.WantFile" "      Upload.WantPrice     -> askForThePrice")
  , ("ask",     behind "src/Viewer/GUI/Panels.hs" "Upload.WantFile" "      Upload.WantUpload o  -> payFor o") ]
  where
    -- The text with one line more, behind the first one that has this in it.
    behind path mark new = (path, case [ break (mark `BS.isInfixOf`) (BSC.lines text) | (p, text) <- files, p == path ] of
      (before, line : after) : _ -> BSC.unlines (before ++ [line, new] ++ after)
      _                          -> BS.empty)

-- | The lines with their numbers, without those that are only a comment. A word behind a line of code counts.
code :: ByteString -> [(Int, ByteString)]
code text = [ (n, line) | (n, raw) <- zip [1 ..] (BSC.lines text), let line = BSC.dropWhileEnd isSpace raw, not ("--" `BS.isPrefixOf` BSC.dropWhile isSpace line) ]

-- | The names in a line, a module with all its parts.
names :: ByteString -> [ByteString]
names line
  | BS.null rest = []
  | otherwise    = let (name, more) = BSC.span part rest in name : names more
  where rest   = BSC.dropWhile (not . part) line
        part c = isAlphaNum c || c `elem` ("._'" :: String)
